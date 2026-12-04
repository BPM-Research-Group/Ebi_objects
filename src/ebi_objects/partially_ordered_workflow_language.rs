use crate::anyhow::Result;
use ebi_activity_key::{Activity, ActivityKey, ActivityKeyTranslator, TranslateActivityKey};
use ebi_bpmn::ebi_arithmetic::Fraction;
use ebi_derive::ActivityKey;
use std::ops::Index;
use strum_macros::EnumIs;

pub const HEADER_FORMAT: &str = "format";
pub const HEADER_FORMAT_VALUE: &str = "powl-json";
pub const HEADER_FORMAT_VERSION: &str = "format_version";
pub const HEADER_FORMAT_VERSION_VALUE: &str = "1.0";
pub const CHOICE_GRAPH_START_ID: &str = "@start";
pub const CHOICE_GRAPH_END_ID: &str = "@end";

/// A Powl model is a block-structured tree-like model, introduced in (Kourani, van Zelst, Schuster, van der Aalst, 2025).
///
/// A Powl model has three types of nodes: activities, choice graphs and partial orders.
/// Powl models have strict validity requirements, amongst other things sortedness of edges and start and end nodes, as well as there not being transitivly redundant edges.
///
/// Please note that the only way to obtain mutable references to nodes is through [PartiallyOrderedWorkflowLanguage::edit()] and [PartiallyOrderedWorkflowLanguage::edit_unchecked()].
///
/// All methods whose name does not end in `_unchecked` guarantee that either the Powl remains valid or they return an error.
#[derive(ActivityKey, Clone, Debug)]
pub struct PartiallyOrderedWorkflowLanguage {
    activity_key: ActivityKey,
    tree: Vec<PowlNode>,
    keys: Keys,
}

impl Default for PartiallyOrderedWorkflowLanguage {
    fn default() -> Self {
        Self::new_with_activity_key(ActivityKey::default())
    }
}

impl PartiallyOrderedWorkflowLanguage {
    /// Create a new Powl from its components.
    ///
    /// Will return an error if the tree is not valid.
    pub fn new(activity_key: ActivityKey, tree: Vec<PowlNode>, keys: Keys) -> Result<Self> {
        let result = Self::new_unchecked(activity_key, tree, keys);
        result.validate()?;
        Ok(result)
    }

    /// Create a new Powl from its components.
    ///
    /// It is the responsibility of the caller to ensure the Powl is [valid](PartiallyOrderedWorkflowLanguage).
    pub fn new_unchecked(activity_key: ActivityKey, tree: Vec<PowlNode>, keys: Keys) -> Self {
        Self {
            activity_key,
            tree,
            keys,
        }
    }

    /// Create a new Powl with the given [crate::ActivityKey] and the empty language.
    pub fn new_with_activity_key(activity_key: ActivityKey) -> Self {
        Self {
            activity_key,
            tree: vec![],
            keys: Keys::default(),
        }
    }

    /// Returns the number of nodes in the tree.
    pub fn len(&self) -> usize {
        self.tree.len()
    }

    /// Returns whether the tree has any nodes.
    pub fn is_empty(&self) -> bool {
        self.tree.is_empty()
    }

    /// Returns an iterator over the nodes of the tree.
    pub fn nodes(&'_ self) -> impl Iterator<Item = &PowlNode> {
        self.tree.iter()
    }

    /// Find the node that comes after this node: the next sibling, and if that is not available, the next sibling up the tree.
    /// May return a non-existing node if there is no sibling.
    pub fn traverse(&self, node: usize) -> usize {
        match self.tree[node] {
            PowlNode::Activity { .. } => node + 1,
            PowlNode::PartialOrder {
                number_of_children, ..
            }
            | PowlNode::ChoiceGraph {
                number_of_children, ..
            } => {
                let mut n = node + 1;
                for _ in 0..number_of_children {
                    n = self.traverse(n);
                }
                n
            }
        }
    }

    /// Returns the number of children that the given node has, or `None` if the given node does not exist.
    pub fn get_number_of_children(&self, parent: usize) -> Option<usize> {
        match self.tree.get(parent)? {
            PowlNode::Activity { .. } => Some(0),
            PowlNode::PartialOrder {
                number_of_children, ..
            }
            | PowlNode::ChoiceGraph {
                number_of_children, ..
            } => Some(*number_of_children),
        }
    }

    /// Returns an iterator over the children of a node.
    pub fn get_children(&self, node: usize) -> PowlChildrenIterator<'_> {
        PowlChildrenIterator::new(self, node)
    }

    /// Returns the child with the given rank of the given node.
    pub fn get_child(&self, node: usize, child_rank: usize) -> usize {
        let mut i = node + 1;
        for _ in 0..child_rank {
            i = self.traverse(i);
        }
        i
    }

    /// Returns the parent of `node``, and the child rank of `node` in that parent.
    /// Notice that this is an expensive operation; avoid if possible.
    pub fn get_parent(&self, node: usize) -> Option<(usize, usize)> {
        if node == 0 {
            return None;
        }

        let mut potential_parent = node - 1;
        while self.traverse(potential_parent) <= node {
            potential_parent -= 1;
        }

        let child_rank = self.get_child_rank_with(potential_parent, node)?;

        Some((potential_parent, child_rank))
    }

    /// Return the rank of the child within parent that contains grandChild.
    /// If grandChild is not a child of parent, will return None.
    pub fn get_child_rank_with(&self, parent: usize, grand_child: usize) -> Option<usize> {
        for (child_rank, child) in self.get_children(parent).enumerate() {
            if self.is_parent_of(child, grand_child) {
                return Some(child_rank);
            }
        }
        None
    }

    /// Return whether the child is a direct or indirect child of parent.
    pub fn is_parent_of(&self, parent: usize, child: usize) -> bool {
        if parent > child {
            return false;
        }
        self.traverse(parent) > child
    }

    /// Returns whether the given node can produce the empty trace, and no other trace.
    /// Returns `false` if the node does not exist.
    pub fn only_empty_trace(&self, node: usize) -> bool {
        if node >= self.tree.len() {
            return false;
        }

        for child in node..self.traverse(node) {
            if let PowlNode::Activity { activity, .. } = self.tree[child]
                && activity.is_some()
            {
                return false;
            }
        }
        true
    }
}

impl Index<usize> for PartiallyOrderedWorkflowLanguage {
    type Output = PowlNode;

    fn index(&self, index: usize) -> &Self::Output {
        &self.tree[index]
    }
}

impl TranslateActivityKey for PartiallyOrderedWorkflowLanguage {
    fn translate_using_activity_key(&mut self, to_activity_key: &mut ActivityKey) {
        let translator = ActivityKeyTranslator::new(&self.activity_key, to_activity_key);

        // We do not alter the structure of the tree, and there is no sorting, so we can use the `_unchecked` variant.
        self.edit_unchecked(|tree| {
            for node in tree {
                if let PowlNode::Activity {
                    activity: Some(activity),
                    ..
                } = node
                {
                    translator.translate_activity_mut(activity);
                }
            }
        });
        self.activity_key = to_activity_key.clone();
    }
}

/// Represents a node in a Powl tree.
#[derive(Clone, Debug, EnumIs)]
pub enum PowlNode {
    Activity {
        id: Option<String>,
        activity: Option<Activity>,
        resource: Option<Activity>,
        role: Option<Activity>,
        cost: Option<Fraction>,
        lifecycle: Option<Activity>,
        skippable: bool,
        repeatable: bool,
        name: Option<String>,
        description: Option<String>,
    },
    PartialOrder {
        id: Option<String>,
        number_of_children: usize,
        /// Invariant: sorted by source (first key), then target (second key).
        /// Note: local indices.
        edges: Vec<(usize, usize)>,
        skippable: bool,
        repeatable: bool,
        name: Option<String>,
        description: Option<String>,
    },
    ChoiceGraph {
        id: Option<String>,
        number_of_children: usize,
        /// Invariant: sorted by source (first key), then target (second key).
        /// Note: local indices.
        edges: Vec<(usize, usize)>,
        /// Invariant: sorted
        /// Note: local indices.
        start_children: Vec<usize>,
        /// Invariant: sorted
        /// Note: local indices.
        end_children: Vec<usize>,
        skippable: bool,
        repeatable: bool,
        name: Option<String>,
        description: Option<String>,
    },
}

impl PowlNode {
    /// Returns the identifier of the node.
    pub fn id(&self) -> Option<&String> {
        match self {
            PowlNode::Activity { id, .. }
            | PowlNode::PartialOrder { id, .. }
            | PowlNode::ChoiceGraph { id, .. } => id.as_ref(),
        }
    }
}

pub struct PowlChildrenIterator<'a> {
    //children iterator
    powl: &'a PartiallyOrderedWorkflowLanguage,
    node: usize,
    now: Option<usize>,
    next: usize,
    count: usize,
}

impl<'a> PowlChildrenIterator<'a> {
    fn new(powl: &'a PartiallyOrderedWorkflowLanguage, node: usize) -> Self {
        Self {
            powl,
            node,
            now: None,
            next: node + 1,
            count: 0,
        }
    }
}

impl<'a> Iterator for PowlChildrenIterator<'a> {
    type Item = usize;

    fn next(&mut self) -> Option<Self::Item> {
        if self.count >= self.powl.get_number_of_children(self.node)? {
            return None;
        }
        self.count += 1;
        self.now = Some(self.next);
        self.next = self.powl.traverse(self.now.unwrap());
        Some(self.now.unwrap())
    }
}

#[derive(Debug, Clone, Default)]
pub struct Keys {
    lifecycle_key: ActivityKey,
    resource_key: ActivityKey,
    role_key: ActivityKey,
}

pub mod import {
    use super::CHOICE_GRAPH_START_ID;
    use crate::{
        EbiObject, Importable, PartiallyOrderedWorkflowLanguage, PowlNode,
        anyhow::{Result, anyhow},
        ebi_objects::partially_ordered_workflow_language::{
            CHOICE_GRAPH_END_ID, HEADER_FORMAT, HEADER_FORMAT_VALUE, HEADER_FORMAT_VERSION,
            HEADER_FORMAT_VERSION_VALUE, Keys,
        },
        json,
        traits::importable::{ImporterParameter, ImporterParameterValues, from_string},
    };
    use anyhow::Context;
    use ebi_activity_key::ActivityKey;
    use fnv::FnvBuildHasher;
    use serde_json::{Map, Value};
    use std::collections::HashMap;

    impl Importable for PartiallyOrderedWorkflowLanguage {
        const FILE_FORMAT_SPECIFICATION_LATEX: &str =
            "A partially ordered workflow language is a JSON structure.
        
        For instance:
        \\lstinputlisting[language=ebilines, style=boxed]{../testfiles/or_a_b.powl}";

        const IMPORTER_PARAMETERS: &[ImporterParameter] = &[];

        fn import_as_object(
            reader: &mut dyn std::io::BufRead,
            parameter_values: &ImporterParameterValues,
        ) -> Result<EbiObject> {
            Ok(EbiObject::PartiallyOrderedWorkflowLanguage(Self::import(
                reader,
                parameter_values,
            )?))
        }

        fn import(reader: &mut dyn std::io::BufRead, _: &ImporterParameterValues) -> Result<Self>
        where
            Self: Sized,
        {
            let json: Value = serde_json::from_reader(reader)?;
            let json = json::read_object(&json)
                .with_context(|| anyhow!("Expected the root element to be an object."))?;

            //verify format
            if json::read_string_from_object(json, HEADER_FORMAT)? != HEADER_FORMAT_VALUE {
                return Err(anyhow!(
                    "Expected field `{}` with string value `{}`.",
                    HEADER_FORMAT,
                    HEADER_FORMAT_VALUE
                ));
            }

            //verify version
            if json::read_string_from_object(json, HEADER_FORMAT_VERSION)?
                != HEADER_FORMAT_VERSION_VALUE
            {
                return Err(anyhow!(
                    "Expected field `{}` with string value `{}`.",
                    HEADER_FORMAT_VERSION,
                    HEADER_FORMAT_VERSION_VALUE
                ));
            }

            //read root model
            let json_root_model = json::read_object_from_object(json, "model")
                .with_context(|| anyhow!("Could not read root model."))?;

            let mut activity_key = ActivityKey::default();
            let mut keys = Keys::default();
            let nodes = import_node(json_root_model, &mut activity_key, &mut keys, true)
                .with_context(|| anyhow!("Reading root model."))?;

            Ok(Self {
                activity_key,
                tree: nodes,
                keys,
            })
        }
    }
    from_string!(PartiallyOrderedWorkflowLanguage);

    fn import_node(
        json_model: &Map<String, Value>,
        activity_key: &mut ActivityKey,
        keys: &mut Keys,
        is_root: bool,
    ) -> Result<Vec<PowlNode>> {
        //read id
        let id = if !is_root {
            let id = json::read_string_from_object(json_model, "id").with_context(|| {
                anyhow!("As this model is not at the root, a field `id` is mandatory, but missing.")
            })?;
            Some(id.clone())
        } else {
            None
        };

        //read skippable
        let skippable =
            json::read_bool_or_null_from_object(json_model, "skippable")?.unwrap_or(false);

        //read repeatable
        let repeatable =
            json::read_bool_or_null_from_object(json_model, "repeatable")?.unwrap_or(false);

        //read type
        match json::read_string_from_object(json_model, "type")
            .with_context(|| {
                anyhow!(
                    "{} should have a string field `type`.",
                    id_to_capitalised_string(&id)
                )
            })?
            .as_str()
        {
            "activity" => import_activity(
                json_model,
                activity_key,
                id.clone(),
                skippable,
                repeatable,
                keys,
            )
            .with_context(|| {
                anyhow!(
                    "{} is read as an activity model.",
                    id_to_capitalised_string(&id)
                )
            }),
            "partial_order" => import_partial_order(
                json_model,
                activity_key,
                id.clone(),
                skippable,
                repeatable,
                keys,
            )
            .with_context(|| {
                anyhow!(
                    "{} is read as a partial order model.",
                    id_to_capitalised_string(&id)
                )
            }),
            "choice_graph" => import_choice_graph(
                json_model,
                activity_key,
                id.clone(),
                skippable,
                repeatable,
                keys,
            )
            .with_context(|| {
                anyhow!(
                    "{} is read as a choice graph model.",
                    id_to_capitalised_string(&id)
                )
            }),
            x => Err(anyhow!(
                "{} has a type `{}`, but expected `activity`, `partial_order` or `choice_graph`.",
                id_to_capitalised_string(&id),
                x
            )),
        }
    }

    fn import_activity(
        json_model: &Map<String, Value>,
        activity_key: &mut ActivityKey,
        id: Option<String>,
        skippable: bool,
        repeatable: bool,
        keys: &mut Keys,
    ) -> Result<Vec<PowlNode>> {
        //read the attributes
        let (name, description, resource, role, cost, lifecycle) = if let Some(json_attributes) =
            json::read_object_or_null_from_object(json_model, "attributes")?
        {
            //read name
            let name = json::read_string_or_null_from_object(json_attributes, "name")?;

            //read description
            let description =
                json::read_string_or_null_from_object(json_attributes, "description")?;

            //read resource
            let resource = json::read_string_or_null_from_object(json_attributes, "resource")?
                .map(|x| keys.resource_key.label_to_activity(&x));

            //read role
            let role = json::read_string_or_null_from_object(json_attributes, "role")?
                .map(|x| keys.role_key.label_to_activity(&x));

            //read cost
            let cost = json::read_fraction_or_null_from_object(json_attributes, "cost")?;

            //read lifecycle
            let lifecycle = json::read_string_or_null_from_object(json_attributes, "lifecycle")?
                .map(|x| keys.lifecycle_key.label_to_activity(&x));

            (name, description, resource, role, cost, lifecycle)
        } else {
            (None, None, None, None, None, None)
        };

        //read the label
        let activity = json::read_string_or_null_from_object(json_model, "label")
            .with_context(|| {
                anyhow!(
                    "{} has a field `label`, which should be absent or of type string.",
                    id_to_capitalised_string(&id)
                )
            })?
            .map(|label| activity_key.label_to_activity(&label));

        Ok(vec![PowlNode::Activity {
            id,
            activity,
            skippable,
            repeatable,
            name,
            description,
            role,
            resource,
            cost,
            lifecycle,
        }])
    }

    fn import_partial_order(
        json_model: &Map<String, Value>,
        activity_key: &mut ActivityKey,
        id: Option<String>,
        skippable: bool,
        repeatable: bool,
        keys: &mut Keys,
    ) -> Result<Vec<PowlNode>> {
        //read basic attributes
        let (name, description) = read_attributes(json_model)
            .with_context(|| anyhow!("Reading attributes of {}.", id_to_string(&id)))?;

        //read children
        let (mut children, id_2_index) = read_nodes(json_model, activity_key, keys)
            .with_context(|| anyhow!("Reading children of node {}.", id_to_string(&id)))?;

        //read edges
        let mut edges = vec![];
        for (edge_index, json_edge) in json::read_list_from_object(json_model, "edges")
            .with_context(|| {
                anyhow!(
                    "Could not read the field `edges` of {}, which should be a list.",
                    id_to_string(&id)
                )
            })?
            .iter()
            .enumerate()
        {
            //transform to object
            let json_edge = json::read_object(json_edge).with_context(|| {
                anyhow!(
                    "Edge {} of {} should be an object.",
                    edge_index,
                    id_to_string(&id)
                )
            })?;

            //read source
            let source_id = json::read_string_from_object(json_edge, "source")
                .with_context(|| anyhow!("Expected `source` on edge {}.", edge_index))?;
            let source = *id_2_index.get(source_id).ok_or_else(|| {
                anyhow!(
                    "Non-existing source `{}` of edge `{}` of {} found.",
                    source_id,
                    edge_index,
                    id_to_string(&id)
                )
            })?;

            //read target
            let target_id =
                json::read_string_from_object(json_edge, "target").with_context(|| {
                    anyhow!(
                        "Could not read string field `target` on edge {} of {}.",
                        edge_index,
                        id_to_string(&id)
                    )
                })?;
            let target = *id_2_index.get(target_id).ok_or_else(|| {
                anyhow!(
                    "The target `{}` of edge `{}` is not the id of a child model of {}.",
                    target_id,
                    edge_index,
                    id_to_string(&id)
                )
            })?;

            edges.push((source, target));
        }
        edges.sort();

        let node = PowlNode::PartialOrder {
            id,
            number_of_children: id_2_index.len(),
            edges,
            skippable,
            repeatable,
            name,
            description,
        };

        node.validate()?;

        children.insert(0, node);
        Ok(children)
    }

    fn import_choice_graph(
        json_model: &Map<String, Value>,
        activity_key: &mut ActivityKey,
        id: Option<String>,
        skippable: bool,
        repeatable: bool,
        keys: &mut Keys,
    ) -> Result<Vec<PowlNode>> {
        //read basic attributes
        let (name, description) = read_attributes(json_model)
            .with_context(|| anyhow!("Reading attributes of {}.", id_to_string(&id)))?;

        //read children
        let (mut children, id_2_index) = read_nodes(json_model, activity_key, keys)
            .with_context(|| anyhow!("Reading nodes of {}.", id_to_string(&id)))?;

        //check for reserved ids
        if id_2_index.contains_key(CHOICE_GRAPH_START_ID) {
            return Err(anyhow!(
                "The id `{CHOICE_GRAPH_START_ID}` is reserved but is used for a sub-model of {}.",
                id_to_string(&id)
            ));
        }
        if id_2_index.contains_key(CHOICE_GRAPH_END_ID) {
            return Err(anyhow!(
                "The id `{CHOICE_GRAPH_END_ID}` is reserved but is used for a sub-model of {}.",
                id_to_string(&id)
            ));
        }

        //read edges
        let mut edges = vec![];
        let mut start_nodes = vec![];
        let mut end_nodes = vec![];
        for (edge_index, json_edge) in json::read_list_from_object(json_model, "edges")
            .with_context(|| {
                anyhow!(
                    "{} must have a list field `edges`.",
                    id_to_capitalised_string(&id)
                )
            })?
            .iter()
            .enumerate()
        {
            //transform to object
            let json_edge = json::read_object(json_edge).with_context(|| {
                anyhow!(
                    "Edge {} of {} should be an object.",
                    edge_index,
                    id_to_string(&id)
                )
            })?;

            //read source
            let source_id =
                json::read_string_from_object(json_edge, "source").with_context(|| {
                    anyhow!(
                        "Edge {} of {} should have a string field `source`.",
                        edge_index,
                        id_to_string(&id)
                    )
                })?;
            let source = if source_id == CHOICE_GRAPH_START_ID {
                None
            } else {
                Some(*id_2_index.get(source_id).ok_or_else(|| {
                    anyhow!(
                        "Edge {} of {} has a source `{}` which was not found as a child of {}.",
                        edge_index,
                        id_to_string(&id),
                        source_id,
                        id_to_string(&id)
                    )
                })?)
            };

            //read target
            let target_id =
                json::read_string_from_object(json_edge, "target").with_context(|| {
                    anyhow!(
                        "Edge {} of {} should have a string field `target`.",
                        edge_index,
                        id_to_string(&id)
                    )
                })?;
            let target = if target_id == CHOICE_GRAPH_END_ID {
                None
            } else {
                Some(*id_2_index.get(target_id).ok_or_else(|| {
                    anyhow!(
                        "Edge {} of {} has a target `{}` which was not found as a child of {}.",
                        edge_index,
                        id_to_string(&id),
                        target_id,
                        id_to_string(&id)
                    )
                })?)
            };

            match (source, target) {
                (None, None) => {
                    return Err(anyhow!(
                        "{} has an edge from start to end.",
                        id_to_capitalised_string(&id)
                    ));
                }
                (None, Some(target)) => {
                    //start edge
                    start_nodes.push(target);
                }
                (Some(source), None) => {
                    //end edge
                    end_nodes.push(source);
                }
                (Some(source), Some(target)) => {
                    //normal edge
                    edges.push((source, target));
                }
            }
        }
        edges.sort();
        start_nodes.sort();
        end_nodes.sort();

        //create the node
        let node = PowlNode::ChoiceGraph {
            id,
            number_of_children: id_2_index.len(),
            edges,
            start_children: start_nodes,
            end_children: end_nodes,
            skippable,
            repeatable,
            name,
            description,
        };

        //check connectivity
        node.validate()?;

        children.insert(0, node);
        Ok(children)
    }

    fn read_attributes(
        json_model: &Map<String, Value>,
    ) -> Result<(Option<String>, Option<String>)> {
        //read the attributes
        if let Some(json_attributes) =
            json::read_object_or_null_from_object(json_model, "attributes")?
        {
            //read name
            let name = json::read_string_or_null_from_object(json_attributes, "name")?;

            //read description
            let description =
                json::read_string_or_null_from_object(json_attributes, "description")?;

            Ok((name, description))
        } else {
            Ok((None, None))
        }
    }

    fn read_nodes(
        json_model: &Map<String, Value>,
        activity_key: &mut ActivityKey,
        keys: &mut Keys,
    ) -> Result<(Vec<PowlNode>, HashMap<String, usize, FnvBuildHasher>)> {
        let mut id_2_index = HashMap::<_, _, FnvBuildHasher>::default();
        let mut nodes: Vec<PowlNode> = vec![];
        for (node_index, json_node) in json::read_list_from_object(json_model, "nodes")
            .with_context(|| anyhow!("Reading `nodes` as a list."))?
            .iter()
            .enumerate()
        {
            //transform to object
            let json_node = json::read_object(json_node)
                .with_context(|| anyhow!("For node {}, expected an object.", node_index))?;

            //recurse
            let child: Vec<PowlNode> = import_node(json_node, activity_key, keys, false)
                .with_context(|| anyhow!("Reading node {}.", node_index))?;

            let child_id = child[0]
                .id()
                .ok_or_else(|| anyhow!("Non-root model {} has no id.", node_index))?
                .clone();

            //keep track of id
            if let Some(old_id) = id_2_index.insert(child_id, node_index) {
                //id seen twice
                return Err(anyhow!(
                    "The id `{}` was seen twice in the same model.",
                    nodes[old_id].id().unwrap()
                ));
            }

            nodes.extend(child);
        }

        if id_2_index.len() < 2 {
            return Err(anyhow!("The model has fewer than two children."));
        }

        Ok((nodes, id_2_index))
    }

    pub(crate) fn id_to_capitalised_string(id: &Option<String>) -> String {
        if let Some(id) = id {
            format!("Node {}", id)
        } else {
            "The root node".to_string()
        }
    }

    pub(crate) fn id_to_string(id: &Option<String>) -> String {
        if let Some(id) = id {
            format!("node `{}`", id)
        } else {
            "the root node".to_string()
        }
    }
}

pub mod validate {
    use std::collections::HashSet;

    use crate::{
        PartiallyOrderedWorkflowLanguage, PowlNode,
        anyhow::{Result, anyhow},
        ebi_objects::partially_ordered_workflow_language::{
            CHOICE_GRAPH_END_ID, CHOICE_GRAPH_START_ID,
            import::{id_to_capitalised_string, id_to_string},
        },
        strongly_connected_components::strongly_connected_components,
    };
    use bitvec::{bitvec, vec::BitVec};

    impl PartiallyOrderedWorkflowLanguage {
        /// Validates the Powl model against the Powl specification.
        pub fn validate(&self) -> Result<()> {
            for (node_i, node) in self.tree.iter().enumerate() {
                //validate the node itself
                node.validate()?;

                //check ids of children
                let mut children_ids = HashSet::new();
                for child_i in self.get_children(node_i) {
                    let child = &self[child_i];
                    if let Some(child_id) = child.id() {
                        // check that id is not duplicated
                        if !children_ids.insert(child_id) {
                            return Err(anyhow!(
                                "There are two children of {} that have the identifier `{child_id}`",
                                id_to_string(&node.id().cloned())
                            ));
                        }

                        // check that id is not reserved
                        if matches!(node, PowlNode::ChoiceGraph { .. }) {
                            if child_id == CHOICE_GRAPH_START_ID {
                                return Err(anyhow!(
                                    "Child {child_i} of {} has the identifier `{CHOICE_GRAPH_START_ID}`, which is reserved.",
                                    id_to_string(&node.id().cloned())
                                ));
                            } else if child_id == CHOICE_GRAPH_END_ID {
                                return Err(anyhow!(
                                    "Child {child_i} of {} has the identifier `{CHOICE_GRAPH_END_ID}`, which is reserved.",
                                    id_to_string(&node.id().cloned())
                                ));
                            }
                        }
                    } else {
                        // A child has no id
                        return Err(anyhow!(
                            "Child {} of {} has no identifier.",
                            child_i,
                            id_to_string(&node.id().cloned())
                        ));
                    }
                }
            }
            Ok(())
        }
    }

    impl PowlNode {
        /// Validates the node against the Powl specification.
        ///
        /// Does not recurse.
        pub fn validate(&self) -> Result<()> {
            match self {
                PowlNode::Activity { .. } => Ok(()),
                PowlNode::PartialOrder {
                    id,
                    number_of_children,
                    edges,
                    ..
                } => {
                    check_number_of_children(id, number_of_children)?;
                    check_edges(id, edges, number_of_children)?;

                    //check for cycles
                    {
                        let (sccs, _node_2_scc) =
                            strongly_connected_components(edges, *number_of_children);
                        if let Some(scc) = sccs.iter().find(|scc| scc.len() >= 2) {
                            //cycle detected
                            return Err(anyhow!(
                                "{} is a partial order and contains a cycle of its children {:?}.",
                                id_to_capitalised_string(id),
                                scc
                            ));
                        }
                    }

                    // check for transitive duplication
                    if let Some((source, target)) = find_transitive_edge(edges, *number_of_children)
                    {
                        return Err(anyhow!(
                            "The edge {} -> {} in {} is implied by a longer path and is therefore redundant.",
                            source,
                            target,
                            id_to_string(id)
                        ));
                    }

                    Ok(())
                }
                PowlNode::ChoiceGraph {
                    id,
                    number_of_children,
                    edges,
                    start_children,
                    end_children,
                    ..
                } => {
                    check_number_of_children(id, number_of_children)?;
                    check_edges(id, edges, number_of_children)?;

                    if !start_children.is_sorted() {
                        return Err(anyhow!(
                            "The start children of {} are not sorted.",
                            id_to_string(id)
                        ));
                    }

                    if !end_children.is_sorted() {
                        return Err(anyhow!(
                            "The end children of {} are not sorted.",
                            id_to_string(id)
                        ));
                    }

                    //check for duplicate start children
                    if let Some(w) = start_children.windows(2).find(|w| w[0] == w[1]) {
                        return Err(anyhow!(
                            "The node {} is a start node of {} more than once.",
                            w[0],
                            id_to_string(id)
                        ));
                    }

                    //check for duplicate end children
                    if let Some(w) = end_children.windows(2).find(|w| w[0] == w[1]) {
                        return Err(anyhow!(
                            "The node {} is a end node of {} more than once.",
                            w[0],
                            id_to_string(id)
                        ));
                    }

                    //check reachability
                    {
                        let mut seen_forward = bitvec![0; *number_of_children];
                        for child in start_children {
                            seen_forward.set(*child, true);
                        }
                        let mut seen_backward = bitvec![0; *number_of_children];
                        for child in end_children {
                            seen_backward.set(*child, true);
                        }

                        let mut changed = true;
                        while changed {
                            changed = false;
                            for (source, target) in edges {
                                if seen_backward[*target] && !seen_backward[*source] {
                                    seen_backward.set(*source, true);
                                    changed = true;
                                }
                                if seen_forward[*source] && !seen_forward[*target] {
                                    seen_forward.set(*target, true);
                                    changed = true;
                                }
                            }
                        }
                        {
                            let first_one = seen_forward.trailing_ones();
                            if first_one != *number_of_children {
                                return Err(anyhow!(
                                    "Child {} of {} cannot be reached.",
                                    first_one,
                                    id_to_string(id)
                                ));
                            }
                        }
                        {
                            let first_one = seen_backward.trailing_ones();
                            if first_one != *number_of_children {
                                return Err(anyhow!(
                                    "From child {} of {}, the parent's end cannot be reached.",
                                    first_one,
                                    id_to_string(id)
                                ));
                            }
                        }
                    }

                    Ok(())
                }
            }
        }
    }

    fn check_number_of_children(id: &Option<String>, number_of_children: &usize) -> Result<()> {
        //check for number of children
        if *number_of_children < 2 {
            return Err(anyhow!(
                "{} contains less than 2 children.",
                id_to_capitalised_string(id)
            ));
        }
        Ok(())
    }

    fn check_edges(
        id: &Option<String>,
        edges: &[(usize, usize)],
        number_of_children: &usize,
    ) -> Result<()> {
        //check edge bounds
        for (source, target) in edges {
            if source >= number_of_children {
                return Err(anyhow!(
                    "There is an edge {source} -> {target} in {} but its source was not found.",
                    id_to_string(id)
                ));
            }
            if target >= number_of_children {
                return Err(anyhow!(
                    "There is an edge {source} -> {target} in {} but its target was not found.",
                    id_to_string(id)
                ));
            }
        }

        //check for self-edges
        for (source, target) in edges {
            if source == target {
                return Err(anyhow!(
                    "A self-edge from and to child {} was found in {}.",
                    source,
                    id_to_string(id)
                ));
            }
        }

        //check edge sorting
        if !edges.is_sorted() {
            return Err(anyhow!("The edges of {} are not sorted.", id_to_string(id)));
        }

        //check for duplicate edges
        if let Some(w) = edges.windows(2).find(|w| w[0] == w[1]) {
            return Err(anyhow!(
                "The edge {} -> {} occurs more than once in {}.",
                w[0].0,
                w[0].1,
                id_to_string(id)
            ));
        }
        Ok(())
    }

    /// Returns an edge that is implied by a longer path, if any.
    /// Requires: all indices < `n`, and `edges` is acyclic.
    pub(super) fn find_transitive_edge(
        edges: &[(usize, usize)],
        number_of_children: usize,
    ) -> Option<(usize, usize)> {
        let mut successors = vec![Vec::new(); number_of_children];
        let mut predecessors = vec![Vec::new(); number_of_children];
        let mut remaining = vec![0usize; number_of_children]; // successors not yet processed
        for &(s, t) in edges {
            successors[s].push(t);
            predecessors[t].push(s);
            remaining[s] += 1;
        }

        // reach[u][v] is set iff there is a path of length >= 1 from u to v
        let mut reach: Vec<BitVec> = vec![bitvec![0; number_of_children]; number_of_children];

        // Start from the sinks; a node is ready once all its successors are done.
        let mut ready: Vec<usize> = (0..number_of_children)
            .filter(|&u| remaining[u] == 0)
            .collect();
        while let Some(u) = ready.pop() {
            // everything reachable from u in >= 2 steps
            let mut indirect: BitVec = bitvec![0; number_of_children];
            for &w in &successors[u] {
                indirect |= reach[w].as_bitslice();
            }

            // a direct edge whose target is also reachable indirectly is redundant
            for &v in &successors[u] {
                if indirect[v] {
                    return Some((u, v));
                }
            }

            // reach[u] = indirect ∪ direct successors
            for &v in &successors[u] {
                indirect.set(v, true);
            }
            reach[u] = indirect;

            for &p in &predecessors[u] {
                remaining[p] -= 1;
                if remaining[p] == 0 {
                    ready.push(p);
                }
            }
        }
        None
    }
}

pub mod edit {
    use crate::{PartiallyOrderedWorkflowLanguage, PowlNode};
    use anyhow::Result;

    impl PartiallyOrderedWorkflowLanguage {
        /// Perform any change on the Powl.
        ///
        /// This method is intended to perform multiple edits efficiently, however it performs checks afterwards.
        /// As such, it may be more efficient to use more specific edit methods when available.
        ///
        /// This method will return an error if the remaining tree is [invalid](PartiallyOrderedWorkflowLanguage).
        /// In case an error is returned, the tree may be left in an [invalid](PartiallyOrderedWorkflowLanguage) state.
        ///
        /// See also: [PartiallyOrderedWorkflowLanguage::edit_unchecked()].
        pub fn edit(
            &mut self,
            closure: impl FnOnce(&mut Vec<PowlNode>) -> Result<()>,
        ) -> Result<()> {
            closure(&mut self.tree)?;
            self.validate()
        }

        /// Change the Powl in a closure.
        ///
        /// This method is intended to perform multiple edits efficiently.
        /// It is the responsibility of the caller to ensure that the tree remains [valid](PartiallyOrderedWorkflowLanguage).
        ///
        /// See also: [PartiallyOrderedWorkflowLanguage::edit()].
        pub fn edit_unchecked(&mut self, closure: impl FnOnce(&mut Vec<PowlNode>)) {
            closure(&mut self.tree);
        }
    }

    impl PowlNode {
        /// Sets the id of the Powl node.
        /// It is the responsibility of the caller to ensure that there is no sibling with the same id.
        pub fn set_id_unchecked(&mut self, id: String) {
            let i = id;
            match self {
                PowlNode::Activity { id, .. }
                | PowlNode::ChoiceGraph { id, .. }
                | PowlNode::PartialOrder { id, .. } => *id = Some(i),
            }
        }

        pub fn set_skippable(&mut self, skippable: bool) {
            let s = skippable;
            match self {
                PowlNode::Activity { skippable, .. }
                | PowlNode::ChoiceGraph { skippable, .. }
                | PowlNode::PartialOrder { skippable, .. } => *skippable = s,
            }
        }

        pub fn set_repeatable(&mut self, repeatable: bool) {
            let r = repeatable;
            match self {
                PowlNode::Activity { repeatable, .. }
                | PowlNode::ChoiceGraph { repeatable, .. }
                | PowlNode::PartialOrder { repeatable, .. } => *repeatable = r,
            }
        }
    }
}

pub mod output {
    use crate::{
        EbiObject, Exportable, Infoable, PartiallyOrderedWorkflowLanguage, PowlNode,
        anyhow::{Result, anyhow},
        ebi_objects::partially_ordered_workflow_language::{
            CHOICE_GRAPH_END_ID, CHOICE_GRAPH_START_ID, HEADER_FORMAT, HEADER_FORMAT_VALUE,
            HEADER_FORMAT_VERSION, HEADER_FORMAT_VERSION_VALUE,
        },
    };
    use ebi_activity_key::HasActivityKey;
    use serde_json::{Map, Value, json};
    use std::fmt::Display;

    impl PartiallyOrderedWorkflowLanguage {
        /// Create a json representation.
        pub fn to_json(&self) -> Value {
            serde_json::json!(
                {
                    HEADER_FORMAT: HEADER_FORMAT_VALUE,
                    HEADER_FORMAT_VERSION: HEADER_FORMAT_VERSION_VALUE,
                    "model": if let Some(root) = self.tree.first() {
                        root.to_json(self, 0)
                    } else {
                        Value::Null
                    }
                }
            )
        }
    }

    impl Display for PartiallyOrderedWorkflowLanguage {
        fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
            let x = serde_json::to_string_pretty(&self.to_json()).unwrap();
            write!(f, "{}", x)
        }
    }

    impl Exportable for PartiallyOrderedWorkflowLanguage {
        fn export_from_object(object: EbiObject, f: &mut dyn std::io::Write) -> Result<()> {
            match object {
                EbiObject::PartiallyOrderedWorkflowLanguage(powl) => powl.export(f),
                EbiObject::ProcessTree(tree) => Self::from(tree).export(f),
                EbiObject::StochasticProcessTree(tree) => Self::from(tree).export(f),
                _ => Err(anyhow!(
                    "Cannot export {} {} as a partially ordered workflow language.",
                    object.get_type().get_article(),
                    object.get_type()
                )),
            }
        }

        fn export(&self, f: &mut dyn std::io::Write) -> Result<()> {
            Ok(write!(f, "{}", self)?)
        }
    }

    impl PowlNode {
        pub fn to_json(&self, powl: &PartiallyOrderedWorkflowLanguage, node_index: usize) -> Value {
            let mut result = Map::new();
            match self {
                PowlNode::Activity {
                    id,
                    activity,
                    resource,
                    role,
                    cost,
                    lifecycle,
                    skippable,
                    repeatable,
                    name,
                    description,
                } => {
                    result.insert("type".to_string(), json!("activity"));

                    write_common(&mut result, id, skippable, repeatable);

                    result.insert(
                        "label".to_string(),
                        if let Some(activity) = activity {
                            json!(powl.activity_key.activity_to_label(activity))
                        } else {
                            Value::Null
                        },
                    );

                    {
                        let mut attributes = Map::new();

                        if let Some(name) = name {
                            attributes.insert("name".to_string(), json!(name));
                        }

                        if let Some(description) = description {
                            attributes.insert("description".to_string(), json!(description));
                        }

                        if let Some(cost) = cost {
                            attributes.insert("cost".to_string(), Value::String(cost.to_string()));
                        }

                        if let Some(lifecycle) = lifecycle {
                            attributes.insert(
                                "lifecycle".to_string(),
                                json!(&powl.keys.lifecycle_key.activity_to_label(lifecycle)),
                            );
                        }

                        if let Some(resource) = resource {
                            attributes.insert(
                                "resource".to_string(),
                                json!(&powl.keys.resource_key.activity_to_label(resource)),
                            );
                        }

                        if let Some(role) = role {
                            attributes.insert(
                                "role".to_string(),
                                json!(&powl.keys.role_key.activity_to_label(role)),
                            );
                        }

                        if !attributes.is_empty() {
                            result.insert("attributes".to_string(), Value::Object(attributes));
                        }
                    }
                }
                PowlNode::PartialOrder {
                    id,
                    number_of_children: _,
                    edges,
                    skippable,
                    repeatable,
                    name,
                    description,
                } => {
                    result.insert("type".to_string(), json!("partial_order"));

                    write_common(&mut result, id, skippable, repeatable);

                    write_attributes(&mut result, name, description);

                    write_children(&mut result, powl, node_index);

                    result.insert(
                        "edges".to_string(),
                        json!(
                            edges
                                .iter()
                                .map(|(source_local_index, target_local_index)| {
                                    let source =
                                        &powl.tree[powl.get_child(node_index, *source_local_index)];
                                    let target =
                                        &powl.tree[powl.get_child(node_index, *target_local_index)];
                                    json!({
                                        "source": json!(source.id()),
                                        "target": json!(target.id())
                                    })
                                })
                                .collect::<Vec<_>>()
                        ),
                    );
                }
                PowlNode::ChoiceGraph {
                    id,
                    number_of_children: _,
                    edges,
                    start_children,
                    end_children,
                    skippable,
                    repeatable,
                    name,
                    description,
                } => {
                    result.insert("type".to_string(), json!("choice_graph"));

                    write_common(&mut result, id, skippable, repeatable);

                    write_attributes(&mut result, name, description);

                    write_children(&mut result, powl, node_index);

                    //edges
                    let mut json_edges = edges
                        .iter()
                        .map(|(source_local_index, target_local_index)| {
                            let source =
                                &powl.tree[powl.get_child(node_index, *source_local_index)];
                            let target =
                                &powl.tree[powl.get_child(node_index, *target_local_index)];
                            json!({
                                "source": json!(source.id()),
                                "target": json!(target.id())
                            })
                        })
                        .collect::<Vec<_>>();
                    //start edges
                    json_edges.extend(start_children.iter().map(|target_local_index| {
                        let target = &powl.tree[powl.get_child(node_index, *target_local_index)];
                        json!({
                            "source": CHOICE_GRAPH_START_ID,
                            "target": json!(target.id())
                        })
                    }));
                    //end edges
                    json_edges.extend(end_children.iter().map(|source_local_index| {
                        let source = &powl.tree[powl.get_child(node_index, *source_local_index)];
                        json!({
                            "source": json!(source.id()),
                            "target": CHOICE_GRAPH_END_ID
                        })
                    }));
                    result.insert("edges".to_string(), json!(json_edges));
                }
            };

            Value::Object(result)
        }
    }

    fn write_children(
        result: &mut Map<String, Value>,
        powl: &PartiallyOrderedWorkflowLanguage,
        node_index: usize,
    ) {
        result.insert(
            "nodes".to_string(),
            json!(
                powl.get_children(node_index)
                    .map(|child_index| powl.tree[child_index].to_json(powl, child_index))
                    .collect::<Vec<_>>()
            ),
        );
    }

    fn write_common(
        result: &mut Map<String, Value>,
        id: &Option<String>,
        skippable: &bool,
        repeatable: &bool,
    ) {
        if let Some(id) = id {
            result.insert("id".to_string(), Value::String(id.to_string()));
        }

        if *skippable {
            result.insert("skippable".to_string(), Value::Bool(*skippable));
        }

        if *repeatable {
            result.insert("repeatable".to_string(), Value::Bool(*repeatable));
        }
    }

    fn write_attributes(
        result: &mut Map<String, Value>,
        name: &Option<String>,
        description: &Option<String>,
    ) {
        {
            let mut attributes = Map::new();

            if let Some(name) = name {
                attributes.insert("name".to_string(), json!(name));
            }

            if let Some(description) = description {
                attributes.insert("description".to_string(), json!(description));
            }

            if !attributes.is_empty() {
                result.insert("attributes".to_string(), Value::Object(attributes));
            }
        }
    }

    impl Infoable for PartiallyOrderedWorkflowLanguage {
        fn info(&self, f: &mut impl std::io::Write) -> Result<()> {
            writeln!(f, "Number of nodes\t\t{}", self.len())?;
            writeln!(f, "Number of activities\t\t{}", self.activity_key().len())?;

            writeln!(f)?;
            self.activity_key().info(f)?;

            Ok(writeln!(f)?)
        }
    }
}

pub mod graph {
    use crate::{
        Graphable, PartiallyOrderedWorkflowLanguage, PowlNode, anyhow::Result, traits::graphable,
    };
    use layout::{adt::dag::NodeHandle, core::base::Orientation, topo::layout::VisualGraph};

    impl Graphable for PartiallyOrderedWorkflowLanguage {
        fn to_dot(&self) -> Result<VisualGraph> {
            let mut graph = VisualGraph::new(Orientation::LeftToRight);
            if let Some(root) = self.tree.first() {
                root.to_dot(self, &mut graph, 0);
            }
            Ok(graph)
        }
    }

    impl PowlNode {
        pub fn to_dot(
            &self,
            powl: &PartiallyOrderedWorkflowLanguage,
            graph: &mut VisualGraph,
            node_index: usize,
        ) -> (NodeHandle, NodeHandle) {
            match self {
                PowlNode::Activity { activity: None, .. } => {
                    let t = graphable::create_silent_transition(graph, "");
                    (t, t)
                }
                PowlNode::Activity {
                    activity: Some(activity),
                    skippable,
                    repeatable,
                    ..
                } => {
                    let cardinality = match (skippable, repeatable) {
                        (true, true) => "*",
                        (true, false) => "?",
                        (false, true) => "+",
                        (false, false) => "",
                    };
                    let t = graphable::create_transition(
                        graph,
                        powl.activity_key.activity_to_label(activity),
                        cardinality,
                    );
                    (t, t)
                }
                PowlNode::PartialOrder {
                    number_of_children,
                    edges,
                    ..
                } => {
                    //children
                    let index_2_handles = powl
                        .get_children(node_index)
                        .map(|child_index| {
                            let child = &powl.tree[child_index];
                            let (child_entry, child_exit) = child.to_dot(powl, graph, child_index);
                            let pre_entry = graphable::create_gateway(graph, "+");
                            let post_exit = graphable::create_gateway(graph, "+");
                            graphable::create_edge(graph, &pre_entry, &child_entry, "");
                            graphable::create_edge(graph, &child_exit, &post_exit, "");
                            (pre_entry, post_exit)
                        })
                        .collect::<Vec<_>>();

                    let mut is_start = vec![true; *number_of_children];
                    let mut is_end = vec![true; *number_of_children];

                    //edges
                    for (source_index, target_index) in edges {
                        let source = index_2_handles[*source_index].1;
                        let target = index_2_handles[*target_index].0;
                        graphable::create_edge(graph, &source, &target, "");

                        is_start[*target_index] = false;
                        is_end[*source_index] = false;
                    }

                    //start edges
                    let start = graphable::create_gateway(graph, "+");
                    for (target_index, x) in is_start.into_iter().enumerate() {
                        if x {
                            let target = index_2_handles[target_index].0;
                            graphable::create_edge(graph, &start, &target, "");
                        }
                    }

                    let end = graphable::create_gateway(graph, "+");
                    for (source_index, x) in is_end.into_iter().enumerate() {
                        if x {
                            let source = index_2_handles[source_index].1;
                            graphable::create_edge(graph, &source, &end, "");
                        }
                    }

                    (start, end)
                }
                PowlNode::ChoiceGraph {
                    edges,
                    start_children,
                    end_children,
                    ..
                } => {
                    //children
                    let index_2_handles = powl
                        .get_children(node_index)
                        .map(|child_index| {
                            let child = &powl.tree[child_index];
                            let (child_entry, child_exit) = child.to_dot(powl, graph, child_index);
                            let pre_entry = graphable::create_gateway(graph, "x");
                            let post_exit = graphable::create_gateway(graph, "x");
                            graphable::create_edge(graph, &pre_entry, &child_entry, "");
                            graphable::create_edge(graph, &child_exit, &post_exit, "");
                            (pre_entry, post_exit)
                        })
                        .collect::<Vec<_>>();

                    //edges
                    for (source_index, target_index) in edges {
                        let source = index_2_handles[*source_index].1;
                        let target = index_2_handles[*target_index].0;
                        graphable::create_edge(graph, &source, &target, "");
                    }

                    //start edges
                    let start = graphable::create_gateway(graph, "x");
                    for target_index in start_children {
                        let target = index_2_handles[*target_index].0;
                        graphable::create_edge(graph, &start, &target, "");
                    }

                    let end = graphable::create_gateway(graph, "x");
                    for source_index in end_children {
                        let source = index_2_handles[*source_index].1;
                        graphable::create_edge(graph, &source, &end, "");
                    }

                    (start, end)
                }
            }
        }
    }
}

pub mod semantics {
    use crate::{
        NodeState, PartiallyOrderedWorkflowLanguage, TransitionIndex, TreeMarking,
        anyhow::{Result, anyhow},
        ebi_objects::partially_ordered_workflow_language::PowlNode,
    };
    use ebi_activity_key::Activity;
    use strum_macros::EnumIs;

    #[derive(EnumIs)]
    enum TransitionType {
        Start,
        Execute,
        End,
    }

    #[derive(EnumIs)]
    enum NodeType {
        Activity,
        PartialOrder,
        ChoiceGraph,
    }

    pub fn get_initial_state(tree: &PartiallyOrderedWorkflowLanguage) -> Option<TreeMarking> {
        if tree.tree.is_empty() {
            None
        } else {
            let mut marking = TreeMarking::new(tree.len());
            marking
                .states
                .iter_mut()
                .for_each(|x| *x = NodeState::Enabled);
            Some(marking)
        }
    }

    /// Strategy: do not perform any checking and just update the current node as requested.
    pub fn execute_transition(
        tree: &PartiallyOrderedWorkflowLanguage,
        state: &mut TreeMarking,
        transition: TransitionIndex,
    ) -> Result<()> {
        let (node_index, node_type, transition_type, _, _, _) =
            transition_2_node_type(tree, transition)
                .ok_or_else(|| anyhow!("Transition not found."))?;
        match transition_type {
            TransitionType::Start => {
                //if our parent is a choice graph, reset all children
                if let Some((parent_index, _)) = tree.get_parent(node_index)
                    && tree.tree[parent_index].is_choice_graph()
                {
                    for child in (parent_index + 1)..tree.traverse(parent_index) {
                        state[child] = NodeState::Enabled;
                    }
                }
                //start the current child
                state[node_index] = NodeState::Started;
            }
            TransitionType::Execute => {
                state[node_index] = NodeState::NotYetExecuted;
                //reset all children
                if !node_type.is_activity() {
                    for child in (node_index + 1)..tree.traverse(node_index) {
                        state[child] = NodeState::Enabled;
                    }
                }
            }
            TransitionType::End => {
                state[node_index] = NodeState::Closed;
                //close all children
                if !node_type.is_activity() {
                    for child in (node_index + 1)..tree.traverse(node_index) {
                        state[child] = NodeState::Closed;
                    }
                }
            }
        }
        Ok(())
    }

    pub fn is_final_state(_tree: &PartiallyOrderedWorkflowLanguage, state: &TreeMarking) -> bool {
        if state.states.is_empty() {
            false
        } else {
            state.states[0].is_closed()
        }
    }

    pub fn is_transition_silent(
        tree: &PartiallyOrderedWorkflowLanguage,
        transition: TransitionIndex,
    ) -> bool {
        if let Some((_, _, transition_type, _, _, activity)) =
            transition_2_node_type(tree, transition)
        {
            !(activity.is_some() && transition_type.is_execute())
        } else {
            false
        }
    }

    pub fn get_transition_activity(
        tree: &PartiallyOrderedWorkflowLanguage,
        transition: TransitionIndex,
    ) -> Option<Activity> {
        let (_, node_type, transition_type, _, _, activity) =
            transition_2_node_type(tree, transition)?;
        if transition_type.is_execute() {
            match node_type {
                NodeType::Activity => activity,
                NodeType::PartialOrder | NodeType::ChoiceGraph => None,
            }
        } else {
            None
        }
    }

    pub fn get_enabled_transitions(
        tree: &PartiallyOrderedWorkflowLanguage,
        state: &TreeMarking,
    ) -> Vec<TransitionIndex> {
        enabled_transitions(tree, state, 0)
    }

    fn enabled_transitions(
        powl: &PartiallyOrderedWorkflowLanguage,
        state: &TreeMarking,
        node_index: usize,
    ) -> Vec<TransitionIndex> {
        if node_index >= state.states.len() {
            return vec![];
        }

        let t_start = node_index * 3;
        let t_execute = node_index * 3 + 1;
        let t_close = node_index * 3 + 2;

        match (&powl.tree[node_index], state.states[node_index]) {
            (_, NodeState::Enabled) => {
                //given that we are here in the recursion, we can start the node, which means that we will not recurse further
                vec![t_start]
            }
            (_, NodeState::Closed) => {
                //this node is closed and there's nothing to execute
                vec![]
            }

            //started
            (
                PowlNode::Activity {
                    skippable: false, ..
                }
                | PowlNode::PartialOrder {
                    skippable: false, ..
                }
                | PowlNode::ChoiceGraph {
                    skippable: false, ..
                },
                NodeState::Started,
            ) => {
                //once or one-or-more
                vec![t_execute]
            }
            (
                PowlNode::Activity {
                    skippable: true, ..
                }
                | PowlNode::PartialOrder {
                    skippable: true, ..
                }
                | PowlNode::ChoiceGraph {
                    skippable: true, ..
                },
                NodeState::Started,
            ) => {
                //zero-or-one or zero-or-more
                vec![t_execute, t_close]
            }

            //activity executed
            (
                PowlNode::Activity {
                    repeatable: false, ..
                },
                NodeState::NotYetExecuted,
            ) => {
                //once or zero-or-once activity
                vec![t_close]
            }
            (
                PowlNode::Activity {
                    repeatable: true, ..
                },
                NodeState::NotYetExecuted,
            ) => {
                //zero-or-more or one-or-more activity
                vec![t_execute, t_close]
            }

            //partial order executed
            (
                PowlNode::PartialOrder {
                    repeatable,
                    number_of_children,
                    edges,
                    ..
                },
                NodeState::NotYetExecuted,
            ) => {
                //zero-or-one or zero-or-more
                enabled_transitions_partial_order_execute(
                    powl,
                    state,
                    node_index,
                    *repeatable,
                    *number_of_children,
                    edges,
                )
            }

            //choice graph executed
            (
                PowlNode::ChoiceGraph {
                    repeatable,
                    edges,
                    start_children,
                    end_children,
                    ..
                },
                NodeState::NotYetExecuted,
            ) => {
                //zero-or-one or zero-or-more
                enabled_transitions_choice_graph_execute(
                    powl,
                    state,
                    node_index,
                    *repeatable,
                    edges,
                    start_children,
                    end_children,
                )
            }
        }
    }

    //execute a choice graph
    fn enabled_transitions_choice_graph_execute(
        powl: &PartiallyOrderedWorkflowLanguage,
        state: &TreeMarking,
        node_index: usize,
        repeatable: bool,
        edges: &[(usize, usize)],
        start_children: &[usize],
        end_children: &[usize],
    ) -> Vec<usize> {
        let t_execute = node_index * 3 + 1;
        let t_close = node_index * 3 + 2;

        //if any child has started execution, allow it to continue (there can only be one such child in a choice graph)
        for child_index in powl.get_children(node_index) {
            if state.states[child_index] == NodeState::Started
                || state.states[child_index] == NodeState::NotYetExecuted
            {
                return enabled_transitions(powl, state, child_index);
            }
        }

        //if no child has started yet, we can start the choice graph
        if powl
            .get_children(node_index)
            .all(|child_index| state.states[child_index] == NodeState::Enabled)
        {
            //start the choice graph
            return start_children
                .iter()
                .map(|child_rank| powl.get_child(node_index, *child_rank) * 3)
                .collect();
        }

        let mut result = vec![];
        if end_children
            .iter()
            .map(|child_rank| powl.get_child(node_index, *child_rank))
            .any(|child_index| state.states[child_index] == NodeState::Closed)
        {
            result.push(t_close);
            // one end child is closed; we can close this node
            if repeatable {
                // if it is repeatable, we can execute it again
                result.push(t_execute)
            }
        }

        //a node with an incoming edge from a closed node can start
        for (source_rank, target_rank) in edges {
            let source = powl.get_child(node_index, *source_rank);
            let target = powl.get_child(node_index, *target_rank);

            if state.states[source] == NodeState::Closed
                && state.states[target] == NodeState::Enabled
            {
                //source is closed, which means that target can start
                result.push(target * 3);
            }
        }

        result
    }

    //execute a partial order
    fn enabled_transitions_partial_order_execute(
        powl: &PartiallyOrderedWorkflowLanguage,
        state: &TreeMarking,
        node_index: usize,
        repeatable: bool,
        number_of_children: usize,
        edges: &Vec<(usize, usize)>,
    ) -> Vec<usize> {
        let t_execute = node_index * 3 + 1;
        let t_close = node_index * 3 + 2;

        if powl
            .get_children(node_index)
            .all(|child_index| state[child_index] == NodeState::Closed)
        {
            // all children are closed; we can close (or repeat) this node
            if repeatable {
                return vec![t_execute, t_close];
            } else {
                return vec![t_close];
            }
        }

        let mut result = vec![];

        //gather for each child whether all predecessors are closed
        let mut child_rank_2_all_predecessors_closed = vec![true; number_of_children];
        for (source_rank, target_rank) in edges {
            let source_index = powl.get_child(node_index, *source_rank);
            if state.states[source_index] != NodeState::Closed {
                child_rank_2_all_predecessors_closed[*target_rank] = false;
            }
        }

        for (child_rank, all_predecessors_closed) in
            child_rank_2_all_predecessors_closed.into_iter().enumerate()
        {
            if all_predecessors_closed {
                let child_index = powl.get_child(node_index, child_rank);
                result.extend(enabled_transitions(powl, state, child_index));
            }
        }

        result
    }

    fn transition_2_node_type(
        powl: &PartiallyOrderedWorkflowLanguage,
        transition: usize,
    ) -> Option<(
        usize,
        NodeType,
        TransitionType,
        bool,
        bool,
        Option<Activity>,
    )> {
        let node_index = transition / 3;
        let node = powl.tree.get(node_index)?;
        let transition_type = match transition % 3 {
            0 => TransitionType::Start,
            1 => TransitionType::Execute,
            _ => TransitionType::End,
        };

        Some(match node {
            PowlNode::Activity {
                skippable,
                repeatable,
                activity,
                ..
            } => (
                node_index,
                NodeType::Activity,
                transition_type,
                *skippable,
                *repeatable,
                *activity,
            ),
            PowlNode::PartialOrder {
                skippable,
                repeatable,
                ..
            } => (
                node_index,
                NodeType::PartialOrder,
                transition_type,
                *skippable,
                *repeatable,
                None,
            ),
            PowlNode::ChoiceGraph {
                skippable,
                repeatable,
                ..
            } => (
                node_index,
                NodeType::ChoiceGraph,
                transition_type,
                *skippable,
                *repeatable,
                None,
            ),
        })
    }
}

#[cfg(any(test, doctest, feature = "testactivities"))]
impl ebi_activity_key::TestActivityKey for PartiallyOrderedWorkflowLanguage {
    fn test_activity_key(&self) {
        self.nodes().for_each(|node| {
            if let PowlNode::Activity {
                activity: Some(activity),
                ..
            } = node
            {
                self.activity_key.assert_activity_is_of_key(&activity);
            }
        });
    }
}

#[cfg(test)]
mod tests {
    use crate::{
        ProcessTreeMarkupLanguage,
        ebi_objects::{
            partially_ordered_workflow_language::{
                PartiallyOrderedWorkflowLanguage, validate::find_transitive_edge,
            },
            scalable_vector_graphics::ToSVG,
        },
    };
    use ebi_activity_key::{HasActivityKey, TestActivityKey, TranslateActivityKey};
    use std::fs;

    #[test]
    fn import() {
        let fin = fs::read_to_string("testfiles/sepsis.powl").unwrap();
        let powl = fin.parse::<PartiallyOrderedWorkflowLanguage>().unwrap();

        let fin2 = powl.to_string();
        let powl2 = fin2.parse::<PartiallyOrderedWorkflowLanguage>().unwrap();

        let fin3 = powl2.to_string();
        let _powl3 = fin3.parse::<PartiallyOrderedWorkflowLanguage>().unwrap();

        assert_eq!(fin2, fin3);
    }

    #[test]
    fn import_partial_order_cycle() {
        let fin = fs::read_to_string("testfiles/and_a_b_invalid.powl").unwrap();
        assert!(fin.parse::<PartiallyOrderedWorkflowLanguage>().is_err());
    }

    #[test]
    fn graphable() {
        let fin = fs::read_to_string("testfiles/request_handling.powl").unwrap();
        let powl = fin.parse::<PartiallyOrderedWorkflowLanguage>().unwrap();
        let _svg = powl.to_svg().unwrap();
    }

    #[test]
    fn translate() {
        let fin = fs::read_to_string("testfiles/or_a_b.powl").unwrap();
        let mut model1 = fin.parse::<PartiallyOrderedWorkflowLanguage>().unwrap();

        let fin2 = fs::read_to_string("testfiles/aa-ab-ba.ptml").unwrap();
        let mut model2 = fin2.parse::<ProcessTreeMarkupLanguage>().unwrap();

        model1.translate_using_activity_key(model2.activity_key_mut());

        model2.test_activity_key();
        model1.test_activity_key();
    }

    #[test]
    fn triangle_is_detected() {
        // 0 -> 1 -> 2, plus the shortcut 0 -> 2
        let edges = [(0, 1), (0, 2), (1, 2)];
        assert_eq!(find_transitive_edge(&edges, 3), Some((0, 2)));
    }

    #[test]
    fn chain_is_fine() {
        let edges = [(0, 1), (1, 2), (2, 3)];
        assert_eq!(find_transitive_edge(&edges, 4), None);
    }

    #[test]
    fn diamond_is_fine() {
        // two disjoint paths from 0 to 3: neither edge is implied
        let edges = [(0, 1), (0, 2), (1, 3), (2, 3)];
        assert_eq!(find_transitive_edge(&edges, 4), None);
    }

    #[test]
    fn shortcut_over_long_path_is_detected() {
        let edges = [(0, 1), (1, 2), (2, 3), (0, 3)];
        assert_eq!(find_transitive_edge(&edges, 4), Some((0, 3)));
    }

    #[test]
    fn disconnected_components_are_fine() {
        let edges = [(0, 1), (2, 3)];
        assert_eq!(find_transitive_edge(&edges, 4), None);
    }

    #[test]
    fn no_edges() {
        assert_eq!(find_transitive_edge(&[], 3), None);
    }

    /// n > 64 so the bitsets span more than one u64 word.
    #[test]
    fn crosses_word_boundary() {
        let n = 70;
        let mut edges: Vec<(usize, usize)> = (0..n - 1).map(|i| (i, i + 1)).collect();
        assert_eq!(find_transitive_edge(&edges, n), None);

        edges.push((0, n - 1));
        assert_eq!(find_transitive_edge(&edges, n), Some((0, n - 1)));
    }
}
