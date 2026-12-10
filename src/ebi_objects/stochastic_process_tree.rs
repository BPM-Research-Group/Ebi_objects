use super::process_tree::graph::Gateway;
use crate::{
    ActivityKey, EbiObject, Exportable, Importable, TreeNode, TreeOperator,
    ebi_objects::process_tree::{edit::tree_edit, graph::tree_graphable, tree},
    line_reader::LineReader,
    traits::{
        graphable,
        importable::{ImporterParameter, ImporterParameterValues, from_string},
    },
};
use ebi_activity_key::HasActivityKey;
#[cfg(any(test, doctest, feature = "testactivities"))]
use ebi_activity_key::TestActivityKey;
use ebi_bpmn::ebi_arithmetic::{
    Fraction, Signed, Zero,
    anyhow::{Context, Result, anyhow},
};
use ebi_derive::ActivityKey;
use layout::topo::layout::VisualGraph;
use std::{fmt::Display, sync::OnceLock};

pub const HEADER: &str = "stochastic process tree";

/// A tree is valid if every operator node has at least one child (loops: two), there is only one node without parent, there is no shortage or surplus of children or weights, and every weight is positive.
/// All methods whose name does not end in `_unchecked` guarantee that either the tree is valid or they return an error.
#[derive(Debug, ActivityKey, Clone, Default)]
pub struct StochasticProcessTree {
    activity_key: ActivityKey,
    pub(crate) tree: Vec<TreeNode>,

    /// Weights must be strictly positive; no deadlocks or livelocks in trees. Indices are transitions, not nodes.
    transition_2_weight: Vec<Fraction>,

    /// Weights must be strictly positive.
    termination_weight: Fraction,

    cache_transition_2_node: OnceLock<Vec<usize>>,

    /// Node -> next node after last child
    cache_traverse: OnceLock<Vec<usize>>,

    /// The parent of node, and the rank of the child.
    cache_node_2_parent: OnceLock<Vec<(usize, usize)>>,
}

impl StochasticProcessTree {
    pub fn new(
        activity_key: ActivityKey,
        tree: Vec<TreeNode>,
        weights: Vec<Fraction>,
        termination_weight: Fraction,
    ) -> Self {
        Self {
            activity_key,
            tree,
            transition_2_weight: weights,
            termination_weight,
            cache_traverse: OnceLock::new(),
            cache_transition_2_node: OnceLock::new(),
            cache_node_2_parent: OnceLock::new(),
        }
    }

    /// Creates a new stochastic process tree with the empty language.
    pub fn new_empty_language() -> Self {
        Self::new_with_activity_key(ActivityKey::default())
    }

    /// Creates a new stochastic process tree with the empty language and the given [crate::ActivityKey].
    pub fn new_with_activity_key(activity_key: ActivityKey) -> Self {
        Self {
            activity_key,
            tree: vec![],
            transition_2_weight: vec![],
            termination_weight: Fraction::zero(),
            cache_traverse: OnceLock::new(),
            cache_transition_2_node: OnceLock::new(),
            cache_node_2_parent: OnceLock::new(),
        }
    }

    pub fn take(self) -> (ActivityKey, Vec<TreeNode>, Vec<Fraction>, Fraction) {
        (
            self.activity_key,
            self.tree,
            self.transition_2_weight,
            self.termination_weight,
        )
    }

    fn remove_internal_do(&mut self, node: usize) {
        if let Some(transition) = self.node_to_transition(node) {
            //node is a transition; remove its weight
            self.transition_2_weight.remove(transition);
        }
        self.tree.remove(node);
    }

    pub fn node_to_string(
        &self,
        indent: usize,
        node: usize,
        f: &mut std::fmt::Formatter<'_>,
    ) -> Result<usize> {
        let id = "\t".repeat(indent);
        match &self.tree[node] {
            TreeNode::Tau => {
                writeln!(
                    f,
                    "{}tau\n{}# weight node {}\n{}{}",
                    id,
                    id,
                    node,
                    id,
                    self.transition_2_weight[self.node_to_transition(node).unwrap()]
                )?;
                Ok(node + 1)
            }
            TreeNode::Activity(activity) => {
                writeln!(
                    f,
                    "{}activity {}\n{}# weight node {}\n{}{}",
                    id,
                    self.activity_key.activity_to_label(activity),
                    id,
                    node,
                    id,
                    self.transition_2_weight[self.node_to_transition(node).unwrap()]
                )?;
                Ok(node + 1)
            }
            TreeNode::Operator(operator, number_of_children) => {
                writeln!(f, "{}{}", id, operator)?;
                writeln!(
                    f,
                    "{}# number of children\n{}{}",
                    id, id, number_of_children
                )?;
                let mut child = node + 1;
                for _ in 0..*number_of_children {
                    child = self.node_to_string(indent + 1, child, f)?;
                }
                Ok(child)
            }
        }
    }

    ///read one node, recursively
    fn string_to_tree(
        lreader: &mut LineReader<'_>,
        tree: &mut Vec<TreeNode>,
        weights: &mut Vec<Fraction>,
        activity_key: &mut ActivityKey,
        root: bool,
    ) -> Result<()> {
        let node_type_line = match lreader.next_line_string().with_context(|| {
            format!(
                "Failed to read node {} at line {}",
                tree.len(),
                lreader.get_last_line_number()
            )
        }) {
            Ok(x) => x,
            Err(e) => {
                if root {
                    //The root may be missing: then, we have an empty tree.
                    return Ok(());
                } else {
                    return Err(e);
                }
            }
        };

        if node_type_line.trim_start().starts_with("tau") {
            let weight = lreader.next_line_weight().with_context(|| {
                format!(
                    "failed to read weight of node {} at line {}",
                    tree.len(),
                    lreader.get_last_line_number()
                )
            })?;
            if !weight.is_positive() {
                return Err(anyhow!(
                    "weight of node {} at line {} is not positive",
                    tree.len(),
                    lreader.get_last_line_number()
                ));
            }
            weights.push(weight);
            tree.push(TreeNode::Tau);
        } else if node_type_line.trim_start().starts_with("activity ") {
            let label = node_type_line.trim_start()[9..].to_string();
            let activity = activity_key.label_to_activity(&label);

            let weight = lreader.next_line_weight().with_context(|| {
                format!(
                    "failed to read weight of node {} at line {}",
                    tree.len(),
                    lreader.get_last_line_number()
                )
            })?;
            if !weight.is_positive() {
                return Err(anyhow!(
                    "weight of node {} at line {} is not positive",
                    tree.len(),
                    lreader.get_last_line_number()
                ));
            }
            weights.push(weight);

            tree.push(TreeNode::Activity(activity));
        } else if let Ok(operator) = node_type_line
            .trim_start()
            .trim_end()
            .parse::<TreeOperator>()
        {
            let number_of_children = lreader.next_line_index().with_context(|| {
                format!(
                    "failed to read number of children for node {} at line {}",
                    tree.len(),
                    lreader.get_last_line_number()
                )
            })?;
            if number_of_children < 1 {
                return Err(anyhow!(
                    "loop node ending at node {} at line {} has no children",
                    tree.len(),
                    lreader.get_last_line_number()
                ));
            }
            tree.push(TreeNode::Operator(operator, number_of_children));
            for _ in 0..number_of_children {
                Self::string_to_tree(lreader, tree, weights, activity_key, false)?;
            }
        } else if root && node_type_line.trim_start().is_empty() {
            //empty tree
            return Ok(());
        } else {
            return Err(anyhow!(
                "could not parse type of node {} at line {}; Expected `tau`, `activity`, `concurrent`, `interleaved`, `or`, `sequence` or `xor`",
                tree.len(),
                lreader.get_last_line_number()
            ));
        }

        Ok(())
    }

    fn node_to_dot(
        &self,
        graph: &mut VisualGraph,
        node: usize,
        entry: &Gateway,
        exit: &Gateway,
    ) -> usize {
        match self.tree[node] {
            TreeNode::Tau => {
                graphable::create_edge(graph, entry.handle(), exit.handle(), "");
                node + 1
            }
            TreeNode::Activity(activity) => {
                let transition = graphable::create_transition(
                    graph,
                    self.activity_key.activity_to_label(&activity),
                    "",
                );
                graphable::create_edge(graph, entry.handle(), &transition, "");
                graphable::create_edge(graph, &transition, exit.handle(), "");
                node + 1
            }
            TreeNode::Operator(TreeOperator::Xor, number_of_children) => {
                let mut child = node + 1;
                let child_entry = if !entry.is_xor() {
                    let x = Gateway::Xor(graphable::create_dot(graph));
                    graphable::create_edge(graph, entry.handle(), x.handle(), "");
                    x
                } else {
                    *entry
                };
                let child_exit = if !entry.is_xor() {
                    let x = Gateway::Xor(graphable::create_dot(graph));
                    graphable::create_edge(graph, x.handle(), exit.handle(), "");
                    x
                } else {
                    *exit
                };
                for _ in 0..number_of_children {
                    child = StochasticProcessTree::node_to_dot(
                        self,
                        graph,
                        child,
                        &child_entry,
                        &child_exit,
                    );
                }
                child
            }
            TreeNode::Operator(TreeOperator::Sequence, number_of_children) => {
                let intermediate_nodes = (0..(number_of_children - 1))
                    .map(|_| Gateway::Xor(graphable::create_dot(graph)))
                    .collect::<Vec<_>>();

                let mut child = node + 1;
                for i in 0..number_of_children {
                    let child_entry = if i == 0 {
                        entry
                    } else {
                        &intermediate_nodes[i - 1]
                    };
                    let child_exit = if i == number_of_children - 1 {
                        exit
                    } else {
                        &intermediate_nodes[i]
                    };

                    child = StochasticProcessTree::node_to_dot(
                        self,
                        graph,
                        child,
                        child_entry,
                        child_exit,
                    );
                }
                child
            }
            TreeNode::Operator(TreeOperator::Concurrent, number_of_children) => {
                let split = Gateway::And(graphable::create_gateway(graph, "+"));
                graphable::create_edge(graph, entry.handle(), split.handle(), "");
                let join = Gateway::And(graphable::create_gateway(graph, "+"));
                graphable::create_edge(graph, join.handle(), exit.handle(), "");

                let mut child = node + 1;
                for _ in 0..number_of_children {
                    child = StochasticProcessTree::node_to_dot(self, graph, child, &split, &join);
                }
                child
            }
            TreeNode::Operator(TreeOperator::Or, number_of_children) => {
                let split = Gateway::Or(graphable::create_gateway(graph, "o"));
                graphable::create_edge(graph, entry.handle(), split.handle(), "");
                let join = Gateway::Or(graphable::create_gateway(graph, "o"));
                graphable::create_edge(graph, join.handle(), exit.handle(), "");

                let mut child = node + 1;
                for _ in 0..number_of_children {
                    child = StochasticProcessTree::node_to_dot(self, graph, child, &split, &join);
                }
                child
            }
            TreeNode::Operator(TreeOperator::Interleaved, number_of_children) => {
                let split = Gateway::Int(graphable::create_gateway(graph, "↔"));
                graphable::create_edge(graph, entry.handle(), split.handle(), "");
                let join = Gateway::Int(graphable::create_gateway(graph, "↔"));
                graphable::create_edge(graph, join.handle(), exit.handle(), "");

                let mut child = node + 1;
                for _ in 0..number_of_children {
                    child = StochasticProcessTree::node_to_dot(self, graph, child, &split, &join);
                }
                child
            }
            TreeNode::Operator(TreeOperator::Loop, number_of_children) => {
                let split = Gateway::Xor(graphable::create_dot(graph));
                graphable::create_edge(graph, entry.handle(), split.handle(), "");
                let join = Gateway::Xor(graphable::create_dot(graph));
                graphable::create_edge(graph, join.handle(), exit.handle(), "");

                let mut child = node + 1;

                child = StochasticProcessTree::node_to_dot(self, graph, child, &split, &join);

                if number_of_children == 1 {
                    graphable::create_edge(graph, join.handle(), split.handle(), "");
                } else {
                    for _ in 1..number_of_children {
                        child =
                            StochasticProcessTree::node_to_dot(self, graph, child, &join, &split);
                    }
                }
                child
            }
        }
    }

    fn validate_internal(&self) -> Result<()> {
        //validate the stochastic parts
        if self.termination_weight.is_not_positive() {
            return Err(anyhow!("Termination weight must be positive."));
        }

        //validate that there are weights for every transition
        if self.transition_2_weight.len() != self.number_of_leaves() {
            return Err(anyhow!(
                "The number of weights does not match the number of leaves."
            ));
        }

        //validate that all transition weights are positive
        if let Some(index) = self
            .transition_2_weight
            .iter()
            .position(|weight| weight.is_not_positive())
        {
            return Err(anyhow!("Node {index} must have positive weight."));
        }

        Ok(())
    }
}

tree_edit!(StochasticProcessTree, (Vec<TreeNode>, Vec<Fraction>));
tree!(
    StochasticProcessTree,
    StochasticChildrenIterator,
    StochasticParentsIterator
);

impl Display for StochasticProcessTree {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        writeln!(f, "{}", HEADER)?;
        if !self.tree.is_empty() {
            let _ = self.node_to_string(0, 0, f);
        };
        writeln!(f, "# termination weight\n{}", self.termination_weight)
    }
}

impl Importable for StochasticProcessTree {
    const FILE_FORMAT_SPECIFICATION_LATEX: &str = "A stochastic process tree is a line-based structure. Lines starting with a \\# are ignored.
    This first line is exactly `stochastic process tree'.
    The subsequent lines contain the nodes:
    Each node is either:
    \\begin{itemize}
        \\item A line with the word `activity' followed on the same line by a space and the label of the activity leaf. The next line contains the weight of the activity;
        \\item The word `tau', followed on the next line by the weight of the leaf;
        \\item The name of an operator (`sequence', `xor', `concurrent', `loop', `interleaved', or `or') on its own line.
        The line thereafter contains the number of children of the node, after which the nodes are given.
        An operator node must have at least one child.
    \\end{itemize}
    Indentation of nodes is allowed, but not mandatory.\\
    The last line of the file contains the weight of termination.
    
    For instance:
    \\lstinputlisting[language=ebilines, style=boxed]{../testfiles/all_operators.sptree}";

    const IMPORTER_PARAMETERS: &[ImporterParameter] = &[];

    fn import_as_object(
        reader: &mut dyn std::io::BufRead,
        parameter_values: &ImporterParameterValues,
    ) -> Result<EbiObject> {
        Ok(EbiObject::StochasticProcessTree(Self::import(
            reader,
            parameter_values,
        )?))
    }

    fn import(reader: &mut dyn std::io::BufRead, _: &ImporterParameterValues) -> Result<Self>
    where
        Self: Sized,
    {
        let mut lreader = LineReader::new(reader);

        let head = lreader
            .next_line_string()
            .with_context(|| format!("failed to read header, which should be {}", HEADER))?;
        if head != HEADER {
            return Err(anyhow!(
                "first line should be exactly `{}`, but found `{}` on line `{}`",
                HEADER,
                lreader.get_last_line(),
                lreader.get_last_line_number()
            ));
        }

        let mut activity_key = ActivityKey::default();
        let mut tree = vec![];
        let mut weights = vec![];
        Self::string_to_tree(
            &mut lreader,
            &mut tree,
            &mut weights,
            &mut activity_key,
            true,
        )?;

        let termination_weight = lreader
            .next_line_weight()
            .with_context(|| "could not read termination weight at end of file".to_string())?;
        if !termination_weight.is_positive() {
            return Err(anyhow!(
                "termination weight ({}) is not positive",
                termination_weight
            ));
        }

        Ok(StochasticProcessTree::from((
            activity_key,
            tree,
            weights,
            termination_weight,
        )))
    }
}
from_string!(StochasticProcessTree);

impl Exportable for StochasticProcessTree {
    fn export_from_object(object: EbiObject, f: &mut dyn std::io::Write) -> Result<()> {
        match object {
            EbiObject::StochasticProcessTree(lpn) => lpn.export(f),
            _ => Err(anyhow!(
                "cannot export {} {} as a stochastic process tree",
                object.get_type().get_article(),
                object.get_type()
            )),
        }
    }

    fn export(&self, f: &mut dyn std::io::Write) -> Result<()> {
        Ok(write!(f, "{}", self)?)
    }
}

pub mod semantics {
    use crate::{
        Activity, NodeState, StochasticProcessTree, TransitionIndex, TreeMarking, TreeNode,
        TreeOperator,
        anyhow::{Result, anyhow},
        ebi_objects::process_tree::semantics::tree_semantics,
    };
    use ebi_bpmn::ebi_arithmetic::{Fraction, Zero};

    tree_semantics!(StochasticProcessTree);

    pub fn get_transition_weight<'a>(
        tree: &'a StochasticProcessTree,
        _state: &TreeMarking,
        transition: TransitionIndex,
    ) -> Option<&'a Fraction> {
        if transition < tree.number_of_leaves() {
            tree.transition_2_weight.get(transition)
        } else {
            Some(&tree.termination_weight)
        }
    }

    pub fn get_total_weight_of_enabled_transitions(
        tree: &StochasticProcessTree,
        state: &TreeMarking,
    ) -> Fraction {
        let mut sum = if !state.terminated && can_terminate(tree, state, tree.root()) {
            tree.termination_weight.clone()
        } else {
            Fraction::zero()
        };

        for (transition, node) in tree.leaves().iter().enumerate() {
            if can_execute(tree, state, *node) {
                sum += &tree.transition_2_weight[transition];
            }
        }

        sum
    }
}

tree_graphable!(StochasticProcessTree);

mod edit {
    use crate::{StochasticProcessTree, TreeNode};
    use ebi_bpmn::ebi_arithmetic::Fraction;
    use itertools::Itertools;

    impl StochasticProcessTree {
        /// Remove a node recursively from the tree.
        ///
        /// It is the responsibility of the caller to ensure the tree remains valid and to clear caches.
        pub(crate) fn remove_recursive_internal_do(
            &mut self,
            node: usize,
        ) -> (Vec<TreeNode>, Vec<Fraction>) {
            let next = self.traverse(node);
            let nodes = self.tree.drain(node..next).collect_vec();

            let mut weights = vec![];
            for n in node..next {
                if let Some(transition) = self.node_to_transition(n) {
                    weights.push(self.transition_2_weight.remove(transition));
                }
            }
            (nodes, weights)
        }
    }
}

#[cfg(any(test, doctest, feature = "testactivities"))]
impl TestActivityKey for StochasticProcessTree {
    fn test_activity_key(&self) {
        self.tree.iter().for_each(|node| {
            if let TreeNode::Activity(a) = node {
                use crate::HasActivityKey;

                self.activity_key().assert_activity_is_of_key(a);
            }
        });
    }
}

#[cfg(test)]
pub mod tests {
    use crate::{
        HasActivityKey, ProcessTreeMarkupLanguage, StochasticProcessTree,
        ebi_objects::stochastic_process_tree::semantics::{
            can_execute, can_terminate, execute_transition, get_enabled_transitions,
            get_initial_state, get_total_weight_of_enabled_transitions, get_transition_activity,
            is_final_state,
        },
    };
    use ebi_activity_key::{TestActivityKey, TranslateActivityKey};
    use ebi_bpmn::ebi_arithmetic::Fraction;
    use std::fs;

    #[test]
    fn sptree_semantics_loop() {
        let fin1 =
            fs::read_to_string("testfiles/seq(a,xor(seq(f,and(c,b)),seq(f,loop(d,e))).sptree")
                .unwrap();
        let tree = fin1.parse::<StochasticProcessTree>().unwrap();

        let ta = 0;
        let tf1 = 1;
        let tf2 = 4;
        let td = 5;
        let te = 6;
        let ttau = 7;
        let tfin = 8;

        assert_eq!(
            tree.activity_key()
                .activity_to_label(&get_transition_activity(&tree, td).unwrap()),
            "d"
        );
        assert_eq!(
            tree.activity_key()
                .activity_to_label(&get_transition_activity(&tree, te).unwrap()),
            "e"
        );
        assert!(get_transition_activity(&tree, ttau).is_none());

        let mut state = get_initial_state(&tree).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state), [ta]);
        assert_eq!(
            get_total_weight_of_enabled_transitions(&tree, &state),
            Fraction::from(1)
        );

        println!("execute a {}", ta);
        execute_transition(&tree, &mut state, ta).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state), [tf1, tf2]);
        assert_eq!(
            get_total_weight_of_enabled_transitions(&tree, &state),
            Fraction::from(4)
        );

        println!("execute f2 {}", tf2);
        execute_transition(&tree, &mut state, tf2).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state), [td]);

        println!("execute d {}", td);
        execute_transition(&tree, &mut state, td).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state), [te, ttau]);
        assert_eq!(
            get_total_weight_of_enabled_transitions(&tree, &state),
            Fraction::from(2)
        );

        println!("execute e {}", te);
        execute_transition(&tree, &mut state, te).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state), [td]);

        println!("execute d {}", td);
        execute_transition(&tree, &mut state, td).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state), [te, ttau]);
        assert_eq!(
            get_total_weight_of_enabled_transitions(&tree, &state),
            Fraction::from(2)
        );

        println!("execute tau {}", ttau);
        execute_transition(&tree, &mut state, ttau).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state), [tfin]);
        assert_eq!(
            get_total_weight_of_enabled_transitions(&tree, &state),
            Fraction::from(1)
        );

        println!("terminate {}", tfin);
        execute_transition(&tree, &mut state, tfin).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state).len(), 0);
        assert_eq!(
            get_total_weight_of_enabled_transitions(&tree, &state),
            Fraction::from(0)
        );
    }

    #[test]
    fn sptree_semantics_concurrent_loop_termination() {
        let fin1 = fs::read_to_string("testfiles/seq(a,and(b,loop(c,d))).sptree").unwrap();
        let tree = fin1.parse::<StochasticProcessTree>().unwrap();

        let ta = 0;
        let tb = 1;
        let tc = 2;
        let td = 3;
        let tfin = 4;

        assert_eq!(
            tree.activity_key()
                .activity_to_label(&get_transition_activity(&tree, ta).unwrap()),
            "a"
        );
        assert_eq!(
            tree.activity_key()
                .activity_to_label(&get_transition_activity(&tree, tb).unwrap()),
            "b"
        );
        assert_eq!(
            tree.activity_key()
                .activity_to_label(&get_transition_activity(&tree, tc).unwrap()),
            "c"
        );
        assert_eq!(
            tree.activity_key()
                .activity_to_label(&get_transition_activity(&tree, td).unwrap()),
            "d"
        );
        assert!(get_transition_activity(&tree, tfin).is_none());

        let mut state = get_initial_state(&tree).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state), [ta]);
        assert_eq!(
            get_total_weight_of_enabled_transitions(&tree, &state),
            Fraction::from(1)
        );

        println!("execute a {}", ta);
        execute_transition(&tree, &mut state, ta).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state), [tb, tc]);
        assert_eq!(
            get_total_weight_of_enabled_transitions(&tree, &state),
            Fraction::from(5)
        );

        println!("execute c {}", tc);
        execute_transition(&tree, &mut state, tc).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state), [tb, td]);
        assert_eq!(
            get_total_weight_of_enabled_transitions(&tree, &state),
            Fraction::from(6)
        );

        println!("execute b {}", tb);
        execute_transition(&tree, &mut state, tb).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state), [td, tfin]);
        assert_eq!(
            get_total_weight_of_enabled_transitions(&tree, &state),
            Fraction::from(9)
        );

        println!("execute d {}", td);
        execute_transition(&tree, &mut state, td).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state), [tc]);
        assert_eq!(
            get_total_weight_of_enabled_transitions(&tree, &state),
            Fraction::from(3)
        );

        println!("execute c {}", tc);
        execute_transition(&tree, &mut state, tc).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state), [td, tfin]);
        assert_eq!(
            get_total_weight_of_enabled_transitions(&tree, &state),
            Fraction::from(9)
        );

        println!("terminate {}", tfin);
        execute_transition(&tree, &mut state, tfin).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state).len(), 0);
        assert_eq!(
            get_total_weight_of_enabled_transitions(&tree, &state),
            Fraction::from(0)
        );
    }

    #[test]
    fn sptree_semantics_loop_loop_termination() {
        let fin1 = fs::read_to_string("testfiles/loop(a,loop(b,c)).sptree").unwrap();
        let tree = fin1.parse::<StochasticProcessTree>().unwrap();

        let ta = 0;
        let tb = 1;
        let tc = 2;
        let tfin = 3;

        assert_eq!(
            tree.activity_key()
                .activity_to_label(&get_transition_activity(&tree, ta).unwrap()),
            "a"
        );
        assert_eq!(
            tree.activity_key()
                .activity_to_label(&get_transition_activity(&tree, tb).unwrap()),
            "b"
        );
        assert_eq!(
            tree.activity_key()
                .activity_to_label(&get_transition_activity(&tree, tc).unwrap()),
            "c"
        );
        assert!(get_transition_activity(&tree, tfin).is_none());

        let mut state = get_initial_state(&tree).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state), [ta]);
        assert_eq!(
            get_total_weight_of_enabled_transitions(&tree, &state),
            Fraction::from(1)
        );

        println!("execute a {}", ta);
        execute_transition(&tree, &mut state, ta).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state), [tb, tfin]);
        assert_eq!(
            get_total_weight_of_enabled_transitions(&tree, &state),
            Fraction::from(6)
        );

        println!("execute b {}", tb);
        execute_transition(&tree, &mut state, tb).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state), [ta, tc]);
        assert_eq!(
            get_total_weight_of_enabled_transitions(&tree, &state),
            Fraction::from(4)
        );

        println!("execute a {}", ta);
        execute_transition(&tree, &mut state, ta).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state), [tb, tfin]);
        assert_eq!(
            get_total_weight_of_enabled_transitions(&tree, &state),
            Fraction::from(6)
        );

        println!("execute b {}", tb);
        execute_transition(&tree, &mut state, tb).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state), [ta, tc]);
        assert_eq!(
            get_total_weight_of_enabled_transitions(&tree, &state),
            Fraction::from(4)
        );

        println!("execute c {}", tc);
        execute_transition(&tree, &mut state, tc).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state), [tb]);
        assert_eq!(
            get_total_weight_of_enabled_transitions(&tree, &state),
            Fraction::from(2)
        );

        println!("execute b {}", tb);
        execute_transition(&tree, &mut state, tb).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state), [ta, tc]);
        assert_eq!(
            get_total_weight_of_enabled_transitions(&tree, &state),
            Fraction::from(4)
        );

        println!("execute a {}", ta);
        execute_transition(&tree, &mut state, ta).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state), [tb, tfin]);
        assert_eq!(
            get_total_weight_of_enabled_transitions(&tree, &state),
            Fraction::from(6)
        );

        println!("terminate {}", tfin);
        execute_transition(&tree, &mut state, tfin).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state).len(), 0);
        assert_eq!(
            get_total_weight_of_enabled_transitions(&tree, &state),
            Fraction::from(0)
        );
    }

    #[test]
    fn sptree_semantics_loop_right_loop_termination() {
        let fin1 = fs::read_to_string("testfiles/loop(loop(a,b),c).sptree").unwrap();
        let tree = fin1.parse::<StochasticProcessTree>().unwrap();

        let ta = 0;
        let tb = 1;
        let tc = 2;
        let tfin = 3;

        assert_eq!(
            tree.activity_key()
                .activity_to_label(&get_transition_activity(&tree, ta).unwrap()),
            "a"
        );
        assert_eq!(
            tree.activity_key()
                .activity_to_label(&get_transition_activity(&tree, tb).unwrap()),
            "b"
        );
        assert_eq!(
            tree.activity_key()
                .activity_to_label(&get_transition_activity(&tree, tc).unwrap()),
            "c"
        );
        assert!(get_transition_activity(&tree, tfin).is_none());

        let mut state = get_initial_state(&tree).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state), [ta]);
        assert_eq!(
            get_total_weight_of_enabled_transitions(&tree, &state),
            Fraction::from(1)
        );

        println!("execute a {}", ta);
        execute_transition(&tree, &mut state, ta).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state), [tb, tc, tfin]);
        assert_eq!(
            get_total_weight_of_enabled_transitions(&tree, &state),
            Fraction::from(9)
        );

        println!("execute c {}", tc);
        execute_transition(&tree, &mut state, tc).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state), [ta]);
        assert_eq!(
            get_total_weight_of_enabled_transitions(&tree, &state),
            Fraction::from(1)
        );

        println!("execute a {}", ta);
        execute_transition(&tree, &mut state, ta).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state), [tb, tc, tfin]);
        assert_eq!(
            get_total_weight_of_enabled_transitions(&tree, &state),
            Fraction::from(9)
        );

        println!("execute b {}", tb);
        execute_transition(&tree, &mut state, tb).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state), [ta]);
        assert_eq!(
            get_total_weight_of_enabled_transitions(&tree, &state),
            Fraction::from(1)
        );

        println!("execute a {}", ta);
        execute_transition(&tree, &mut state, ta).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state), [tb, tc, tfin]);
        assert_eq!(
            get_total_weight_of_enabled_transitions(&tree, &state),
            Fraction::from(9)
        );

        println!("terminate {}", tfin);
        execute_transition(&tree, &mut state, tfin).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state).len(), 0);
        assert_eq!(
            get_total_weight_of_enabled_transitions(&tree, &state),
            Fraction::from(0)
        );
    }

    macro_rules! assert_execute_expect {
        ($tree:ident, $state:ident, $t:expr, $e:expr) => {
            println!("execute {} {}", ::std::stringify!($t), $t);
            assert!(can_execute(
                &$tree,
                &$state,
                $tree.transition_to_node($t).unwrap()
            ));
            execute_transition(&$tree, &mut $state, $t).unwrap();
            println!("{}\n", $state);
            assert_eq!(get_enabled_transitions(&$tree, &$state), $e);
        };
    }

    macro_rules! assert_terminate {
        ($tree:ident, $state:ident, $tfin:expr) => {
            println!("terminate {}", $tfin);
            assert!(can_terminate(&$tree, &$state, $tree.root()));
            execute_transition(&$tree, &mut $state, $tfin).unwrap();
            println!("{}\n", $state);
            assert_eq!(get_enabled_transitions(&$tree, &$state).len(), 0);
            assert_eq!(
                get_total_weight_of_enabled_transitions(&$tree, &$state),
                Fraction::from(0)
            );
        };
    }

    #[test]
    fn sptree_semantics_xor_loop_termination() {
        let fin1 = fs::read_to_string("testfiles/loop(xor(a,loop(b,c),d).sptree").unwrap();
        let tree = fin1.parse::<StochasticProcessTree>().unwrap();

        let ta = 0;
        let tb = 1;
        let tc = 2;
        let td = 3;
        let tfin = 4;

        assert_eq!(
            tree.activity_key()
                .activity_to_label(&get_transition_activity(&tree, ta).unwrap()),
            "a"
        );
        assert_eq!(
            tree.activity_key()
                .activity_to_label(&get_transition_activity(&tree, tb).unwrap()),
            "b"
        );
        assert_eq!(
            tree.activity_key()
                .activity_to_label(&get_transition_activity(&tree, tc).unwrap()),
            "c"
        );
        assert_eq!(
            tree.activity_key()
                .activity_to_label(&get_transition_activity(&tree, td).unwrap()),
            "d"
        );
        assert!(get_transition_activity(&tree, tfin).is_none());

        let mut state = get_initial_state(&tree).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state), [ta, tb]);

        assert_execute_expect!(tree, state, ta, [td, tfin]);

        assert_execute_expect!(tree, state, td, [ta, tb]);

        assert_execute_expect!(tree, state, tb, [tc, td, tfin]);

        assert_execute_expect!(tree, state, td, [ta, tb]);

        assert_execute_expect!(tree, state, ta, [td, tfin]);

        assert_execute_expect!(tree, state, td, [ta, tb]); //reset

        assert_execute_expect!(tree, state, tb, [tc, td, tfin]);

        assert_execute_expect!(tree, state, tc, [tb]);

        assert_execute_expect!(tree, state, tb, [tc, td, tfin]);

        assert_terminate!(tree, state, tfin);
    }

    #[test]
    fn sptree_semantics_or_loop_termination() {
        let fin1 = fs::read_to_string("testfiles/loop(or(a,loop(b,c),d).sptree").unwrap();
        let tree = fin1.parse::<StochasticProcessTree>().unwrap();

        let ta = 0;
        let tb = 1;
        let tc = 2;
        let td = 3;
        let tfin = 4;

        assert_eq!(
            tree.activity_key()
                .activity_to_label(&get_transition_activity(&tree, ta).unwrap()),
            "a"
        );
        assert_eq!(
            tree.activity_key()
                .activity_to_label(&get_transition_activity(&tree, tb).unwrap()),
            "b"
        );
        assert_eq!(
            tree.activity_key()
                .activity_to_label(&get_transition_activity(&tree, tc).unwrap()),
            "c"
        );
        assert_eq!(
            tree.activity_key()
                .activity_to_label(&get_transition_activity(&tree, td).unwrap()),
            "d"
        );
        assert!(get_transition_activity(&tree, tfin).is_none());

        let mut state = get_initial_state(&tree).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state), [ta, tb]);

        assert_execute_expect!(tree, state, ta, [tb, td, tfin]);

        assert_execute_expect!(tree, state, td, [ta, tb]);

        assert_execute_expect!(tree, state, ta, [tb, td, tfin]);

        assert_execute_expect!(tree, state, tb, [tc, td, tfin]);

        assert_execute_expect!(tree, state, tc, [tb]);

        assert_execute_expect!(tree, state, tb, [tc, td, tfin]);

        assert_execute_expect!(tree, state, td, [ta, tb]);

        assert_execute_expect!(tree, state, tb, [ta, tc, td, tfin]);

        assert_execute_expect!(tree, state, tc, [ta, tb]);

        assert_execute_expect!(tree, state, tb, [ta, tc, td, tfin]);

        assert_execute_expect!(tree, state, ta, [tc, td, tfin]);

        assert_terminate!(tree, state, tfin);
    }

    #[test]
    fn sptree_semantics_interleaved_loop_termination() {
        let fin1 =
            fs::read_to_string("testfiles/loop(interleaved(seq(a,b),loop(c,d),e).sptree").unwrap();
        let tree = fin1.parse::<StochasticProcessTree>().unwrap();

        let ta = 0;
        let tb = 1;
        let tc = 2;
        let td = 3;
        let te = 4;
        let tfin = 5;

        assert_eq!(
            tree.activity_key()
                .activity_to_label(&get_transition_activity(&tree, ta).unwrap()),
            "a"
        );
        assert_eq!(
            tree.activity_key()
                .activity_to_label(&get_transition_activity(&tree, tb).unwrap()),
            "b"
        );
        assert_eq!(
            tree.activity_key()
                .activity_to_label(&get_transition_activity(&tree, tc).unwrap()),
            "c"
        );
        assert_eq!(
            tree.activity_key()
                .activity_to_label(&get_transition_activity(&tree, td).unwrap()),
            "d"
        );
        assert_eq!(
            tree.activity_key()
                .activity_to_label(&get_transition_activity(&tree, te).unwrap()),
            "e"
        );
        assert!(get_transition_activity(&tree, tfin).is_none());

        let mut state = get_initial_state(&tree).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state), [ta, tc]);

        assert_execute_expect!(tree, state, ta, [tb]);

        assert_execute_expect!(tree, state, tb, [tc]);

        assert_execute_expect!(tree, state, tc, [td, te, tfin]);

        assert_execute_expect!(tree, state, td, [tc]);

        assert_execute_expect!(tree, state, tc, [td, te, tfin]);

        assert_execute_expect!(tree, state, te, [ta, tc]); //reset

        assert_execute_expect!(tree, state, tc, [ta, td]);

        assert_execute_expect!(tree, state, td, [tc]);

        assert_execute_expect!(tree, state, tc, [ta, td]);

        assert_execute_expect!(tree, state, td, [tc]);

        assert_execute_expect!(tree, state, tc, [ta, td]);

        assert_execute_expect!(tree, state, ta, [tb]);

        assert_execute_expect!(tree, state, tb, [te, tfin]);

        assert_terminate!(tree, state, tfin);
    }

    #[test]
    fn loop_termination() {
        let fin = fs::read_to_string("testfiles/loop_issue.sptree").unwrap();
        let tree = fin.parse::<StochasticProcessTree>().unwrap();

        // let wrong_trace = vec![p, a, c, b, a, c, q, b, a, c, q, b, a, c, r];
        // let partial_trace = vec![p, a, c, b, a, c, q];

        let mut state = get_initial_state(&tree).unwrap();

        assert_eq!(get_enabled_transitions(&tree, &state), vec![0]);
        assert!(execute_transition(&tree, &mut state, 0).is_ok());

        assert_eq!(get_enabled_transitions(&tree, &state), vec![1]);
        assert!(execute_transition(&tree, &mut state, 1).is_ok());

        assert_eq!(get_enabled_transitions(&tree, &state), vec![2]);
        assert!(execute_transition(&tree, &mut state, 2).is_ok());

        assert_eq!(get_enabled_transitions(&tree, &state), vec![3, 4]);
        assert!(execute_transition(&tree, &mut state, 3).is_ok());

        assert_eq!(get_enabled_transitions(&tree, &state), vec![1]);
        assert!(execute_transition(&tree, &mut state, 1).is_ok());

        assert_eq!(get_enabled_transitions(&tree, &state), vec![2]);
        assert!(execute_transition(&tree, &mut state, 2).is_ok());

        assert_eq!(get_enabled_transitions(&tree, &state), vec![3, 4]);
        assert!(execute_transition(&tree, &mut state, 4).is_ok());

        //after q/4, only r/5 should be enabled

        assert_eq!(get_enabled_transitions(&tree, &state), vec![5]);
        assert!(execute_transition(&tree, &mut state, 5).is_ok());

        assert_eq!(get_enabled_transitions(&tree, &state), vec![6]);
        assert!(execute_transition(&tree, &mut state, 6).is_ok());

        assert!(is_final_state(&tree, &state));
    }

    #[test]
    fn loop_multiple_redos() {
        let fin = fs::read_to_string("testfiles/loop(a,b,c).sptree").unwrap();
        let tree = fin.parse::<StochasticProcessTree>().unwrap();

        let mut state = get_initial_state(&tree).unwrap();
        println!("{}\n", state);
        assert_eq!(get_enabled_transitions(&tree, &state), [0]);

        assert_execute_expect!(tree, state, 0, [1, 2, 3]);

        assert_execute_expect!(tree, state, 1, [0]);

        assert_execute_expect!(tree, state, 0, [1, 2, 3]);

        assert_execute_expect!(tree, state, 2, [0]);

        assert_execute_expect!(tree, state, 0, [1, 2, 3]);

        assert_terminate!(tree, state, 3);
    }

    #[test]
    fn translate() {
        let fin = fs::read_to_string("testfiles/loop(a,b,c).sptree").unwrap();
        let mut model1 = fin.parse::<StochasticProcessTree>().unwrap();

        let fin2 = fs::read_to_string("testfiles/aa-ab-ba.ptml").unwrap();
        let mut model2 = fin2.parse::<ProcessTreeMarkupLanguage>().unwrap();

        model1.translate_using_activity_key(model2.activity_key_mut());

        model2.test_activity_key();
        model1.test_activity_key();
    }
}
