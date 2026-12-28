use crate::{
    Activity, ActivityKey, ActivityKeyTranslator, AutomatonSemantics, AutomatonState,
    AutomatonStateIterator, Graphable, HasActivityKey, Infoable, StochasticAutomatonSemantics,
    TranslateActivityKey,
    constants::ebi_object::EbiObject,
    ebi_objects::{
        directly_follows_model::dfg_format_comparison, labelled_petri_net::TransitionIndex,
    },
    json,
    traits::{
        exportable::Exportable,
        graphable,
        importable::{Importable, ImporterParameter, ImporterParameterValues, from_string},
    },
};
#[cfg(any(test, doctest, feature = "testactivities"))]
use ebi_activity_key::TestActivityKey;
use ebi_bpmn::ebi_arithmetic::{
    Fraction, Signed, Zero,
    anyhow::{Context, Result, anyhow},
};
use ebi_derive::ActivityKey;
use intmap::IntMap;
use layout::topo::layout::VisualGraph;
use serde_json::Value;
use std::{
    cmp::Ordering,
    collections::{BTreeMap, HashMap, hash_map},
    fmt::Display,
};

/// A directly follows graph: a graph of weighted transitions between [Activity]s, which supports empty traces, and explicit start and end activities.
///
/// The behaviour is best accessed through the traits [AutomatonSemantics] and [StochasticAutomatonSemantics].
///
/// There are strict requirements for a DFG to be valid; see [Self::validate()].
/// In particular, the sum of incoming edge frequencies must match the sum of outgoing frequencies for each [Activity].
/// As this is impossible to retain with basic edit operations, most edit operations are `_unchecked` and may leave the DFG in an invalid state.
#[derive(ActivityKey, Clone, Debug)]
pub struct DirectlyFollowsGraph {
    activity_key: ActivityKey,

    /// Invariant: each activity appears only once.
    state_2_activity: Vec<Activity>,

    /// Invariant: each activity appears only once
    activity_2_state: BTreeMap<Activity, AutomatonState>,

    empty_traces_weight: Fraction,

    /// edge -> source of edge. Edges are sorted by and unique for (source, target).
    sources: Vec<AutomatonState>,

    /// edge -> target of edge. Edges are sorted by and unique for (source, target).
    targets: Vec<AutomatonState>,

    /// edge -> how often observed. Edges are sorted by and unique for (source, target).
    weights: Vec<Fraction>,

    /// state -> how often observed as a start state
    start_states: IntMap<AutomatonState, Fraction>,

    /// state -> how often observed as an end state
    end_states: IntMap<AutomatonState, Fraction>,
}

impl DirectlyFollowsGraph {
    /// Create a new DFG with the given fields.
    ///
    /// Returns an error when the tree is not [valid](Self::validate()).
    ///
    /// See also: [Self::new_unchecked()].
    pub fn new(
        activity_key: ActivityKey,
        state_2_activity: Vec<Activity>,
        activity_2_state: BTreeMap<Activity, AutomatonState>,
        empty_traces_weight: Fraction,
        sources: Vec<AutomatonState>,
        targets: Vec<AutomatonState>,
        weights: Vec<Fraction>,
        start_states: IntMap<AutomatonState, Fraction>,
        end_states: IntMap<AutomatonState, Fraction>,
    ) -> Result<Self> {
        let result = Self::new_unchecked(
            activity_key,
            state_2_activity,
            activity_2_state,
            empty_traces_weight,
            sources,
            targets,
            weights,
            start_states,
            end_states,
        );
        result.validate()?;
        Ok(result)
    }

    /// It is the responsibility of the caller to ensure the tree is [valid](Self::validate()).
    ///
    /// See also: [DirectlyFollowsGraph::new_unchecked()].
    pub fn new_unchecked(
        activity_key: ActivityKey,
        state_2_activity: Vec<Activity>,
        activity_2_state: BTreeMap<Activity, AutomatonState>,
        empty_traces_weight: Fraction,
        sources: Vec<AutomatonState>,
        targets: Vec<AutomatonState>,
        weights: Vec<Fraction>,
        start_states: IntMap<AutomatonState, Fraction>,
        end_states: IntMap<AutomatonState, Fraction>,
    ) -> Self {
        Self {
            activity_key,
            state_2_activity,
            activity_2_state,
            empty_traces_weight,
            sources,
            targets,
            weights,
            start_states,
            end_states,
        }
    }

    pub fn new_with_activity_key(activity_key: ActivityKey) -> Self {
        Self {
            empty_traces_weight: Fraction::zero(),
            activity_key,
            state_2_activity: vec![],
            activity_2_state: BTreeMap::new(),
            sources: vec![],
            targets: vec![],
            weights: vec![],
            start_states: IntMap::new(),
            end_states: IntMap::new(),
        }
    }

    /// Returns whether the DFG is valid:
    /// - Every activity must have its start weight plus incoming weights equal its end weight plus outgoing weights;
    /// - Every weight must be non-negative.
    pub fn validate(&self) -> Result<()> {
        // check for duplicates

        // check inflow and outflow
        let mut inflow = vec![Fraction::zero(); self.state_2_activity.len()];
        let mut outflow = inflow.clone();

        for (state, weight) in self.start_states.iter() {
            if weight.is_negative() {
                return Err(anyhow!(
                    "Start activity `{}` has a negative weight.",
                    self.activity_key()
                        .activity_to_label(&self.state_2_activity[state])
                ));
            }
            inflow[state.0] += weight;
        }
        for (state, weight) in self.end_states.iter() {
            if weight.is_negative() {
                return Err(anyhow!(
                    "End activity `{}` has a negative weight.",
                    self.activity_key()
                        .activity_to_label(&self.state_2_activity[state])
                ));
            }
            outflow[state.0] += weight;
        }
        for ((source, target), weight) in self.sources.iter().zip(&self.targets).zip(&self.weights)
        {
            if weight.is_negative() {
                return Err(anyhow!(
                    "Edge from activity `{}` to activity `{}` has a negative weight.",
                    self.activity_key()
                        .activity_to_label(&self.state_2_activity[source]),
                    self.activity_key()
                        .activity_to_label(&self.state_2_activity[target])
                ));
            }
            outflow[source.0] += weight;
            inflow[target.0] += weight;
        }

        if let Some(diff) = inflow.iter().zip(outflow.iter()).position(|(x, y)| x != y) {
            return Err(anyhow!(
                "Activity `{}` is unbalanced: it has incoming frequency of {} and a outgoing frequency of {}.",
                self.activity_key()
                    .activity_to_label(&self.state_2_activity[diff]),
                inflow[diff],
                outflow[diff]
            ));
        }

        if self.empty_traces_weight.is_negative() {
            return Err(anyhow!("The weight of empty traces is negative."));
        }

        Ok(())
    }

    /// Deconstruct the DFG by taking its internal components.
    pub(crate) fn take(
        self,
    ) -> (
        ActivityKey,
        Vec<Activity>,
        BTreeMap<Activity, AutomatonState>,
        Fraction,
        Vec<AutomatonState>,
        Vec<AutomatonState>,
        Vec<Fraction>,
        IntMap<AutomatonState, Fraction>,
        IntMap<AutomatonState, Fraction>,
    ) {
        (
            self.activity_key,
            self.state_2_activity,
            self.activity_2_state,
            self.empty_traces_weight,
            self.sources,
            self.targets,
            self.weights,
            self.start_states,
            self.end_states,
        )
    }

    pub fn number_of_activities(&self) -> usize {
        self.activity_2_state.len()
    }

    pub fn number_of_edges(&self) -> usize {
        self.sources.len()
    }

    /// Returns the activities in the DFG in their natural order according to the [ActivityKey].
    pub fn activities(&self) -> impl Iterator<Item = Activity> {
        self.activity_2_state.keys().copied()
    }

    /// Returns an iterator over all normal (non-start, non-end, non-empty-trace) edges.
    ///
    /// Notice that edges may have zero probability.
    pub fn edges(&self) -> impl Iterator<Item = (Activity, Activity, &Fraction)> {
        self.sources
            .iter()
            .map(|state| self.state_2_activity[state])
            .zip(
                self.targets
                    .iter()
                    .map(|state| self.state_2_activity[state])
                    .zip(self.weights.iter()),
            )
            .map(|(a, (b, c))| (a, b, c))
    }

    /// Returns the weight of the indicated edge, or None if it does not exist.
    pub fn edge_weight(&self, source: Activity, target: Activity) -> Option<&Fraction> {
        let source_state = self.activity_2_state.get(&source)?;
        let target_state = self.activity_2_state.get(&target)?;

        let (found, from) = self.binary_search(*source_state, *target_state);
        if found {
            Some(&self.weights[from])
        } else {
            None
        }
    }

    /// Returns whether the activity is a start activity.
    ///
    /// Notice that it may still have frequency zero.
    pub fn is_start_activity(&self, activity: Activity) -> bool {
        if let Some(state) = self.activity_2_state.get(&activity) {
            self.start_states.contains_key(*state)
        } else {
            false
        }
    }

    /// Returns whether the activity is an end activity.
    ///
    /// Notice that it may still have frequency zero.
    pub fn is_end_activity(&self, activity: Activity) -> bool {
        if let Some(state) = self.activity_2_state.get(&activity) {
            self.end_states.contains_key(*state)
        } else {
            false
        }
    }

    /// Returns an iterator over the start activities.
    ///
    /// Notice that the returned activities may still have frequency zero.
    pub fn start_activities(&self) -> impl Iterator<Item = (Activity, &Fraction)> {
        self.start_states
            .iter()
            .map(|(state, weight)| (self.state_2_activity[state], weight))
    }

    /// Returns an iterator over the end activities.
    ///
    /// Notice that the returned activities may still have frequency zero.
    pub fn end_activities(&self) -> impl Iterator<Item = (Activity, &Fraction)> {
        self.end_states
            .iter()
            .map(|(state, weight)| (self.state_2_activity[state], weight))
    }

    /// Returns the weight of the start activity, or `None` if the activity is not a start activity.
    pub fn start_activity_weight(&self, activity: Activity) -> Option<&Fraction> {
        let state = self.activity_2_state.get(&activity)?;
        self.start_states.get(*state)
    }

    /// Returns the weight of the end activity, or `None` if the activity is not an end activity.
    pub fn end_activity_weight(&self, activity: Activity) -> Option<&Fraction> {
        let state = self.activity_2_state.get(&activity)?;
        self.end_states.get(*state)
    }

    /// Returns how often the [Activity] appears in the DFG.
    ///
    /// Only counts the incoming edges, which in a [valid](Self::validate()) DFG is equivalent to the outgoing edges.
    pub fn activity_cardinality(&self, activity: Activity) -> Option<Fraction> {
        let state = self.activity_2_state.get(&activity)?;

        let mut result = match self.end_states.get(*state) {
            Some(a) => a.clone(),
            None => Fraction::zero(),
        };

        let (_, mut i) = self.binary_search(*state, AutomatonState::zero());
        while i < self.sources.len() && &self.sources[i] == state {
            result += &self.weights[i];
            i += 1;
        }

        Some(result)
    }

    pub fn has_empty_traces(&self) -> bool {
        self.empty_traces_weight.is_positive()
    }

    pub fn empty_traces_weight(&self) -> &Fraction {
        &self.empty_traces_weight
    }

    pub fn contains_edge(&self, source: Activity, target: Activity) -> bool {
        if let Some(source_state) = self.activity_2_state.get(&source)
            && let Some(target_state) = self.activity_2_state.get(&target)
        {
            let (found, _) = self.binary_search(*source_state, *target_state);
            return found;
        }
        false
    }

    /// Returns the incoming edges of an activity.
    ///
    /// Expensive operation.
    pub fn incoming_edges(&self, target: Activity) -> impl Iterator<Item = (Activity, &Fraction)> {
        self.sources
            .iter()
            .zip(self.targets.iter().zip(self.weights.iter()))
            .filter_map(move |(source_state, (target_state_2, weight))| {
                if Some(&target) == self.state_2_activity.get(target_state_2.0) {
                    Some((
                        self.state_2_activity.get(source_state.0).copied().unwrap(),
                        weight,
                    ))
                } else {
                    None
                }
            })
    }

    /// Returns the outgoing edges of an activity.
    ///
    /// Cheap operation.
    pub fn outgoing_edges(&self, source: Activity) -> Vec<(Activity, &Fraction)> {
        let mut result = vec![];
        if let Some(source_state) = self.activity_2_state.get(&source) {
            //add edges
            let (_, mut i) = self.binary_search(*source_state, AutomatonState::zero());
            while i < self.sources.len() && self.sources[i] == *source_state {
                result.push((self.state_2_activity[self.targets[i]], &self.weights[i]));
                i += 1;
            }

            result
        } else {
            vec![]
        }
    }

    fn binary_search(&self, source: AutomatonState, target: AutomatonState) -> (bool, usize) {
        Self::binary_search_external(source, target, &self.sources, &self.targets)
    }

    pub(crate) fn binary_search_external(
        source: AutomatonState,
        target: AutomatonState,
        sources: &[AutomatonState],
        targets: &[AutomatonState],
    ) -> (bool, usize) {
        if sources.is_empty() {
            return (false, 0);
        }

        let mut size = sources.len();
        let mut left = 0;
        let mut right = size;
        while left < right {
            let mid = left + size / 2;

            let cmp = Self::compare(source, target, sources[mid], targets[mid]);

            left = if cmp == Ordering::Less { mid + 1 } else { left };
            right = if cmp == Ordering::Greater { mid } else { right };
            if cmp == Ordering::Equal {
                assert!(mid < sources.len());
                return (true, mid);
            }

            size = right - left;
        }

        assert!(left <= sources.len());
        (false, left)
    }

    fn compare(
        source1: AutomatonState,
        activity1: AutomatonState,
        source2: AutomatonState,
        activity2: AutomatonState,
    ) -> Ordering {
        if source1 < source2 {
            Ordering::Greater
        } else if source1 > source2 {
            Ordering::Less
        } else if activity2 > activity1 {
            Ordering::Greater
        } else if activity2 < activity1 {
            Ordering::Less
        } else {
            Ordering::Equal
        }
    }
}

impl Importable for DirectlyFollowsGraph {
    const FILE_FORMAT_SPECIFICATION_LATEX: &str = concat!(
        "A directly follows graph is a JSON structure.
    
    For instance:
    \\lstinputlisting[language=ebilines, style=boxed]{../testfiles/aa-ab-ba.dfg}",
        dfg_format_comparison!()
    );

    const IMPORTER_PARAMETERS: &[ImporterParameter] = &[];

    fn import_as_object(
        reader: &mut dyn std::io::BufRead,
        parameter_values: &ImporterParameterValues,
    ) -> Result<EbiObject> {
        Ok(EbiObject::DirectlyFollowsGraph(Self::import(
            reader,
            parameter_values,
        )?))
    }

    fn import(reader: &mut dyn std::io::BufRead, _: &ImporterParameterValues) -> Result<Self>
    where
        Self: Sized,
    {
        let json: Value = serde_json::from_reader(reader)?;

        let mut result = DirectlyFollowsGraph::new_with_activity_key(ActivityKey::default());

        let activities = json::read_field_object(&json, "activities")
            .with_context(|| "reading field `activities`".to_string())?;
        let frequencies: Result<HashMap<Activity, Fraction>> = activities
            .into_iter()
            .map(|(activity, json)| {
                let frequency = json::read_fraction(json)
                    .with_context(|| format!("Read activity frequency of {}.", activity))?;

                if frequency.is_negative() {
                    return Err(anyhow!("Activity frequency of `{}` is negative.", activity));
                }

                let activity = result.activity_key.label_to_activity(activity);
                Ok((activity, frequency))
            })
            .collect();
        let mut frequencies_in = frequencies?;
        let mut frequencies_out = frequencies_in.clone();

        let edges = json::read_field_list(&json, "directly_follows_relations")
            .with_context(|| "reading field `directly follows relations`".to_string())?;
        for (edge_i, edge) in edges.iter().enumerate() {
            let edge_list =
                json::read_list(edge).with_context(|| format!("reading edge {}", edge_i))?;
            let sourcetarget =
                json::read_list(edge_list.first().ok_or_else(|| {
                    anyhow!("could not read source and target of edge {}", edge_i)
                })?)?;

            let source_act = json::read_string(
                sourcetarget
                    .first()
                    .ok_or_else(|| anyhow!("could not read source of edge {}", edge_i))?,
            )
            .with_context(|| format!("reading source of edge {}", edge_i))?;
            let source = result.activity_key.label_to_activity(source_act);

            let target_act = json::read_string(
                sourcetarget
                    .get(1)
                    .ok_or_else(|| anyhow!("could not read target of edge {}", edge_i))?,
            )
            .with_context(|| format!("reading target of edge {}", edge_i))?;
            let target = result.activity_key.label_to_activity(target_act);

            let weight = json::read_fraction(
                edge_list
                    .get(1)
                    .ok_or_else(|| anyhow!("could not read weight of edge {}", edge_i))?,
            )
            .with_context(|| format!("Reading weight of edge {}.", edge_i))?;

            result.add_edge_unchecked(source, target, &weight);

            //keep track of how many executions are left for source
            match frequencies_out.entry(source) {
                hash_map::Entry::Occupied(mut occupied_entry) => {
                    let pre_weight = occupied_entry.get();
                    if pre_weight < &weight {
                        return Err(anyhow!(
                            "activity {} has too many outgoing edges as of edge {}",
                            source_act,
                            edge_i
                        ));
                    } else {
                        *occupied_entry.get_mut() -= &weight
                    }
                }
                hash_map::Entry::Vacant(_) => {
                    //activity not declared
                    return Err(anyhow!(
                        "Non-declared activity {} used as source of edge {}.",
                        source_act,
                        edge_i
                    ));
                }
            }

            //keep track of how many executions are left for source
            match frequencies_in.entry(target) {
                hash_map::Entry::Occupied(mut occupied_entry) => {
                    let pre_weight = occupied_entry.get();
                    if pre_weight < &weight {
                        return Err(anyhow!(
                            "Activity {} has too many incoming edges as of edge {}.",
                            target_act,
                            edge_i
                        ));
                    } else {
                        *occupied_entry.get_mut() -= &weight
                    }
                }
                hash_map::Entry::Vacant(_) => {
                    //activity not declared
                    return Err(anyhow!(
                        "Non-declared activity {} used as target of edge {}.",
                        target_act,
                        edge_i
                    ));
                }
            }
        }

        let start_activities = json::read_field_list(&json, "start_activities")
            .with_context(|| "Reading field `start activities`.".to_string())?;
        start_activities.iter().try_for_each(|json| {
            let act = json::read_string(json)?;
            let activity = result.activity_key.label_to_activity(act);

            match frequencies_in.entry(activity) {
                hash_map::Entry::Occupied(occupied_entry) => {
                    let weight = occupied_entry.remove();
                    result.add_start_activity_unchecked(activity, &weight);
                }
                hash_map::Entry::Vacant(_) => {
                    //activity not declared
                    return Err(anyhow!(format!(
                        "Non-declared activity {} used as start activity.",
                        act
                    )));
                }
            }
            Ok(())
        })?;

        let end_activities = json::read_field_list(&json, "end_activities")
            .with_context(|| "reading field `end activities`".to_string())?;
        end_activities.iter().try_for_each(|json| {
            let act = json::read_string(json)?;
            let activity = result.activity_key.label_to_activity(act);

            match frequencies_out.entry(activity) {
                hash_map::Entry::Occupied(occupied_entry) => {
                    let weight = occupied_entry.remove();
                    result.add_end_activity_unchecked(activity, &weight);
                }
                hash_map::Entry::Vacant(_) => {
                    //activity not declared
                    return Err(anyhow!(format!(
                        "Non-declared activity {} used as end activity.",
                        act
                    )));
                }
            }
            Ok(())
        })?;

        // empty traces weight is optional
        result.empty_traces_weight =
            json::read_field_fraction_or_null(&json, "empty_traces_weight")
                .with_context(|| "Reading field `empty_traces_weight`.".to_string())?
                .unwrap_or_else(Fraction::zero);

        if result.empty_traces_weight.is_negative() {
            return Err(anyhow!("The weight of empty traces is negative."));
        }

        //listed activities have been removed; the rest must have nothing left over
        for (frequencies, direction, list) in [
            (&frequencies_in, "incoming", "start_activities"),
            (&frequencies_out, "outgoing", "end_activities"),
        ] {
            if let Some((activity, leftover)) = frequencies.iter().find(|(_, f)| !f.is_zero()) {
                return Err(anyhow!(
                    "Activity {} is not in {}, but has {} frequency without an {} edge.",
                    result.activity_key.activity_to_label(activity),
                    list,
                    leftover,
                    direction
                ));
            }
        }

        result.validate()?;

        Ok(result)
    }
}
from_string!(DirectlyFollowsGraph);

impl Exportable for DirectlyFollowsGraph {
    fn export_from_object(object: EbiObject, f: &mut dyn std::io::Write) -> Result<()> {
        match object {
            EbiObject::DirectlyFollowsGraph(dfa) => dfa.export(f),
            _ => Err(anyhow!("Cannot export to DFG.")),
        }
    }

    fn export(&self, f: &mut dyn std::io::Write) -> Result<()> {
        Ok(write!(f, "{}", self)?)
    }
}

impl TranslateActivityKey for DirectlyFollowsGraph {
    fn translate_using_activity_key(&mut self, to_activity_key: &mut ActivityKey) {
        let translator = ActivityKeyTranslator::new(&self.activity_key, to_activity_key);

        translator.translate_trace_mut(&mut self.state_2_activity);

        self.activity_2_state.clear();
        for (state, activity) in self.state_2_activity.iter().enumerate() {
            self.activity_2_state
                .insert(*activity, AutomatonState(state));
        }

        self.activity_key = to_activity_key.clone();
    }
}

impl Infoable for DirectlyFollowsGraph {
    fn info(&self, f: &mut impl std::io::Write) -> Result<()> {
        writeln!(f, "Number of edges\t\t\t{}", self.sources.len())?;
        writeln!(f, "Number of activities\t\t{}", self.activity_key.len())?;
        writeln!(f, "Number of start activities\t{}", self.start_states.len())?;
        writeln!(f, "Number of end activities\t{}", self.end_states.len())?;

        let mut sum: Fraction = self.weights.iter().sum();
        sum += &self.start_states.values().sum::<Fraction>();
        sum += &self.end_states.values().sum::<Fraction>();
        writeln!(f, "Sum weight of edges\t\t{}", sum)?;

        writeln!(f)?;
        self.activity_key().info(f)?;

        Ok(writeln!(f)?)
    }
}

impl Display for DirectlyFollowsGraph {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let activities = Value::Object(
            self.activity_key
                .activities()
                .map(|activity| {
                    let cardinality = self.activity_cardinality(*activity).unwrap();
                    (self.activity_key.activity_to_label(activity).to_string(), {
                        Value::String(cardinality.to_string())
                    })
                })
                .collect(),
        );
        let start_activities = Value::Array(
            self.start_states
                .iter()
                .map(|(a, _)| {
                    Value::String(
                        self.activity_key
                            .activity_to_label(&self.state_2_activity[a.0])
                            .to_string(),
                    )
                })
                .collect(),
        );
        let end_activities = Value::Array(
            self.end_states
                .iter()
                .map(|(a, _)| {
                    Value::String(
                        self.activity_key
                            .activity_to_label(&self.state_2_activity[a.0])
                            .to_string(),
                    )
                })
                .collect(),
        );
        let edges = Value::Array(
            self.sources
                .iter()
                .zip(self.targets.iter().zip(self.weights.iter()))
                .map(|(source, (target, weight))| {
                    Value::Array(vec![
                        Value::Array(vec![
                            Value::String(
                                self.activity_key
                                    .activity_to_label(&self.state_2_activity[source.0])
                                    .to_string(),
                            ),
                            Value::String(
                                self.activity_key
                                    .activity_to_label(&self.state_2_activity[target.0])
                                    .to_string(),
                            ),
                        ]),
                        Value::String(weight.to_string()),
                    ])
                })
                .collect(),
        );

        // empty traces
        let empty_traces = Value::String(self.empty_traces_weight.to_string());

        let json = serde_json::json!(
            {
                "activities": activities,
                "start_activities": start_activities,
                "end_activities": end_activities,
                "directly_follows_relations": edges,
                "empty_traces_weight": empty_traces
            }
        );
        let x = serde_json::to_string(&json).unwrap();
        write!(f, "{}", x)
    }
}

impl Graphable for DirectlyFollowsGraph {
    fn to_dot(&self) -> Result<layout::topo::layout::VisualGraph> {
        let mut graph = VisualGraph::new(layout::core::base::Orientation::LeftToRight);

        //source + sink
        let source = graphable::create_place(&mut graph, "");
        let sink = graphable::create_place(&mut graph, "");

        //empty traces
        if self.empty_traces_weight.is_positive() {
            graphable::create_edge(
                &mut graph,
                &source,
                &sink,
                &format!("{}", self.empty_traces_weight),
            );
        }

        //nodes
        let mut nodes = vec![sink; self.activity_key.len()];
        for activity in self.activity_key.activities() {
            let id = self.activity_key.activity_to_id(*activity);
            let cardinality = self.activity_cardinality(*activity).unwrap_or_default();
            nodes[id] = graphable::create_transition(
                &mut graph,
                self.activity_key.activity_to_label(activity),
                &format!("{}", cardinality),
            );
        }

        //start activities
        for (activity, weight) in self.start_states.iter() {
            graphable::create_edge(
                &mut graph,
                &source,
                &nodes[self
                    .activity_key
                    .activity_to_id(self.state_2_activity[activity.0])],
                &format!("{}", weight),
            );
        }

        //end activities
        for (activity, weight) in self.end_states.iter() {
            graphable::create_edge(
                &mut graph,
                &nodes[self
                    .activity_key
                    .activity_to_id(self.state_2_activity[activity.0])],
                &sink,
                &format!("{}", weight),
            );
        }

        //edges
        for (source, (target, weight)) in self
            .sources
            .iter()
            .zip(self.targets.iter().zip(self.weights.iter()))
        {
            graphable::create_edge(
                &mut graph,
                &nodes[self
                    .activity_key
                    .activity_to_id(self.state_2_activity[source.0])],
                &nodes[self
                    .activity_key
                    .activity_to_id(self.state_2_activity[target.0])],
                &format!("{}", weight),
            );
        }

        Ok(graph)
    }
}

/**
 * States:
 * Initial state = nodes\[len\]
 * Final state = nodes\[len\] + 1. A final state is reached after executing a silent step from an end activity node.
 *
 * Transitions:
 * End activity/Initial state -> final state = edges\[len\]
 * initial state -> start activity = edges\[len\] + 1 ...
 */
impl AutomatonSemantics for DirectlyFollowsGraph {
    fn initial_state(&self) -> Option<AutomatonState> {
        if !self.has_empty_traces() && !self.start_states.iter().any(|(_, w)| w.is_positive()) {
            None
        } else {
            Some(AutomatonState::of(self.state_2_activity.len()))
        }
    }

    fn number_of_states(&self) -> usize {
        self.state_2_activity.len() + 2
    }

    fn states(&self) -> AutomatonStateIterator {
        AutomatonStateIterator(0..self.number_of_states())
    }

    fn is_state_final(&self, state: AutomatonState) -> bool {
        state.0 > self.state_2_activity.len()
    }

    fn transitions(
        &self,
    ) -> Box<
        dyn Iterator<
                Item = (
                    TransitionIndex,
                    AutomatonState,
                    AutomatonState,
                    Option<Activity>,
                ),
            > + '_,
    > {
        //model transitions
        let it1 = self
            .sources
            .iter()
            .zip(self.targets.iter().zip(self.weights.iter()))
            .enumerate()
            .filter(|(_, (_, (_, weight)))| weight.is_positive())
            .map(|(transition, (source, (target, _)))| {
                (
                    transition,
                    *source,
                    *target,
                    Some(self.state_2_activity[target]),
                )
            });

        //end transitions
        let end_transition = self.sources.len();
        let end_state = AutomatonState::of(self.state_2_activity.len() + 1);
        let it2 = self
            .end_states
            .iter()
            .filter(|(_, weight)| weight.is_positive())
            .map(move |(state, _)| (end_transition, state, end_state, None));

        //empty traces
        let start_state = AutomatonState::of(self.state_2_activity.len());
        let it3 = if self.empty_traces_weight.is_positive() {
            Some((self.sources.len(), start_state, end_state, None))
        } else {
            None
        };

        //start transitions
        let start_transition = self.sources.len() + 1;
        let it4 = self
            .start_states
            .iter()
            .filter(|(_, weight)| weight.is_positive())
            .map(move |(state, _)| {
                (
                    start_transition + state.0,
                    start_state,
                    state,
                    Some(self.state_2_activity[state]),
                )
            });

        Box::new(it1.chain(it2).chain(it3).chain(it4))
    }

    fn outgoing_transitions(&self, state: AutomatonState) -> Vec<usize> {
        if state.0 == self.state_2_activity.len() {
            //we are in the initial state
            let mut result = self
                .start_states
                .iter()
                .filter_map(|(node, w)| {
                    if w.is_positive() {
                        Some(self.sources.len() + 1 + node.0)
                    } else {
                        None
                    }
                })
                .collect::<Vec<_>>();

            if self.empty_traces_weight.is_positive() {
                result.push(self.sources.len())
            }

            result
        } else if state.0 > self.state_2_activity.len() {
            //we are in the final state
            vec![]
        } else {
            //we are not in the initial state
            let mut result = vec![];

            //add edges
            let (_, mut i) = self.binary_search(state, AutomatonState::zero());
            while i < self.sources.len() && self.sources[i] == state {
                if self.weights[i].is_positive() {
                    result.push(i);
                }
                i += 1;
            }

            //add transition to final state
            if self
                .end_activity_weight(self.state_2_activity[state])
                .is_some_and(|w| w.is_positive())
            {
                result.push(self.sources.len())
            }

            result
        }
    }

    fn transition_2_target(&self, transition: TransitionIndex) -> Option<AutomatonState> {
        if transition == self.sources.len() {
            //end / empty
            Some(AutomatonState::of(self.state_2_activity.len() + 1))
        } else if transition < self.sources.len() {
            //edge
            Some(AutomatonState::of(self.targets[transition].0))
        } else if transition < self.sources.len() + 1 + self.state_2_activity.len() {
            //start
            Some(AutomatonState::of(transition - (self.sources.len() + 1)))
        } else {
            None
        }
    }

    fn transition_2_activity(&self, transition: TransitionIndex) -> Option<Activity> {
        if transition == self.sources.len() {
            //end transition
            None
        } else if transition < self.sources.len() {
            //edge
            let node = transition;
            Some(self.state_2_activity[self.targets[node].0])
        } else if transition < self.sources.len() + 1 + self.state_2_activity.len() {
            //start transition
            let node = transition - (self.sources.len() + 1);
            Some(self.state_2_activity[node])
        } else {
            None
        }
    }

    fn is_transition_silent(&self, transition: TransitionIndex) -> bool {
        transition == self.sources.len()
    }
}

impl StochasticAutomatonSemantics for DirectlyFollowsGraph {
    fn outgoing_transitions_weight_sum(&self, state: AutomatonState) -> Fraction {
        self.outgoing_transitions(state)
            .into_iter()
            .filter_map(|transition| self.transition_2_weight(state, transition))
            .sum()
    }

    fn transition_2_weight(
        &self,
        state: AutomatonState,
        transition: TransitionIndex,
    ) -> Option<&Fraction> {
        if transition == self.sources.len() {
            if state.0 == self.state_2_activity.len() {
                // empty trace
                Some(&self.empty_traces_weight)
            } else {
                // end
                self.end_states.get(state)
            }
        } else if transition < self.sources.len() {
            //edge
            let node = transition;
            self.weights.get(node)
        } else if transition < self.sources.len() + 1 + self.state_2_activity.len() {
            //start
            let node = transition - (self.sources.len() + 1);
            self.start_states.get(AutomatonState::of(node))
        } else {
            None
        }
    }
}

#[cfg(any(test, doctest, feature = "testactivities"))]
impl TestActivityKey for DirectlyFollowsGraph {
    fn test_activity_key(&self) {
        self.state_2_activity
            .iter()
            .for_each(|activity| self.activity_key().assert_activity_is_of_key(activity));
    }
}

mod edit {
    use crate::{AutomatonState, DirectlyFollowsGraph};
    use anyhow::{Result, anyhow};
    use ebi_activity_key::Activity;
    use ebi_bpmn::ebi_arithmetic::{Fraction, Signed};
    use intmap::Entry;
    use std::collections::btree_map;

    impl DirectlyFollowsGraph {
        /// Adds an activity to the DFG, or returns its state if it was already there.
        pub(super) fn add_or_get_state(&mut self, activity: Activity) -> AutomatonState {
            let new_node = AutomatonState::of(self.activity_2_state.len());
            match self.activity_2_state.entry(activity) {
                btree_map::Entry::Occupied(occupied_entry) => *occupied_entry.get(),
                btree_map::Entry::Vacant(vacant_entry) => {
                    self.state_2_activity.push(activity);
                    vacant_entry.insert(new_node);
                    new_node
                }
            }
        }

        /// Adds a start activity to the DFG.
        ///
        /// May leave the DFG in an invalid state; see [Self::validate()]; it is the responsibility of the caller to ensure validity.
        pub fn add_start_activity_unchecked(&mut self, activity: Activity, weight: &Fraction) {
            let node = self.add_or_get_state(activity);
            match self.start_states.entry(node) {
                Entry::Occupied(mut occupied_entry) => *occupied_entry.get_mut() += weight,
                Entry::Vacant(vacant_entry) => {
                    vacant_entry.insert(weight.clone());
                }
            }
        }

        /// Adds an end activity to the DFG.
        ///
        /// May leave the DFG in an invalid state; see [Self::validate()]; it is the responsibility of the caller to ensure validity.
        pub fn add_end_activity_unchecked(&mut self, activity: Activity, weight: &Fraction) {
            let node = self.add_or_get_state(activity);
            match self.end_states.entry(node) {
                Entry::Occupied(mut occupied_entry) => *occupied_entry.get_mut() += weight,
                Entry::Vacant(vacant_entry) => {
                    vacant_entry.insert(weight.clone());
                }
            }
        }

        /// Removes a start activity from the DFG.
        ///
        /// May leave the DFG in an invalid state; see [Self::validate()]; it is the responsibility of the caller to ensure validity.
        pub fn remove_start_activity_unchecked(&mut self, activity: Activity) {
            let node = self.add_or_get_state(activity);
            self.start_states.remove(node);
        }

        /// Removes an end activity from the DFG.
        ///
        /// May leave the DFG in an invalid state; see [Self::validate()]; it is the responsibility of the caller to ensure validity.
        pub fn remove_end_activity_unchecked(&mut self, activity: Activity) {
            let node = self.add_or_get_state(activity);
            self.end_states.remove(node);
        }

        /// Adds an edge to the DFG.
        ///
        /// If the weight is zero, the edge cannot be taken.
        /// It is the responsibility of the caller to ensure the DFG remains valid.
        pub fn add_edge_unchecked(
            &mut self,
            source: Activity,
            target: Activity,
            weight: &Fraction,
        ) {
            let source = self.add_or_get_state(source);
            let target = self.add_or_get_state(target);
            let (found, from) = self.binary_search(source, target);
            if found {
                //edge already present
                self.weights[from] += weight;
            } else {
                //new edge
                self.sources.insert(from, source);
                self.targets.insert(from, target);
                self.weights.insert(from, weight.clone());
            }
        }

        /// Returns a mutable reference to the weight of the edge, or `None` if the edge does not exist.
        ///
        /// Setting this weight to zero means that the edge cannot be taken.
        ///
        /// It is the responsibility of the caller to ensure that the DFG remains valid; see [Self::validate()].
        pub fn edge_weight_mut_unchecked(
            &mut self,
            source: Activity,
            target: Activity,
        ) -> Option<&mut Fraction> {
            let source_state = self.activity_2_state.get(&source)?;
            let target_state = self.activity_2_state.get(&target)?;

            let (found, from) = self.binary_search(*source_state, *target_state);
            if found {
                Some(&mut self.weights[from])
            } else {
                None
            }
        }

        /// Removes an edge and returns its weight, or `None` if there was no such edge.
        ///
        /// It is the responsibility of the caller to ensure that the DFG remains valid; see [Self::validate()].
        pub fn remove_edge_unchecked(
            &mut self,
            source: Activity,
            target: Activity,
        ) -> Option<Fraction> {
            let source_state = *self.activity_2_state.get(&source)?;
            let target_state = *self.activity_2_state.get(&target)?;
            let (found, edge) = self.binary_search(source_state, target_state);
            if !found {
                return None;
            }

            self.sources.remove(edge);
            self.targets.remove(edge);
            Some(self.weights.remove(edge))
        }

        /// Iterates over all edges, with mutable references to the weight of each edge.
        ///
        /// If the weight is set to 0, the edge cannot be taken, but remains in the graph.
        ///
        /// It is the responsibility of the caller to ensure that the DFG remains valid; see [Self::validate()].
        pub fn edges_mut_unchecked(
            &mut self,
        ) -> impl Iterator<Item = (Activity, Activity, &mut Fraction)> {
            self.sources
                .iter()
                .map(|state| self.state_2_activity[state])
                .zip(
                    self.targets
                        .iter()
                        .map(|state| self.state_2_activity[state])
                        .zip(self.weights.iter_mut()),
                )
                .map(|(a, (b, c))| (a, b, c))
        }

        /// Calls the `closure` on each normal edge, and removes the edge if it returns `false`.
        ///
        /// It is the responsibility of the caller to ensure that the DFG remains valid; see [Self::validate()].
        pub fn retain_edges_unchecked(
            &mut self,
            closure: impl Fn(Activity, Activity, &mut Fraction) -> bool,
        ) {
            let mut edge_i = 0;
            while edge_i < self.sources.len() {
                if !(closure)(
                    self.state_2_activity[self.sources[edge_i]],
                    self.state_2_activity[self.targets[edge_i]],
                    &mut self.weights[edge_i],
                ) {
                    self.sources.remove(edge_i);
                    self.targets.remove(edge_i);
                    self.weights.remove(edge_i);
                } else {
                    edge_i += 1;
                }
            }
        }

        /// Calls the `closure` on each start activity, and removes that if it returns `false`.
        ///
        /// It is the responsibility of the caller to ensure that the DFG remains valid; see [Self::validate()].
        pub fn retain_start_activities_unchecked(
            &mut self,
            closure: impl Fn(Activity, &Fraction) -> bool,
        ) {
            self.start_states.retain(|state, weight| {
                let activity = self.state_2_activity[state];
                (closure)(activity, weight)
            });
        }

        /// Calls the `closure` on each end activity, and removes that if it returns `false`.
        ///
        /// It is the responsibility of the caller to ensure that the DFG remains valid; see [Self::validate()].
        pub fn retain_end_activities_unchecked(
            &mut self,
            closure: impl Fn(Activity, &Fraction) -> bool,
        ) {
            self.end_states.retain(|state, weight| {
                let activity = self.state_2_activity[state];
                (closure)(activity, weight)
            });
        }

        /// Adds weight to the empty traces of this DFG.
        ///
        /// If the weight becomes zero, empty traces cannot happen.
        /// If the weight becomes negative, an error is returned and the value is not updated.
        pub fn add_empty_trace(&mut self, weight: &Fraction) -> Result<()> {
            let new_weight = &self.empty_traces_weight + weight;
            if new_weight.is_negative() {
                return Err(anyhow!("Empty traces weight became zero."));
            }
            self.empty_traces_weight = new_weight;
            Ok(())
        }

        /// Adds weight to the empty traces of this DFG.
        ///
        /// It is the responsibility of the caller to ensure that the empty trace weight stays non-negative; see [Self::validate()].
        pub fn add_empty_trace_unchecked(&mut self, weight: &Fraction) {
            self.empty_traces_weight += weight;
        }

        /// Applies the closure to mutable references of (edge weights, start state weights, end state weights, empty traces weight).
        ///
        /// Will return an error if the DFG becomes invalid.
        /// If an error is returned, the tree is not updated.
        /// Please note that the order of start and end state weights is not guaranteed.
        ///
        /// If the caller can guarantee that the DFG is valid at the end of the closure, [Self::weights_mut_unchecked()] is a more efficient option.
        pub fn weights_mut(
            &mut self,
            closure: impl FnOnce(
                std::slice::IterMut<'_, Fraction>,
                intmap::ValuesMut<AutomatonState, Fraction>,
                intmap::ValuesMut<AutomatonState, Fraction>,
                &mut Fraction,
            ) -> Result<()>,
        ) -> Result<()> {
            let weights = self.weights.clone();
            let start_states = self.start_states.clone();
            let end_states = self.end_states.clone();
            let empty_traces_weight = self.empty_traces_weight.clone();

            match (closure)(
                self.weights.iter_mut(),
                self.start_states.values_mut(),
                self.end_states.values_mut(),
                &mut self.empty_traces_weight,
            ) {
                Ok(_) => {}
                Err(err) => {
                    let _ = std::mem::replace(&mut self.weights, weights);
                    let _ = std::mem::replace(&mut self.start_states, start_states);
                    let _ = std::mem::replace(&mut self.end_states, end_states);
                    let _ = std::mem::replace(&mut self.empty_traces_weight, empty_traces_weight);
                    return Err(err);
                }
            };

            if let Err(err) = self.validate() {
                let _ = std::mem::replace(&mut self.weights, weights);
                let _ = std::mem::replace(&mut self.start_states, start_states);
                let _ = std::mem::replace(&mut self.end_states, end_states);
                let _ = std::mem::replace(&mut self.empty_traces_weight, empty_traces_weight);
                return Err(err);
            }

            Ok(())
        }

        /// Returns mutable references of (edge weights, start state weights, end state weights, empty traces weight).
        ///
        /// It is the responsibility of the caller to ensure that all weights remain non-negative.
        /// Please note that the order of start and end state weights is not guaranteed.
        ///
        /// See also: [Self::weights_mut()].
        pub fn weights_mut_unchecked(
            &mut self,
        ) -> (
            std::slice::IterMut<'_, Fraction>,
            intmap::ValuesMut<'_, AutomatonState, Fraction>,
            intmap::ValuesMut<'_, AutomatonState, Fraction>,
            &mut Fraction,
        ) {
            (
                self.weights.iter_mut(),
                self.start_states.values_mut(),
                self.end_states.values_mut(),
                &mut self.empty_traces_weight,
            )
        }
    }
}

#[cfg(test)]
mod test {
    use crate::{
        AutomatonSemantics, DirectlyFollowsGraph, EventLogEventAttributes,
        StochasticAutomatonSemantics,
    };
    use ebi_activity_key::{HasActivityKey, TestActivityKey, TranslateActivityKey};
    use ebi_bpmn::ebi_arithmetic::Fraction;
    use std::fs;

    #[test]
    fn translate() {
        let fin = fs::read_to_string("testfiles/simple_log_markovian_abstraction.xes").unwrap();
        let mut log = fin.parse::<EventLogEventAttributes>().unwrap();

        let fin2 = fs::read_to_string("testfiles/aa-ab-ba.dfg").unwrap();
        let mut model = fin2.parse::<DirectlyFollowsGraph>().unwrap();

        model.translate_using_activity_key(log.activity_key_mut());

        model.test_activity_key();
        log.test_activity_key();
    }

    /// Two start activities, both also end activities, and an edge a -> b.
    fn two_starts() -> DirectlyFollowsGraph {
        let mut dfg = DirectlyFollowsGraph::new_with_activity_key(Default::default());
        let a = dfg.activity_key.label_to_activity("a");
        let b = dfg.activity_key.label_to_activity("b");
        dfg.add_start_activity_unchecked(a, &Fraction::from(1));
        dfg.add_start_activity_unchecked(b, &Fraction::from(3));
        dfg.add_edge_unchecked(a, b, &Fraction::from(1));
        dfg.add_end_activity_unchecked(a, &Fraction::from(1));
        dfg.add_end_activity_unchecked(b, &Fraction::from(4));
        dfg
    }

    #[test]
    fn empty_trace_has_weight() {
        let mut dfg = two_starts();
        dfg.add_empty_trace_unchecked(&Fraction::from(2));
        let initial = dfg.initial_state().unwrap();
        let empty = dfg
            .outgoing_transitions(initial)
            .into_iter()
            .find(|t| dfg.is_transition_silent(*t))
            .unwrap();

        assert_eq!(
            dfg.transition_2_weight(initial, empty),
            Some(&Fraction::from(2))
        );
        assert_eq!(
            dfg.outgoing_transitions_weight_sum(initial),
            Fraction::from(6)
        );
    }

    #[test]
    fn transitions_agree_with_outgoing_transitions() {
        let dfg = two_starts();
        for state in dfg.states() {
            let mut listed = vec![];
            for (transition, source, target, activity) in dfg.transitions() {
                if source == state {
                    assert_eq!(dfg.transition_2_target(transition), Some(target));
                    assert_eq!(dfg.transition_2_activity(transition), activity);
                    listed.push(transition);
                }
            }
            let mut outgoing = dfg.outgoing_transitions(state);
            listed.sort();
            outgoing.sort();
            assert_eq!(listed, outgoing);
        }
    }

    #[test]
    fn transitions_include_empty_trace() {
        let mut dfg = DirectlyFollowsGraph::new_with_activity_key(Default::default());
        dfg.add_empty_trace_unchecked(&Fraction::from(1));
        let initial = dfg.initial_state().unwrap();
        let listed = dfg.transitions().collect::<Vec<_>>();

        assert_eq!(listed.len(), 1);
        let (transition, source, target, activity) = listed[0];
        assert_eq!(source, initial);
        assert!(dfg.is_state_final(target));
        assert!(dfg.is_transition_silent(transition));
        assert_eq!(activity, None);
    }

    #[test]
    fn import_rejects_leftovers() {
        let dfg = r#"{"activities": {"a": "2", "b": "1"},
        "start_activities": ["a"], "end_activities": ["b"],
        "directly_follows_relations": [[["a", "b"], "1"]]}"#;
        assert!(dfg.parse::<DirectlyFollowsGraph>().is_err());
    }

    #[test]
    fn export_import_round_trip() {
        let mut dfg = DirectlyFollowsGraph::new_with_activity_key(Default::default());
        let a = dfg.activity_key.label_to_activity("a");
        let b = dfg.activity_key.label_to_activity("b");
        let c = dfg.activity_key.label_to_activity("c");

        //balanced: start + incoming = outgoing + end
        dfg.add_empty_trace(&Fraction::from(2)).unwrap();
        dfg.add_start_activity_unchecked(a, &Fraction::from(3));
        dfg.add_start_activity_unchecked(b, &Fraction::from(1));
        dfg.add_edge_unchecked(a, b, &Fraction::from(2));
        dfg.add_end_activity_unchecked(a, &Fraction::from(1));
        dfg.add_end_activity_unchecked(b, &Fraction::from(3));

        //a removed edge, to an activity that occurs nowhere else
        dfg.add_edge_unchecked(a, c, &Fraction::from(5));
        dfg.remove_edge_unchecked(a, c);

        let mut imported = dfg
            .to_string()
            .parse::<DirectlyFollowsGraph>()
            .expect("an exported graph must be importable");
        let a2 = imported.activity_key.label_to_activity("a");
        let b2 = imported.activity_key.label_to_activity("b");

        assert_eq!(imported.empty_traces_weight, dfg.empty_traces_weight);
        for (old, new) in [(a, a2), (b, b2)] {
            assert_eq!(
                imported.start_activity_weight(new),
                dfg.start_activity_weight(old)
            );
            assert_eq!(
                imported.end_activity_weight(new),
                dfg.end_activity_weight(old)
            );
        }
        for (old_source, new_source) in [(a, a2), (b, b2)] {
            for (old_target, new_target) in [(a, a2), (b, b2)] {
                assert_eq!(
                    imported.edge_weight(new_source, new_target),
                    dfg.edge_weight(old_source, old_target)
                );
            }
        }
        //the removed edge must be gone
        assert_eq!(imported.edges().count(), 1);
        assert_eq!(imported.sources.len(), 1);
    }

    #[test]
    fn zero_end_weight_cannot_be_taken() {
        let mut dfg = DirectlyFollowsGraph::new_with_activity_key(Default::default());
        let a = dfg.activity_key.label_to_activity("a");
        dfg.add_end_activity_unchecked(a, &Fraction::default());
        let state = *dfg.activity_2_state.get(&a).unwrap();
        assert!(dfg.outgoing_transitions(state).is_empty());
    }

    #[test]
    fn is_valid_checks_balance() {
        let mut dfg = DirectlyFollowsGraph::new_with_activity_key(Default::default());
        assert!(dfg.validate().is_ok());

        let a = dfg.activity_key.label_to_activity("a");
        let b = dfg.activity_key.label_to_activity("b");
        dfg.add_start_activity_unchecked(a, &Fraction::from(2));
        dfg.add_edge_unchecked(a, b, &Fraction::from(2));
        assert!(dfg.validate().is_err());

        dfg.add_end_activity_unchecked(b, &Fraction::from(2));
        assert!(dfg.validate().is_ok());

        dfg.remove_edge_unchecked(a, b);
        assert!(dfg.validate().is_err());
    }

    #[test]
    fn remove_edge_deletes() {
        let mut dfg = two_starts();
        let a = dfg.activity_key.label_to_activity("a");
        let b = dfg.activity_key.label_to_activity("b");
        let c = dfg.activity_key.label_to_activity("c");

        assert_eq!(dfg.remove_edge_unchecked(a, c), None);
        assert_eq!(dfg.number_of_states(), 4); //c was not added

        assert_eq!(dfg.remove_edge_unchecked(a, b), Some(Fraction::from(1)));
        assert!(!dfg.contains_edge(a, b));
        assert_eq!(dfg.edges().count(), 0);
        assert_eq!(dfg.remove_edge_unchecked(a, b), None);
    }
}
