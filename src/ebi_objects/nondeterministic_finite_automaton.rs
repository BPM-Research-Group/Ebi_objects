use std::{cmp::Ordering, fmt::Display};

use crate::{
    AutomatonSemantics, AutomatonState, AutomatonStateIterator, EbiObject, Exportable, Graphable,
    Importable, Infoable, TransitionIndex,
    anyhow::{Result, anyhow},
    ebi_objects::directly_follows_model::dfg_format_comparison,
    line_reader::LineReader,
    traits::{
        graphable,
        importable::{ImporterParameter, ImporterParameterValues, from_string},
    },
};
use anyhow::Context;
#[cfg(any(test, doctest, feature = "testactivities"))]
use ebi_activity_key::TestActivityKey;
use ebi_activity_key::{
    Activity, ActivityKey, ActivityKeyTranslator, HasActivityKey, TranslateActivityKey,
};
use ebi_derive::ActivityKey;
use layout::topo::layout::VisualGraph;

pub const HEADER: &str = "non-deterministic finite automaton";

/// A non-deterministic automaton that keeps its edges as a sorted list.
/// Each edge is kept once; duplicates are avoided.
#[derive(Clone, Debug, ActivityKey)]
pub struct NondeterministicFiniteAutomaton {
    pub(crate) activity_key: ActivityKey,

    /// If the initial state is None, then the language is empty
    pub initial_state: Option<AutomatonState>,

    pub sources: Vec<AutomatonState>, //transition -> source of arc
    pub targets: Vec<AutomatonState>, //transition -> target of arc
    pub activities: Vec<Option<Activity>>, //transition -> activity of arc
    pub final_states: Vec<bool>,      //state -> termination probability
}

impl Default for NondeterministicFiniteAutomaton {
    /// Create an empty SNFA with a single initial / final state
    fn default() -> Self {
        Self::new_with_activity_key(ActivityKey::default())
    }
}

impl NondeterministicFiniteAutomaton {
    /// Creates an NFA without states; having the empty language.
    pub fn new_empty() -> Self {
        Self {
            activity_key: ActivityKey::default(),
            initial_state: None,
            sources: vec![],
            targets: vec![],
            activities: vec![],
            final_states: vec![],
        }
    }
    /// Creates an NFA with an initial state that is not final.
    pub fn new_with_activity_key(activity_key: ActivityKey) -> Self {
        Self {
            activity_key,
            initial_state: Some(AutomatonState::zero()),
            sources: vec![],
            targets: vec![],
            activities: vec![],
            final_states: vec![false],
        }
    }

    pub fn set_initial_state(&mut self, state: Option<AutomatonState>) {
        if let Some(state) = state {
            self.ensure_states(state);
        }
        self.initial_state = state;
    }

    /// Ensures that a state with index `new_max_state` exists
    fn ensure_states(&mut self, new_max_state: AutomatonState) {
        while self.final_states.len() <= new_max_state.0 {
            self.add_state();
        }
    }

    /// Add a transition.
    pub fn add_transition(
        &mut self,
        source: AutomatonState,
        activity: Option<Activity>,
        target: AutomatonState,
    ) -> Result<()> {
        self.ensure_states(source);
        self.ensure_states(target);

        let (found, from) = self.binary_search(source, self.label_to_id(activity), target);
        if found {
            //edge already present
        } else {
            self.sources.insert(from, source);
            self.targets.insert(from, target);
            self.activities.insert(from, activity);
        }
        Ok(())
    }

    /// Adds the probability to the transition. Returns the target state, which may be new.
    ///
    /// The caller is responsible for updating termination.
    /// This function will not introduce non-determinism (except if `activity` is `None`).
    pub fn take_or_add_transition(
        &mut self,
        source_state: AutomatonState,
        activity: Option<Activity>,
    ) -> AutomatonState {
        let (found, mut transition) = self.binary_search(
            source_state,
            self.label_to_id(activity),
            AutomatonState::zero(),
        );
        if found
            || (transition < self.sources.len()
                && self.sources[transition] == source_state
                && self.activities[transition] == activity)
        {
            //there is already an edge (source, activity, target); add to its probability
            self.targets[transition]
        } else {
            //find the last position where our edge could be
            let (_, transition2) = self.binary_search(
                source_state,
                self.label_to_id(activity),
                AutomatonState::of(self.final_states.len()),
            );

            //our edge could be anywhere between transition1 (inclusive) and transition2 (inclusive)
            if transition != transition2 {
                // There is already at least one transition of (source, activity, _).
                transition += 1;
                self.targets[transition]
            } else {
                let target = self.add_state();
                self.sources.insert(transition, source_state);
                self.targets.insert(transition, target);
                self.activities.insert(transition, activity);
                target
            }
        }
    }

    /// Adds a state that cannot terminate.
    pub fn add_state(&mut self) -> AutomatonState {
        let state = self.final_states.len();
        self.final_states.push(false);
        AutomatonState::of(state)
    }

    fn compare(
        source1: AutomatonState,
        activity1: usize,
        target1: AutomatonState,
        source2: AutomatonState,
        activity2: usize,
        target2: AutomatonState,
    ) -> Ordering {
        if source1 < source2 {
            Ordering::Greater
        } else if source1 > source2 {
            Ordering::Less
        } else if activity2 > activity1 {
            Ordering::Greater
        } else if activity2 < activity1 {
            Ordering::Less
        } else if target1 < target2 {
            Ordering::Greater
        } else if target1 > target2 {
            Ordering::Less
        } else {
            Ordering::Equal
        }
    }

    pub fn set_final_state(&mut self, state: AutomatonState, is_final: bool) {
        self.ensure_states(state);
        self.final_states[state] = is_final;
    }

    pub fn label_to_id(&self, label: Option<Activity>) -> usize {
        if let Some(activity) = label {
            1 + self.activity_key().activity_to_id(activity)
        } else {
            0
        }
    }

    pub fn binary_search(
        &self,
        source: AutomatonState,
        activity: usize,
        target: AutomatonState,
    ) -> (bool, usize) {
        if self.sources.is_empty() {
            return (false, 0);
        }

        let mut size = self.sources.len();
        let mut left = 0;
        let mut right = size;
        while left < right {
            let mid = left + size / 2;

            let cmp = Self::compare(
                source,
                activity,
                target,
                self.sources[mid],
                self.label_to_id(self.activities[mid]),
                self.targets[mid],
            );

            left = if cmp == Ordering::Less { mid + 1 } else { left };
            right = if cmp == Ordering::Greater { mid } else { right };
            if cmp == Ordering::Equal {
                assert!(mid < self.sources.len());
                return (true, mid);
            }

            size = right - left;
        }

        assert!(left <= self.sources.len());
        (false, left)
    }

    /// Returns an iterator over the outgoing edges of `source`.
    /// That is, (source, target, label)
    pub fn outgoing_edges(
        &'_ self,
        source: AutomatonState,
    ) -> NondeterministicFiniteAutomatonIterator<'_> {
        let (_, start) = self.binary_search(source, 0, AutomatonState::zero());
        let (_, end) = self.binary_search(source, usize::MAX, AutomatonState::of(usize::MAX));
        NondeterministicFiniteAutomatonIterator {
            it_sources: self.sources[start..end].iter(),
            it_targets: self.targets[start..end].iter(),
            it_activities: self.activities[start..end].iter(),
        }
    }
}

impl TranslateActivityKey for NondeterministicFiniteAutomaton {
    fn translate_using_activity_key(&mut self, to_activity_key: &mut ActivityKey) {
        let translator = ActivityKeyTranslator::new(&self.activity_key, to_activity_key);
        self.activity_key = to_activity_key.clone();

        //as the order of activities may have changed, we need to rebuild the transitions
        let mut sources = Vec::with_capacity(self.sources.len());
        let mut targets = Vec::with_capacity(self.sources.len());
        let mut activities = Vec::with_capacity(self.sources.len());

        std::mem::swap(&mut self.sources, &mut sources);
        std::mem::swap(&mut self.targets, &mut targets);
        std::mem::swap(&mut self.activities, &mut activities);

        /*
         * The order will remain largely the same, as transitions are first sorted by source, which does not change.
         * Therefore, we add the transitions back in the original order as much as possible.
         * A potential further optimisation would be to apply a proper sorting algorithm, or to avoid binary search.
         */
        for (source, (target, old_activity)) in
            sources.into_iter().zip(targets.into_iter().zip(activities))
        {
            let activity = old_activity.map(|activity| translator.translate_activity(activity));
            let (_, from) = self.binary_search(source, self.label_to_id(activity), target);

            self.sources.insert(from, source);
            self.targets.insert(from, target);
            self.activities.insert(from, activity);
        }
    }
}

impl Display for NondeterministicFiniteAutomaton {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        writeln!(f, "{}", HEADER)?;
        if let Some(i) = self.initial_state {
            writeln!(f, "# initial state\n{:?}", i)?;
        } else {
            writeln!(f, "#initial state\nnone")?;
        }
        writeln!(f, "# number of states\n{}", self.final_states.len())?;
        writeln!(
            f,
            "# number of final states\n{}",
            self.final_states.iter().filter(|x| **x).count()
        )?;
        for (state, is_final) in self.final_states.iter().enumerate() {
            if *is_final {
                writeln!(f, "{state}")?;
            }
        }

        writeln!(f, "# number of transitions\n{}", self.sources.len())?;

        for transition in 0..self.sources.len() {
            writeln!(
                f,
                "# transition {}\n# source\n{}\n# target\n{}",
                transition, self.sources[transition], self.targets[transition],
            )?;
            writeln!(f, "# activity")?;
            LineReader::write_activity_or_silent(
                f,
                self.activities[transition],
                &self.activity_key,
            )?;
        }
        Ok(())
    }
}

impl Importable for NondeterministicFiniteAutomaton {
    const IMPORTER_PARAMETERS: &[ImporterParameter] = &[];

    const FILE_FORMAT_SPECIFICATION_LATEX: &str = concat!("A non-deterministic finite automaton is a line-based structure. Lines starting with a \\# are ignored.
    This first line is exactly `non-deterministic finite automaton'.
    The second line is the initial state of the NFA, or the word `None'.
    The third line is the number of states in the NFA.
    The fourth line is the number of states that are final, followed by the index of a state, each on its own line. A state that has no outgoing transitions transitions is considered final, even if it is not mentioned.
    Then, a line with the number of transitions in the NFA.
    Then, for each transition, the following lines are next: 
    (i) the source state of the transition;
    (ii) the target state of the transition;
    (iii) the word `silent' or the word `label ' directly followed by the activity label, or a line with `multiline label' followed by the label, terminated with a line `multiline\\$' (a `\\$' at each line end can be escaped with `\\$\\$').

    A non-deterministic finite automaton will have one edge for each (source, activity, target).
    
    For instance:
    \\lstinputlisting[language=ebilines, style=boxed]{../testfiles/aa-ab-ba.nfa}", dfg_format_comparison!());

    fn import_as_object(
        reader: &mut dyn std::io::BufRead,
        parameter_values: &ImporterParameterValues,
    ) -> Result<EbiObject> {
        Ok(EbiObject::NondeterministicFiniteAutomaton(Self::import(
            reader,
            parameter_values,
        )?))
    }

    fn import(
        reader: &mut dyn std::io::BufRead,
        _parameter_values: &ImporterParameterValues,
    ) -> Result<Self>
    where
        Self: Sized,
    {
        let mut lreader = LineReader::new(reader);

        let mut result = Self::default();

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

        //read initial state
        let initial_state = lreader
            .next_line_string()
            .with_context(|| "failed to read initial state")?;
        result.initial_state = if &initial_state.trim_start().to_lowercase()[..] == "none" {
            None
        } else {
            Some(AutomatonState::of(
                initial_state
                    .parse::<usize>()
                    .with_context(|| "failed to read initial state")?,
            ))
        };

        //read the number of states
        let number_of_states = lreader
            .next_line_index()
            .with_context(|| "failed to read number of states")?;
        for _ in 1..number_of_states {
            result.add_state();
        }

        //read the number of final states
        let number_of_final_states = lreader
            .next_line_index()
            .with_context(|| "failed to read number of final states")?;
        for _ in 0..number_of_final_states {
            let final_state = lreader
                .next_line_index()
                .with_context(|| "Failed to read a final state.")?;
            result.final_states[final_state] = true;
        }

        //read the number of transitions
        let number_of_transitions = lreader
            .next_line_index()
            .with_context(|| "failed to read number of transitions")?;

        for transition in 0..number_of_transitions {
            //read transitions

            //read source
            let source = AutomatonState::of(lreader.next_line_index().with_context(|| {
                format!("could not read source state of transition {}", transition)
            })?);
            if source.0 >= number_of_states {
                return Err(anyhow!(
                    "transition {} has an invalid source {}",
                    transition,
                    source
                ));
            }

            //read target
            let target = AutomatonState::of(lreader.next_line_index().with_context(|| {
                format!("could not read target state of transition {}", transition)
            })?);
            if target.0 >= number_of_states {
                return Err(anyhow!(
                    "transition {} has an invalid target {}",
                    transition,
                    target
                ));
            }

            //read label
            let label = lreader
                .next_activity_or_silent(&mut result.activity_key)
                .with_context(|| anyhow!("Reading label of transition {}", transition))?;

            result
                .add_transition(source, label, target)
                .with_context(|| format!("could not add transition {}", transition))?;
        }

        Ok(result)
    }
}
from_string!(NondeterministicFiniteAutomaton);

impl Infoable for NondeterministicFiniteAutomaton {
    fn info(&self, f: &mut impl std::io::Write) -> Result<()> {
        writeln!(f, "Number of states\t{}", self.final_states.len())?;
        writeln!(f, "Number of transitions\t{}", self.sources.len())?;
        writeln!(f, "Number of activities\t{}", self.activity_key.len())?;

        writeln!(f)?;
        self.activity_key().info(f)?;

        Ok(writeln!(f)?)
    }
}

impl Graphable for NondeterministicFiniteAutomaton {
    fn to_dot(&self) -> Result<VisualGraph> {
        let mut graph = VisualGraph::new(layout::core::base::Orientation::LeftToRight);

        let mut places = vec![];
        for state in 0..self.final_states.len() {
            if self.final_states[state] {
                places.push(graphable::create_transition(
                    &mut graph,
                    &state.to_string(),
                    "",
                ));
            } else {
                places.push(graphable::create_place(&mut graph, &state.to_string()));
            }
        }

        for transition in 0..self.sources.len() {
            let source = places[self.sources[transition]];
            let target = places[self.targets[transition]];
            let activity = if let Some(activity) = self.activities[transition] {
                self.activity_key.activity_to_label(&activity)
            } else {
                "τ"
            };

            graphable::create_edge(&mut graph, &source, &target, activity);
        }

        Ok(graph)
    }
}

impl Exportable for NondeterministicFiniteAutomaton {
    fn export_from_object(object: crate::EbiObject, f: &mut dyn std::io::Write) -> Result<()> {
        match object {
            EbiObject::NondeterministicFiniteAutomaton(nfa) => nfa.export(f),
            EbiObject::StochasticNondeterministicFiniteAutomaton(sdfa) => {
                Self::from(sdfa).export(f)
            }
            EbiObject::DeterministicFiniteAutomaton(sdfa) => Self::from(sdfa).export(f),
            EbiObject::DirectlyFollowsGraph(sdfa) => Self::from(sdfa).export(f),
            EbiObject::DirectlyFollowsModel(sdfa) => Self::from(sdfa).export(f),
            EbiObject::StochasticDeterministicFiniteAutomaton(sdfa) => Self::from(sdfa).export(f),
            EbiObject::FiniteStochasticLanguage(slang) => Self::from(slang).export(f),
            EbiObject::FiniteLanguage(slang) => Self::from(slang).export(f),
            EbiObject::StochasticProcessTree(sptree) => Self::from(sptree).export(f),
            EbiObject::EventLog(log) => Self::from(log).export(f),
            EbiObject::EventLogTraceAttributes(log) => Self::from(log).export(f),
            EbiObject::EventLogXes(log) => Self::from(log).export(f),
            EbiObject::EventLogCsv(log) => Self::from(log).export(f),
            EbiObject::EventLogOcel(log) => Self::from(log).export(f),
            EbiObject::StochasticDirectlyFollowsModel(slang) => Self::from(slang).export(f),
            _ => Err(anyhow!(
                "Cannot export {} {} as an NFA.",
                object.get_type().get_article(),
                object.get_type()
            )),
        }
    }

    fn export(&self, f: &mut dyn std::io::Write) -> Result<()> {
        Ok(write!(f, "{}", self)?)
    }
}

impl<'a> IntoIterator for &'a NondeterministicFiniteAutomaton {
    type Item = (&'a AutomatonState, &'a AutomatonState, &'a Option<Activity>);

    type IntoIter = NondeterministicFiniteAutomatonIterator<'a>;

    fn into_iter(self) -> Self::IntoIter {
        Self::IntoIter {
            it_sources: self.sources.iter(),
            it_targets: self.targets.iter(),
            it_activities: self.activities.iter(),
        }
    }
}

pub struct NondeterministicFiniteAutomatonIterator<'a> {
    it_sources: std::slice::Iter<'a, AutomatonState>,
    it_targets: std::slice::Iter<'a, AutomatonState>,
    it_activities: std::slice::Iter<'a, Option<Activity>>,
}

impl<'a> Iterator for NondeterministicFiniteAutomatonIterator<'a> {
    type Item = (&'a AutomatonState, &'a AutomatonState, &'a Option<Activity>);

    fn next(&mut self) -> Option<Self::Item> {
        if let Some(source) = self.it_sources.next() {
            let target = self.it_targets.next().unwrap();
            let activity = self.it_activities.next().unwrap();

            Some((source, target, activity))
        } else {
            None
        }
    }

    fn size_hint(&self) -> (usize, Option<usize>) {
        self.it_sources.size_hint()
    }
}

impl<'a> IntoIterator for &'a mut NondeterministicFiniteAutomaton {
    type Item = (&'a AutomatonState, &'a AutomatonState, &'a Option<Activity>);

    type IntoIter = NondeterministicFiniteAutomatonMutIterator<'a>;

    fn into_iter(self) -> Self::IntoIter {
        Self::IntoIter {
            it_sources: self.sources.iter(),
            it_targets: self.targets.iter(),
            it_activities: self.activities.iter(),
        }
    }
}

pub struct NondeterministicFiniteAutomatonMutIterator<'a> {
    it_sources: std::slice::Iter<'a, AutomatonState>,
    it_targets: std::slice::Iter<'a, AutomatonState>,
    it_activities: std::slice::Iter<'a, Option<Activity>>,
}

impl<'a> Iterator for NondeterministicFiniteAutomatonMutIterator<'a> {
    type Item = (&'a AutomatonState, &'a AutomatonState, &'a Option<Activity>);

    fn next(&mut self) -> Option<Self::Item> {
        if let Some(source) = self.it_sources.next() {
            let target = self.it_targets.next().unwrap();
            let activity = self.it_activities.next().unwrap();

            Some((source, target, activity))
        } else {
            None
        }
    }

    fn size_hint(&self) -> (usize, Option<usize>) {
        self.it_sources.size_hint()
    }
}

/**
 * terminating_probabilities.len() = final state
 *
 * 0..sources.len() = explicit transitions
 * sources.len()    = transition to final state
 */
impl AutomatonSemantics for NondeterministicFiniteAutomaton {
    fn initial_state(&self) -> Option<AutomatonState> {
        self.initial_state
    }

    fn number_of_states(&self) -> usize {
        self.sources.len() + 1
    }

    fn states(&self) -> AutomatonStateIterator {
        AutomatonStateIterator(0..self.final_states.len() + 1)
    }

    fn is_state_final(&self, state: AutomatonState) -> bool {
        state.0 == self.final_states.len()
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
            .zip(self.targets.iter().zip(self.activities.iter()))
            .enumerate()
            .map(|(transition, (source, (target, activity)))| {
                (transition, *source, *target, *activity)
            });

        //end transitions
        let end_transition = self.sources.len();
        let end_state = AutomatonState::of(self.final_states.len());
        let it2 = self
            .final_states
            .iter()
            .enumerate()
            .filter(|(_, x)| **x)
            .map(move |(state, _)| (end_transition, AutomatonState::of(state), end_state, None));

        Box::new(it1.chain(it2))
    }

    fn outgoing_transitions(&self, state: AutomatonState) -> Vec<TransitionIndex> {
        let mut result = vec![];

        //check the DFA for enabled transitions
        let (_, mut i) = self.binary_search(state, 0, AutomatonState::zero());
        while i < self.sources.len() && self.sources[i] == state {
            if self.final_states[i] {
                result.push(i);
            }
            i += 1;
        }

        //if the DFA can terminate, then add a termination silent transition
        if state.0 < self.final_states.len() && self.final_states[state] {
            result.push(self.sources.len())
        }

        result
    }

    fn transition_2_target(&self, transition: TransitionIndex) -> Option<AutomatonState> {
        if transition >= self.sources.len() {
            return Some(AutomatonState::of(self.final_states.len()));
        }

        Some(self.targets[transition])
    }

    fn transition_2_activity(&self, transition: TransitionIndex) -> Option<Activity> {
        if transition == self.sources.len() {
            None
        } else {
            self.activities[transition]
        }
    }

    fn is_transition_silent(&self, transition: TransitionIndex) -> bool {
        transition == self.sources.len()
    }
}

#[cfg(any(test, doctest, feature = "testactivities"))]
impl TestActivityKey for NondeterministicFiniteAutomaton {
    fn test_activity_key(&self) {
        self.activities.iter().for_each(|activity| {
            if let Some(a) = activity {
                self.activity_key().assert_activity_is_of_key(a)
            }
        });
    }
}

#[cfg(test)]
mod test {
    use ebi_activity_key::{HasActivityKey, TestActivityKey, TranslateActivityKey};

    use crate::{NondeterministicFiniteAutomaton, StochasticNondeterministicFiniteAutomaton};
    use std::fs;

    #[test]
    fn translate() {
        let fin = fs::read_to_string("testfiles/aa-ab-ba.nfa").unwrap();
        let mut log = fin.parse::<NondeterministicFiniteAutomaton>().unwrap();

        let fin2 = fs::read_to_string("testfiles/aa-ab-ba.snfa").unwrap();
        let mut model = fin2
            .parse::<StochasticNondeterministicFiniteAutomaton>()
            .unwrap();

        model.translate_using_activity_key(log.activity_key_mut());

        model.test_activity_key();
        log.test_activity_key();
    }
}
