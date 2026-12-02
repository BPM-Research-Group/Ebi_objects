use crate::{
    Activity, ActivityKey, ActivityKeyTranslator, AutomatonSemantics, AutomatonState,
    AutomatonStateIterator, EbiObject, Exportable, Graphable, HasActivityKey, Importable, Infoable,
    TranslateActivityKey,
    ebi_objects::{
        directly_follows_model::dfg_format_comparison, labelled_petri_net::TransitionIndex,
    },
    json,
    traits::{
        graphable,
        importable::{ImporterParameter, ImporterParameterValues, from_string},
    },
};
#[cfg(any(test, doctest, feature = "testactivities"))]
use ebi_activity_key::TestActivityKey;
use ebi_bpmn::ebi_arithmetic::anyhow::{Context, Result, anyhow};
use ebi_derive::ActivityKey;
use layout::topo::layout::VisualGraph;
use serde_json::Value;
use std::{
    cmp::Ordering,
    fmt::{Display, Formatter},
    io::BufRead,
};

#[derive(Debug, ActivityKey, Clone)]
pub struct DeterministicFiniteAutomaton {
    pub activity_key: ActivityKey,
    pub initial_state: Option<AutomatonState>,
    pub sources: Vec<AutomatonState>, //transition -> source of arc
    pub activities: Vec<Activity>,    //transition -> activity of arc (every transition is labelled)
    pub targets: Vec<AutomatonState>, //transition -> target of arc
    pub final_states: Vec<bool>,
}

impl Default for DeterministicFiniteAutomaton {
    /// Creates a new DFA with an initial state that is not an explicit final state. As this state is a deadlock, it is an implicit final state anyway, until an outgoing transition is added.
    fn default() -> Self {
        Self {
            activity_key: ActivityKey::default(),
            initial_state: Some(AutomatonState::zero()),
            sources: vec![],
            targets: vec![],
            activities: vec![],
            final_states: vec![false],
        }
    }
}

impl DeterministicFiniteAutomaton {
    /// Create a new DFA with the empty language.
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

    pub fn add_transition(
        &mut self,
        source: AutomatonState,
        activity: Activity,
        target: AutomatonState,
    ) -> Result<()> {
        self.ensure_states(source);
        self.ensure_states(target);

        let (found, from) = self.binary_search(source, self.activity_key.activity_to_id(activity));
        if found {
            //edge already present
            Err(anyhow!(
                "tried to insert an edge that would violate the determinism of the SDFA"
            ))
        } else {
            self.sources.insert(from, source);
            self.targets.insert(from, target);
            self.activities.insert(from, activity);

            Ok(())
        }
    }

    /**
     * Adds the probability to the transition. Returns the target state, which may be new.
     */
    pub fn take_or_add_transition(
        &mut self,
        source_state: AutomatonState,
        activity: Activity,
    ) -> AutomatonState {
        let (found, transition) =
            self.binary_search(source_state, self.activity_key.activity_to_id(activity));
        if found {
            self.targets[transition]
        } else {
            let target = self.add_state();
            self.sources.insert(transition, source_state);
            self.targets.insert(transition, target);
            self.activities.insert(transition, activity);
            target
        }
    }

    pub fn set_final_state(&mut self, state: AutomatonState, is_final: bool) {
        self.final_states[state] = is_final
    }

    pub fn add_state(&mut self) -> AutomatonState {
        let state = self.final_states.len();
        self.final_states.push(false);
        AutomatonState::of(state)
    }

    fn compare(
        source1: AutomatonState,
        activity1: usize,
        source2: AutomatonState,
        activity2: Activity,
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

    pub fn binary_search(&self, source: AutomatonState, activity: usize) -> (bool, usize) {
        if self.sources.is_empty() {
            return (false, 0);
        }

        let mut size = self.sources.len();
        let mut left = 0;
        let mut right = size;
        while left < right {
            let mid = left + size / 2;

            let cmp = Self::compare(source, activity, self.sources[mid], self.activities[mid]);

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

    pub fn set_activity_key(&mut self, activity_key: ActivityKey) {
        self.activity_key = activity_key
    }
}

impl TranslateActivityKey for DeterministicFiniteAutomaton {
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
            let activity = translator.translate_activity(old_activity);
            let (_, from) = self.binary_search(source, self.activity_key.activity_to_id(activity));

            self.sources.insert(from, source);
            self.targets.insert(from, target);
            self.activities.insert(from, activity);
        }
    }
}

impl Importable for DeterministicFiniteAutomaton {
    const FILE_FORMAT_SPECIFICATION_LATEX: &str = concat!("A deterministic finite automaton is a JSON structure with the top level being an object.
    This object contains the following key-value pairs:
    \\begin{itemize}
    \\item \\texttt{initialState} being the index of the initial state. This field is optional: if omitted, the DFA has an empty language.
    \\item \\texttt{finalStates} being a list of indices of the final states.
    A final state is not necessarily a deadlock state.
    \\item \\texttt{transitions} being a list of transitions. 
    Each transition is an object with \\texttt{from} being the source state index of the transition, \\texttt{to} being the target state index of the transition, and \\texttt{{label}} being the activity of the transition. 
    Silent transitions are not supported.
    The file format supports deadlocks and livelocks.
    \\end{itemize}
    For instance:
    \\lstinputlisting[language=json, style=boxed]{../testfiles/aa-ab-ba.dfa}", dfg_format_comparison!());

    const IMPORTER_PARAMETERS: &[ImporterParameter] = &[];

    fn import_as_object(
        reader: &mut dyn BufRead,
        parameter_values: &ImporterParameterValues,
    ) -> Result<EbiObject> {
        Ok(EbiObject::DeterministicFiniteAutomaton(Self::import(
            reader,
            parameter_values,
        )?))
    }

    fn import(reader: &mut dyn BufRead, _: &ImporterParameterValues) -> Result<Self>
    where
        Self: Sized,
    {
        let json: Value = serde_json::from_reader(reader)?;

        let mut result = DeterministicFiniteAutomaton::default();

        result.set_initial_state(AutomatonState::of_option(
            json::read_field_index(&json, "initialState").ok(),
        ));

        //read transitions
        let jtrans = json::read_field_list(&json, "transitions")
            .context("failed to read list of transitions")?;
        for jtransition in jtrans {
            let from = AutomatonState::of(
                json::read_field_index(jtransition, "from").context("could not read from")?,
            );
            let to = AutomatonState::of(
                json::read_field_index(jtransition, "to").context("could not read to")?,
            );
            let label =
                json::read_field_string(jtransition, "label").context("could not read label")?;
            let activity = result.activity_key.label_to_activity(label.as_str());

            result.ensure_states(from);
            result.ensure_states(to);

            result.add_transition(from, activity, to)?;
        }

        //read final states
        let jfinal_states = json::read_field_list(&json, "finalStates")
            .with_context(|| "failed to read list of final states")?;
        for jfinal_state in jfinal_states {
            let state = AutomatonState::of(
                json::read_index(jfinal_state).context("could not read final state")?,
            );

            result.ensure_states(state);

            result.final_states[state] = true;
        }

        Ok(result)
    }
}
from_string!(DeterministicFiniteAutomaton);

impl Exportable for DeterministicFiniteAutomaton {
    fn export_from_object(object: EbiObject, f: &mut dyn std::io::Write) -> Result<()> {
        match object {
            EbiObject::DeterministicFiniteAutomaton(dfa) => dfa.export(f),
            EbiObject::FiniteLanguage(lang) => Into::<Self>::into(lang).export(f),
            EbiObject::FiniteStochasticLanguage(slang) => Into::<Self>::into(slang).export(f),
            EbiObject::EventLog(log) => Into::<Self>::into(log).export(f),
            EbiObject::EventLogTraceAttributes(log) => Into::<Self>::into(log).export(f),
            EbiObject::EventLogXes(log) => Into::<Self>::into(log).export(f),
            EbiObject::EventLogCsv(log) => Into::<Self>::into(log).export(f),
            EbiObject::EventLogOcel(log) => Into::<Self>::into(log).export(f),
            EbiObject::StochasticDeterministicFiniteAutomaton(sdfa) => {
                Into::<Self>::into(sdfa).export(f)
            }
            EbiObject::StochasticNondeterministicFiniteAutomaton(snfa) => {
                Into::<Self>::into(snfa).export(f)
            }
            EbiObject::StochasticDirectlyFollowsModel(sdfm) => Into::<Self>::into(sdfm).export(f),
            EbiObject::StochasticProcessTree(sdfm) => Into::<Self>::into(sdfm).export(f),
            EbiObject::DirectlyFollowsModel(dfm) => Into::<Self>::into(dfm).export(f),
            EbiObject::DirectlyFollowsGraph(dfg) => Into::<Self>::into(dfg).export(f),
            _ => Err(anyhow!("Cannot export {} to DFA.", object.get_type())),
        }
    }

    fn export(&self, f: &mut dyn std::io::Write) -> Result<()> {
        Ok(write!(f, "{}", self)?)
    }
}

impl Infoable for DeterministicFiniteAutomaton {
    fn info(&self, f: &mut impl std::io::Write) -> Result<()> {
        writeln!(f, "Number of states\t{}", self.final_states.len())?;
        writeln!(f, "Number of transitions\t{}", self.sources.len())?;
        writeln!(f, "Number of activities\t{}", self.activity_key.len())?;

        writeln!(f)?;
        self.activity_key().info(f)?;

        Ok(write!(f, "")?)
    }
}

impl Display for DeterministicFiniteAutomaton {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        writeln!(f, "{{")?;
        if let Some(state) = self.initial_state {
            writeln!(f, "\"initialState\": {},", state)?;
        }
        writeln!(f, "\"transitions\": [")?;
        for pos in 0..self.sources.len() {
            write!(
                f,
                "{{\"from\":{},\"to\":{},\"label\":\"{}\"}}",
                self.sources[pos],
                self.targets[pos],
                self.activity_key.activity_to_label(&self.activities[pos])
            )?;
            if pos + 1 == self.sources.len() {
                writeln!(f)?;
            } else {
                writeln!(f, ",")?;
            }
        }
        writeln!(f, "], \"finalStates\": [")?;
        writeln!(
            f,
            "{}",
            self.final_states
                .iter()
                .enumerate()
                .filter_map(|(index, is)| if *is { Some(index.to_string()) } else { None })
                .collect::<Vec<_>>()
                .join(",")
        )?;
        writeln!(f, "]}}")?;
        Ok(())
    }
}

impl Graphable for DeterministicFiniteAutomaton {
    fn to_dot(&self) -> Result<layout::topo::layout::VisualGraph> {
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

        for pos in 0..self.sources.len() {
            let source = places[self.sources[pos]];
            let target = places[self.targets[pos]];
            let activity = self.activity_key.activity_to_label(&self.activities[pos]);

            graphable::create_edge(&mut graph, &source, &target, activity);
        }

        Ok(graph)
    }
}

/**
 * states.len() = final state
 * sources.len() = silent transition to final state
 */
impl AutomatonSemantics for DeterministicFiniteAutomaton {
    fn initial_state(&self) -> Option<AutomatonState> {
        self.initial_state
    }

    fn number_of_states(&self) -> usize {
        self.final_states.len() + 1
    }

    fn states(&self) -> AutomatonStateIterator {
        AutomatonStateIterator(0..self.number_of_states())
    }

    fn is_state_final(&self, state: AutomatonState) -> bool {
        state.0 >= self.final_states.len()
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
                (transition, *source, *target, Some(*activity))
            });

        //end transitions
        let end_transition = self.sources.len();
        let end_state = AutomatonState::of(self.final_states.len());
        let it2 = self
            .final_states
            .iter()
            .enumerate()
            .filter(|(_, is_final)| **is_final)
            .map(move |(state, _)| (end_transition, AutomatonState::of(state), end_state, None));

        Box::new(it1.chain(it2))
    }

    fn outgoing_transitions(&self, state: AutomatonState) -> Vec<TransitionIndex> {
        let mut result = vec![];

        //check the DFA for enabled transitions
        let (_, mut i) = self.binary_search(state, 0);
        while i < self.sources.len() && self.sources[i] == state {
            result.push(i);
            i += 1;
        }

        //if the DFA can terminate, then add a termination silent transition
        if state.0 < self.final_states.len() && self.final_states[state.0] {
            result.push(self.sources.len())
        }

        result
    }

    fn transition_2_target(&self, transition: TransitionIndex) -> Option<AutomatonState> {
        if transition == self.sources.len() {
            return Some(AutomatonState::of(self.final_states.len()));
        }

        Some(self.targets[transition])
    }

    fn transition_2_activity(&self, transition: TransitionIndex) -> Option<Activity> {
        if transition == self.sources.len() {
            None
        } else {
            Some(self.activities[transition])
        }
    }

    fn is_transition_silent(&self, transition: TransitionIndex) -> bool {
        transition == self.sources.len()
    }
}

#[cfg(any(test, doctest, feature = "testactivities"))]
impl TestActivityKey for DeterministicFiniteAutomaton {
    fn test_activity_key(&self) {
        self.activities
            .iter()
            .for_each(|activity| self.activity_key().assert_activity_is_of_key(activity));
    }
}

#[cfg(test)]
mod tests {
    use std::fs;

    use ebi_activity_key::{TestActivityKey, TranslateActivityKey};

    use super::DeterministicFiniteAutomaton;
    use crate::{FiniteLanguage, HasActivityKey};

    #[test]
    fn insert_wrong_edge() {
        let mut dfa = DeterministicFiniteAutomaton::default();
        let state = dfa.initial_state.unwrap();
        let activity = dfa.activity_key_mut().label_to_activity("a");

        assert!(dfa.add_transition(state, activity, state).is_ok());
        assert!(dfa.add_transition(state, activity, state).is_err());
    }

    #[test]
    fn translate() {
        let fin2 = fs::read_to_string("testfiles/bb.lang").unwrap();
        let mut lang = Box::new(fin2.parse::<FiniteLanguage>().unwrap());

        let fin1 = fs::read_to_string("testfiles/aa-ab-ba.dfa").unwrap();
        let mut dfa = fin1.parse::<DeterministicFiniteAutomaton>().unwrap();
        dfa.translate_using_activity_key(lang.activity_key_mut());

        dfa.test_activity_key();
        lang.test_activity_key();
    }
}
