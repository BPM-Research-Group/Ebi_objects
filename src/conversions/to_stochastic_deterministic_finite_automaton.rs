use crate::{
    AutomatonState, CompressedEventLog, CompressedEventLogXes, DirectlyFollowsGraph, EventLogCsv,
    EventLogOcel, EventLogTraceAttributes, EventLogXes, HasActivityKey, NumberOfTraces,
    ebi_objects::{
        compressed_event_log_trace_attributes::CompressedEventLogTraceAttributes,
        event_log::EventLog, event_log_python::EventLogPython,
        finite_stochastic_language::FiniteStochasticLanguage,
        stochastic_deterministic_finite_automaton::StochasticDeterministicFiniteAutomaton,
    },
    traits::trace_iterators::{IntoRefTraceIterator, IntoTraceIterator},
};
use ebi_bpmn::ebi_arithmetic::{Fraction, One, Signed, Zero};
use fnv::FnvBuildHasher;
use std::collections::{HashMap, hash_map::Entry};

impl From<FiniteStochasticLanguage> for StochasticDeterministicFiniteAutomaton {
    fn from(value: FiniteStochasticLanguage) -> Self {
        log::info!("convert finite stochastic language to SDFA");

        let mut result = StochasticDeterministicFiniteAutomaton::default();
        if value.number_of_traces().is_zero() {
            result.set_initial_state(None);
        } else {
            let mut final_states = HashMap::<_, _, FnvBuildHasher>::default();
            result.activity_key = value.activity_key.clone();

            //create automaton
            for (trace, probability) in &value.traces {
                let mut state = result.initial_state.unwrap();
                for activity in trace {
                    state = result.take_or_add_transition(state, *activity, probability.clone());
                }

                match final_states.entry(state) {
                    Entry::Occupied(mut e) => *e.get_mut() += probability,
                    Entry::Vacant(e) => {
                        e.insert(probability.clone());
                    }
                }
            }

            //count
            let mut sums = final_states;
            for (source, _, _, probability) in &result {
                match sums.entry(*source) {
                    Entry::Occupied(mut e) => *e.get_mut() += probability,
                    Entry::Vacant(e) => {
                        e.insert(probability.clone());
                    }
                }
            }

            //normalise
            result.scale_outgoing_probabilities(sums);
        }
        result
    }
}

impl From<DirectlyFollowsGraph> for StochasticDeterministicFiniteAutomaton {
    fn from(value: DirectlyFollowsGraph) -> Self {
        let (
            activity_key,
            state_2_activity,
            activity_2_state,
            empty_traces_weight,
            sources,
            targets,
            weights,
            start_states,
            end_states,
        ) = value.take();

        let mut result = Self::new_with_activity_key(activity_key);
        let initial_state = 0;

        //add states
        for _ in activity_2_state.keys() {
            result.add_state(); //we do not keep a map, as we can predict the numbers: 0 = initial state, 1..=n = activity states, n+1 = final state.
        }

        //start activities
        {
            let mut sum_of_start_activities = start_states.iter().map(|(_, f)| f).sum::<Fraction>();
            sum_of_start_activities += &empty_traces_weight;
            for (node, weight) in &start_states {
                let activity = state_2_activity[node.0];
                result
                    .add_transition(
                        AutomatonState::of(initial_state),
                        activity,
                        AutomatonState::of(result.activity_key().activity_to_id(activity) + 1),
                        weight / &sum_of_start_activities,
                    )
                    .unwrap(); //by construction, outgoing probability cannot become lower than 0
            }

            //emptytraces are implied
        }

        //edges
        {
            for activity in activity_2_state.keys() {
                if let Some(node) = activity_2_state.get(activity) {
                    //gather the outgoing sum
                    let mut sum = Fraction::zero();
                    {
                        let (_, mut i) = DirectlyFollowsGraph::binary_search_external(
                            *node,
                            AutomatonState::zero(),
                            &sources,
                            &targets,
                        );
                        while i < sources.len() && &sources[i] == node {
                            if weights[i].is_positive() {
                                sum += &weights[i];
                            }
                            i += 1;
                        }

                        if let Some(w) = end_states.get(*node)
                            && w.is_positive()
                        {
                            sum += w;
                        }
                    }

                    // add the edges
                    let (_, mut i) = DirectlyFollowsGraph::binary_search_external(
                        *node,
                        AutomatonState::zero(),
                        &sources,
                        &targets,
                    );
                    while i < sources.len() && &sources[i] == node {
                        if weights[i].is_positive() {
                            result
                                .add_transition(
                                    AutomatonState::of(
                                        result.activity_key().activity_to_id(activity) + 1,
                                    ),
                                    state_2_activity[targets[i].0],
                                    AutomatonState::of(
                                        result
                                            .activity_key()
                                            .activity_to_id(state_2_activity[targets[i].0])
                                            + 1,
                                    ),
                                    &weights[i] / &sum,
                                )
                                .unwrap(); //by construction, remaining outgoing probability cannot become negative
                        }
                        i += 1;
                    }

                    // termination is implied
                }
            }
        }

        result
    }
}

macro_rules! log {
    ($t: ident, $u: ident) => {
        impl From<$t> for StochasticDeterministicFiniteAutomaton {
            fn from(value: $t) -> Self {
                log::info!("convert event log to SDFA");

                let mut result = StochasticDeterministicFiniteAutomaton::default();
                result.activity_key = value.activity_key().clone();

                if value.number_of_traces().is_zero() {
                    result.set_initial_state(None);
                } else {
                    let mut final_states = HashMap::<_, _, FnvBuildHasher>::default();

                    //create automaton
                    for trace in $u::iter_traces(&value) {
                        let mut state = result.initial_state.unwrap();

                        for activity in trace {
                            state = result.take_or_add_transition(
                                state,
                                activity.clone(),
                                Fraction::one(),
                            );
                        }

                        match final_states.entry(state) {
                            std::collections::hash_map::Entry::Occupied(mut e) => {
                                *e.get_mut() += Fraction::one()
                            }
                            std::collections::hash_map::Entry::Vacant(e) => {
                                e.insert(Fraction::one());
                            }
                        }
                    }

                    //count
                    let mut sums = final_states;
                    for (source, _, _, probability) in &result {
                        match sums.entry(*source) {
                            std::collections::hash_map::Entry::Occupied(mut e) => {
                                *e.get_mut() += probability
                            }
                            std::collections::hash_map::Entry::Vacant(e) => {
                                e.insert(probability.clone());
                            }
                        }
                    }

                    //normalise
                    result.scale_outgoing_probabilities(sums);
                }

                result
            }
        }
    };
}

macro_rules! from_via_log {
    ($t:ident) => {
        impl From<$t> for StochasticDeterministicFiniteAutomaton {
            fn from(value: $t) -> Self {
                EventLog::from(value).into()
            }
        }
    };
}

log!(EventLog, IntoRefTraceIterator);
log!(EventLogTraceAttributes, IntoRefTraceIterator);
log!(EventLogXes, IntoTraceIterator);
log!(EventLogCsv, IntoTraceIterator);
from_via_log!(EventLogOcel);
from_via_log!(EventLogPython);
from_via_log!(CompressedEventLogXes);
from_via_log!(CompressedEventLog);
from_via_log!(CompressedEventLogTraceAttributes);

#[cfg(test)]
mod tests {
    use crate::{
        DirectlyFollowsGraph, FiniteStochasticLanguage, HasActivityKey, NumberOfTraces,
        StochasticDeterministicFiniteAutomaton, a,
    };
    use ebi_bpmn::ebi_arithmetic::{Fraction, Zero, f0};
    use std::fs;

    #[test]
    fn slang_minprob_zero_through_sdfa() {
        let fin = fs::read_to_string("testfiles/aa-ab-ba.slang").unwrap();
        let slang = fin.parse::<FiniteStochasticLanguage>().unwrap();
        assert_eq!(slang.number_of_traces(), 3);
        let sdfa: StochasticDeterministicFiniteAutomaton = slang.into();
        assert_eq!(sdfa.terminating_probabilities.len(), 6);
        assert_eq!(sdfa.sources.len(), 5);
    }

    #[test]
    fn dfg_to_sdfa() {
        let fin1 = fs::read_to_string("testfiles/aa-ab-ba.dfg").unwrap();
        let mut dfg: DirectlyFollowsGraph = fin1.parse::<DirectlyFollowsGraph>().unwrap();

        let a = dfg.activity_key_mut().label_to_activity("a");
        let b = dfg.activity_key_mut().label_to_activity("b");
        assert_eq!(dfg.start_activity_weight(a), Some(&Fraction::from((2, 5))));
        assert_eq!(dfg.start_activity_weight(b), Some(&Fraction::from((3, 5))));

        let snfa: StochasticDeterministicFiniteAutomaton = dfg.into();
        assert_eq!(snfa.terminating_probabilities.len(), 3);
        assert_eq!(snfa.sources.len(), 5);
        assert_eq!(snfa.sources, [a!(0), a!(0), a!(1), a!(1), a!(2)]);
        assert_eq!(snfa.targets, [a!(1), a!(2), a!(1), a!(2), a!(1)]);
        assert_eq!(
            snfa.probabilities,
            [
                Fraction::from((2, 5)),
                Fraction::from((3, 5)),
                Fraction::from((1, 6)),
                Fraction::from((1, 6)),
                Fraction::from((3, 4))
            ]
        );
        assert_eq!(
            snfa.terminating_probabilities,
            [f0!(), Fraction::from((2, 3)), Fraction::from((1, 4))]
        );
    }

    #[test]
    fn log_to_sdfa() {
        let fin1 = fs::read_to_string("testfiles/acb-abc-ad-aded-adeded-adededed.slang").unwrap();
        let slang = fin1.parse::<FiniteStochasticLanguage>().unwrap();

        let sdfa = StochasticDeterministicFiniteAutomaton::from(slang);

        assert!(
            sdfa.terminating_probabilities
                .contains(&Fraction::from((8, 15)))
        );
        assert!(
            sdfa.terminating_probabilities
                .contains(&Fraction::from((2, 3)))
        );
        assert!(
            sdfa.terminating_probabilities
                .contains(&Fraction::from((4, 7)))
        );
    }
}
