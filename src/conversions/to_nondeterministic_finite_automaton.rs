use std::collections::{HashMap, VecDeque};

use crate::{
    CompressedEventLog, CompressedEventLogTraceAttributes, CompressedEventLogXes,
    DeterministicFiniteAutomaton, DirectlyFollowsGraph, DirectlyFollowsModel, EventLog,
    EventLogCsv, EventLogEventAttributes, EventLogOcel, EventLogPython, EventLogTraceAttributes,
    EventLogXes, FiniteLanguage, FiniteStochasticLanguage,
    FiniteStochasticPartiallyOrderedLanguage, NondeterministicFiniteAutomaton, NumberOfTraces,
    PartiallyOrderedWorkflowLanguage, ProcessTree, ProcessTreeMarkupLanguage,
    StochasticDeterministicFiniteAutomaton, StochasticDirectlyFollowsModel,
    StochasticNondeterministicFiniteAutomaton, StochasticProcessTree,
    ebi_objects::finite_stochastic_partially_ordered_language,
};
use ebi_activity_key::{ActivityKeyTranslator, HasActivityKey};
use ebi_bpmn::ebi_arithmetic::{Signed, Zero};
use fnv::FnvBuildHasher;

impl From<FiniteLanguage> for NondeterministicFiniteAutomaton {
    fn from(value: FiniteLanguage) -> Self {
        log::info!("convert finite stochastic language to SNFA");

        let mut result = Self::new_with_activity_key(value.activity_key.clone());
        if value.number_of_traces().is_zero() {
            result.initial_state = None;
        } else {
            //create automaton
            for trace in &value.traces {
                let mut state = result.initial_state.unwrap();
                for activity in trace {
                    state = result.take_or_add_transition(state, Some(*activity));
                }

                result.set_final_state(state, true);
            }
        }
        result
    }
}

macro_rules! from_via_lang {
    ($t:ident) => {
        impl From<$t> for NondeterministicFiniteAutomaton {
            fn from(value: $t) -> Self {
                FiniteLanguage::from(value).into()
            }
        }
    };
}

from_via_lang!(FiniteStochasticLanguage);
from_via_lang!(EventLog);
from_via_lang!(EventLogTraceAttributes);
from_via_lang!(EventLogEventAttributes);
from_via_lang!(EventLogXes);
from_via_lang!(EventLogCsv);
from_via_lang!(EventLogOcel);
from_via_lang!(EventLogPython);
from_via_lang!(CompressedEventLogXes);
from_via_lang!(CompressedEventLog);
from_via_lang!(CompressedEventLogTraceAttributes);

impl From<StochasticNondeterministicFiniteAutomaton> for NondeterministicFiniteAutomaton {
    fn from(value: StochasticNondeterministicFiniteAutomaton) -> Self {
        let StochasticNondeterministicFiniteAutomaton {
            activities,
            activity_key,
            initial_state,
            sources,
            targets,
            termination_probabilities,
            ..
        } = value;
        Self {
            activity_key,
            initial_state,
            sources,
            targets,
            activities,
            final_states: termination_probabilities
                .into_iter()
                .map(|f| f.is_positive())
                .collect(),
        }
    }
}

impl From<DeterministicFiniteAutomaton> for NondeterministicFiniteAutomaton {
    fn from(value: DeterministicFiniteAutomaton) -> Self {
        let DeterministicFiniteAutomaton {
            activities,
            activity_key,
            initial_state,
            sources,
            targets,
            final_states,
        } = value;

        Self {
            activity_key,
            initial_state,
            sources,
            targets,
            activities: activities.into_iter().map(Some).collect(),
            final_states,
        }
    }
}

macro_rules! from_via_dfa {
    ($t:ty) => {
        impl From<$t> for NondeterministicFiniteAutomaton {
            fn from(value: $t) -> Self {
                DeterministicFiniteAutomaton::from(value).into()
            }
        }
    };
}
from_via_dfa!(StochasticDeterministicFiniteAutomaton);
from_via_dfa!(DirectlyFollowsGraph);
from_via_dfa!(DirectlyFollowsModel);
from_via_dfa!(StochasticDirectlyFollowsModel);
from_via_dfa!(ProcessTree);
from_via_dfa!(StochasticProcessTree);
from_via_dfa!(ProcessTreeMarkupLanguage);
from_via_dfa!(PartiallyOrderedWorkflowLanguage);

impl From<FiniteStochasticPartiallyOrderedLanguage> for NondeterministicFiniteAutomaton {
    fn from(spolang: FiniteStochasticPartiallyOrderedLanguage) -> Self {
        log::info!("convert spolang to DFA");

        let initial_marking = if let Some(marking) =
            finite_stochastic_partially_ordered_language::semantics::get_initial_state(&spolang)
        {
            marking
        } else {
            //empty language
            return Self::new_empty();
        };

        let mut result = NondeterministicFiniteAutomaton::default();
        let translator =
            ActivityKeyTranslator::new(spolang.activity_key(), result.activity_key_mut());

        let mut marking2node = HashMap::<_, _, FnvBuildHasher>::default();

        //initial state
        let source_node = result.initial_state.unwrap(); //exists by contract of new()
        marking2node.insert(initial_marking.clone(), source_node);

        let mut queue = VecDeque::new();
        queue.push_back(initial_marking);

        while let Some(marking) = queue.pop_front() {
            let node = marking2node[&marking];

            for transition in
                finite_stochastic_partially_ordered_language::semantics::get_enabled_transitions(
                    &spolang, &marking,
                )
            {
                let mut target_marking = marking.clone();
                finite_stochastic_partially_ordered_language::semantics::execute_transition(
                    &spolang,
                    &mut target_marking,
                    transition,
                )
                .unwrap(); //by construction, transition is enabled

                //get the target node
                let target_node = marking2node
                    .entry(target_marking.clone())
                    .or_insert_with(|| {
                        queue.push_back(target_marking.clone());
                        result.add_state()
                    });

                //add the transition
                let activity = finite_stochastic_partially_ordered_language::semantics::get_transition_activity(
                        &spolang, transition, &marking,
                    ).map(|a| translator.translate_activity(a));
                {
                    result.add_transition(node, activity, *target_node).unwrap();
                }
            }
        }

        result
    }
}
