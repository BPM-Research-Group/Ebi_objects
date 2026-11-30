use crate::{
    CompressedEventLog, CompressedEventLogTraceAttributes, CompressedEventLogXes,
    DeterministicFiniteAutomaton, DirectlyFollowsGraph, DirectlyFollowsModel, EventLog,
    EventLogCsv, EventLogEventAttributes, EventLogOcel, EventLogPython, EventLogTraceAttributes,
    EventLogXes, FiniteLanguage, FiniteStochasticLanguage, NondeterministicFiniteAutomaton,
    NumberOfTraces, PartiallyOrderedWorkflowLanguage, ProcessTree, ProcessTreeMarkupLanguage,
    StochasticDeterministicFiniteAutomaton, StochasticDirectlyFollowsModel,
    StochasticNondeterministicFiniteAutomaton, StochasticProcessTree,
};
use ebi_bpmn::ebi_arithmetic::{Signed, Zero};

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
