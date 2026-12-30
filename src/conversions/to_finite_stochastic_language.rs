use crate::{
    ActivityKey, CompressedEventLog, CompressedEventLogXes, EventLogOcel, EventLogTraceAttributes,
    EventLogXes, IntoTraceIterator, NumberOfTraces,
    ebi_objects::{
        compressed_event_log_event_attributes::CompressedEventLogEventAttributes,
        compressed_event_log_trace_attributes::CompressedEventLogTraceAttributes,
        event_log::EventLog,
        event_log_csv::EventLogCsv,
        event_log_event_attributes::EventLogEventAttributes,
        event_log_python::EventLogPython,
        finite_stochastic_language::{FiniteStochasticLanguage, Map},
    },
};
use ebi_activity_key::HasActivityKey;
use ebi_bpmn::ebi_arithmetic::{Fraction, Recip, f};
use fnv::FnvBuildHasher;
use indexmap::{IndexMap, map::Entry};

impl From<EventLog> for FiniteStochasticLanguage {
    fn from(value: EventLog) -> Self {
        log::info!("create stochastic language");

        if value.number_of_traces() == 0 {
            return FiniteStochasticLanguage::empty();
        }

        let mut map = Self::new_hashmap();
        let trace_weight = f!((1, value.number_of_traces()));

        let EventLog {
            activity_key,
            traces,
            ..
        } = value;

        for trace in traces {
            match map.entry(trace) {
                Entry::Occupied(mut e) => {
                    *e.get_mut() += &trace_weight;
                }
                Entry::Vacant(e) => {
                    e.insert(trace_weight.clone());
                }
            }
        }

        Self::new_raw(map, activity_key)
    }
}

impl From<IndexMap<Vec<String>, Fraction, FnvBuildHasher>> for FiniteStochasticLanguage {
    /**
     * Normalises the distribution. Use new_raw to avoid normalisation.
     */
    fn from(mut value: IndexMap<Vec<String>, Fraction, FnvBuildHasher>) -> Self {
        Self::normalise_before(&mut value);
        let mut activity_key = ActivityKey::default();
        let a_traces = value
            .into_iter()
            .map(|(trace, probability)| (activity_key.process_trace(&trace), probability))
            .collect();
        Self {
            activity_key,
            traces: a_traces,
        }
    }
}

impl From<(ActivityKey, Map)> for FiniteStochasticLanguage {
    /**
     * Normalises the distribution. Use new_raw to avoid normalisation.
     */
    fn from(value: (ActivityKey, Map)) -> Self {
        let mut result = Self {
            activity_key: value.0,
            traces: value.1,
        };
        result.normalise();
        result
    }
}

macro_rules! from_via_log {
    ($t:ident) => {
        impl From<$t> for FiniteStochasticLanguage {
            fn from(value: $t) -> Self {
                let log: EventLog = value.into();
                log.into()
            }
        }
    };
}

from_via_log!(EventLogCsv);
from_via_log!(EventLogOcel);
from_via_log!(EventLogXes);
from_via_log!(EventLogPython);
from_via_log!(CompressedEventLog);
from_via_log!(CompressedEventLogXes);
from_via_log!(CompressedEventLogTraceAttributes);
from_via_log!(CompressedEventLogEventAttributes);
from_via_log!(EventLogTraceAttributes);
from_via_log!(EventLogEventAttributes);

impl From<&EventLogCsv> for FiniteStochasticLanguage {
    fn from(value: &EventLogCsv) -> Self {
        log::info!("create stochastic language");

        if value.number_of_traces() == 0 {
            return FiniteStochasticLanguage::empty();
        }

        let mut map = Self::new_hashmap();
        let trace_weight = Fraction::from(value.number_of_traces()).recip();

        for trace in value.iter_traces() {
            match map.entry(trace) {
                Entry::Occupied(mut e) => {
                    *e.get_mut() += &trace_weight;
                }
                Entry::Vacant(e) => {
                    e.insert(trace_weight.clone());
                }
            }
        }

        Self::new_raw(map, value.activity_key().clone())
    }
}
