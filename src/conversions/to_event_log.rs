use crate::{
    Activity, ActivityKey, CompressedEventLogXes, EventLogTraceAttributes, EventLogXes,
    IntoTraceIterator,
    ebi_objects::{
        compressed_event_log::CompressedEventLog,
        compressed_event_log_event_attributes::CompressedEventLogEventAttributes,
        compressed_event_log_trace_attributes::CompressedEventLogTraceAttributes,
        event_log::EventLog, event_log_csv::EventLogCsv,
        event_log_event_attributes::EventLogEventAttributes, event_log_ocel::EventLogOcel,
        event_log_python::EventLogPython,
    },
};
use ebi_activity_key::HasActivityKey;
use process_mining::{OCEL, core::event_data::case_centric::EventLogClassifier};
use std::collections::HashMap;

impl From<CompressedEventLog> for EventLog {
    fn from(value: CompressedEventLog) -> Self {
        log::info!("Convert compressed event log into event log.");
        value.log
    }
}

impl From<CompressedEventLogTraceAttributes> for EventLog {
    fn from(value: CompressedEventLogTraceAttributes) -> Self {
        log::info!("Convert compressed event log with trace attributes into event log.");
        value.log.into()
    }
}

impl From<CompressedEventLogEventAttributes> for EventLog {
    fn from(value: CompressedEventLogEventAttributes) -> Self {
        log::info!("Convert compressed event log with trace attributes into event log.");
        value.log.into()
    }
}

impl From<EventLogTraceAttributes> for EventLog {
    fn from(value: EventLogTraceAttributes) -> Self {
        Self {
            activity_key: value.activity_key,
            traces: value.traces.into_iter().map(|(trace, _)| trace).collect(),
        }
    }
}

impl From<EventLogXes> for EventLog {
    fn from(value: EventLogXes) -> Self {
        log::info!("Convert XES event log into event log.");
        let traces = value.iter_traces().collect();
        Self {
            activity_key: value.activity_key,
            traces,
        }
    }
}

impl From<EventLogOcel> for EventLog {
    fn from(value: EventLogOcel) -> Self {
        log::info!("Convert OCEL event log into event log.");
        let EventLogOcel {
            mut activity_key,
            rust4pm_log,
            case_object_type: object_type,
            ..
        } = value;
        let OCEL {
            event_types: _,
            object_types: _,
            events,
            objects,
        } = rust4pm_log;

        //gather list of objects and create empty traces
        let mut object_id2trace = EventLogOcel::get_relevant_objects(&objects, &object_type)
            .into_iter()
            .map(|object_id| (object_id, vec![]))
            .collect::<HashMap<_, _>>();

        //gather traces
        for event in events {
            for relation in event.relationships {
                if let Some(trace) = object_id2trace.get_mut(&relation.object_id) {
                    trace.push(activity_key.label_to_activity(&event.event_type));
                }
            }
        }

        Self {
            activity_key,
            traces: object_id2trace.into_values().collect(),
        }
    }
}

impl From<EventLogPython> for EventLog {
    fn from(value: EventLogPython) -> Self {
        value.log.into()
    }
}

impl From<CompressedEventLogXes> for EventLog {
    fn from(value: CompressedEventLogXes) -> Self {
        value.log.into()
    }
}

impl From<EventLogCsv> for EventLog {
    fn from(value: EventLogCsv) -> Self {
        let traces = value.iter_traces().collect();
        Self {
            activity_key: value.activity_key,
            traces,
        }
    }
}

impl From<&EventLogCsv> for EventLog {
    fn from(value: &EventLogCsv) -> Self {
        let traces = value.iter_traces().collect();
        Self {
            activity_key: value.activity_key().clone(),
            traces,
        }
    }
}

impl From<EventLogEventAttributes> for EventLog {
    fn from(value: EventLogEventAttributes) -> Self {
        Self {
            activity_key: value.activity_key,
            traces: value.traces.into_iter().map(|(trace, _)| trace).collect(),
        }
    }
}

impl From<(process_mining::EventLog, EventLogClassifier)> for EventLog {
    fn from(value: (process_mining::EventLog, EventLogClassifier)) -> Self {
        let mut result = Self {
            activity_key: ActivityKey::default(),
            traces: vec![],
        };

        let (rust4pm_log, classifier) = value;

        for trace_index in 0..rust4pm_log.traces.len() {
            result.traces.push(
                rust4pm_log.traces[trace_index]
                    .events
                    .iter()
                    .map(|event| {
                        result
                            .activity_key
                            .label_to_activity(&classifier.get_class_identity(event))
                    })
                    .collect::<Vec<Activity>>(),
            );
        }

        result
    }
}

/// Creates a trace from &str literals.
///
/// For instance:
/// ```
/// # #[macro_use] extern crate ebi_objects;
/// let trace: Vec<&str> = trace!("a", "b");
/// ```
#[macro_export]
macro_rules! trace {
    ($($opt:expr),*) => {{
        let mut result:Vec<&str> = vec![];
        $(
            result.push($opt);
        )*
        result
    }};
}
pub use trace;

/// Creates an event log.
///
/// For instance:
/// ```
/// # #[macro_use] extern crate ebi_objects;
/// use ebi_objects::EventLog;
/// let log: EventLog = event_log!(trace!("a", "b"), trace!("b"));
/// ```
#[macro_export]
macro_rules! event_log {
    ($($opt:expr),*) => {{
        let mut result = $crate::EventLog{activity_key: $crate::ActivityKey::default(), traces: vec![]};
        $(
            let trace = result.activity_key.process_trace_ref(&$opt);
            result.traces.push(trace);
        )*
        result
    }};
}
