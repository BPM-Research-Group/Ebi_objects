use crate::{
    Activity, ActivityKey, EbiObject, Exportable, HasActivityKey, Importable, Infoable,
    IntoTraceIterator, NumberOfTraces, TranslateActivityKey,
    ebi_objects::event_log::{log_infoable_startend, log_infoable_stats},
    iterators::{parallel_trace_iterator::ParallelTraceIterator, trace_iterator::TraceIterator},
    traits::{
        importable::{
            ImporterParameter, ImporterParameterValue, ImporterParameterValues, from_string,
        },
        start_end_activities::StartEndActivities,
    },
};
#[cfg(any(test, doctest, feature = "testactivities"))]
use ebi_activity_key::TestActivityKey;
use ebi_bpmn::ebi_arithmetic::anyhow::{Context, Result, anyhow};
use ebi_bpmn::ebi_arithmetic::{Fraction, One};
use ebi_derive::ActivityKey;
use intmap::IntMap;
use process_mining::{
    EventLog,
    core::event_data::case_centric::{
        Event, EventLogClassifier, Trace,
        xes::{XESImportOptions, export_xes_event_log, stream_xes_bufread},
    },
};
use std::{
    fmt,
    io::{BufRead, Write},
};

pub const XES_DEFAULT_PARAMETER_ACTIVITY: &str = "concept:name";
pub const XES_DEFAULT_PARAMETER_TIMESTAMP_ATTRIBUTE: &str = "time:timestamp";
pub const XES_DEFAULT_PARAMETER_RESOURCE_ATTRIBUTE: &str = "org:resource";

pub const XES_IMPORTER_PARAMETER_ACTIVITY: ImporterParameter = ImporterParameter::String {
    name: "xes_event_classifier",
    short_name: "xec",
    explanation: "The attribute that defines, for each event, what its activity is.",
    allowed_values: None,
    default_value: XES_DEFAULT_PARAMETER_ACTIVITY,
};

pub const XES_IMPORTER_PARAMETER_RESOURCE: ImporterParameter = ImporterParameter::String {
    name: "xes_resource",
    short_name: "xr",
    explanation: "The attribute that defines, for each event, what its resource is.",
    allowed_values: None,
    default_value: XES_DEFAULT_PARAMETER_RESOURCE_ATTRIBUTE,
};

pub const XES_IMPORTER_PARAMETER_TIME: ImporterParameter = ImporterParameter::String {
    name: "xes_time",
    short_name: "xt",
    explanation: "The attribute that defines, for each event, what its timestamp is.",
    allowed_values: None,
    default_value: XES_DEFAULT_PARAMETER_TIMESTAMP_ATTRIBUTE,
};

#[derive(ActivityKey, Clone)]
pub struct EventLogXes {
    pub(crate) classifier: EventLogClassifier,
    pub(crate) activity_key: ActivityKey,
    pub rust4pm_log: process_mining::EventLog,
    pub time_attribute: String,
    pub resource_attribute: String,
}

impl EventLogXes {
    pub const XES_IMPORTER_PARAMETER_EVENTS: &[ImporterParameter] = &[
        XES_IMPORTER_PARAMETER_ACTIVITY,
        XES_IMPORTER_PARAMETER_RESOURCE,
        XES_IMPORTER_PARAMETER_TIME,
    ];

    pub fn event_classifier(&self) -> &EventLogClassifier {
        &self.classifier
    }

    pub fn create_activity_key(&mut self) {
        self.rust4pm_log.traces.iter().for_each(|trace| {
            trace.events.iter().for_each(|event| {
                self.activity_key
                    .label_to_activity(&self.classifier.get_class_identity(event));
            })
        });
    }

    pub fn retain_traces_mut<F>(&mut self, f: &mut F)
    where
        F: FnMut(&Trace) -> bool,
    {
        //get our hands free to change the traces without cloning
        let mut rust4pm_traces = vec![];
        std::mem::swap(&mut self.rust4pm_log.traces, &mut rust4pm_traces);

        rust4pm_traces = rust4pm_traces
            .into_iter()
            .filter_map(|mut rust4pm_trace| {
                if f(&mut rust4pm_trace) {
                    Some(rust4pm_trace)
                } else {
                    None
                }
            })
            .collect();

        //swap the the traces back
        std::mem::swap(&mut self.rust4pm_log.traces, &mut rust4pm_traces);
    }

    #[allow(clippy::type_complexity)]
    pub fn retain_traces<'a>(&'a mut self, f: Box<dyn Fn(&Vec<Activity>) -> bool + 'static>) {
        let mut activity_key = self.activity_key().clone();

        let event_classifier = self.event_classifier().clone();

        self.rust4pm_log.traces.retain(|trace| {
            let mut result = Vec::with_capacity(trace.events.len());

            for event in trace.events.iter() {
                let activity =
                    activity_key.label_to_activity(&event_classifier.get_class_identity(event));

                result.push(activity);
            }

            f(&result)
        });
    }

    pub fn get_event(&self, trace_index: usize, event_index: usize) -> Option<&Event> {
        self.rust4pm_log
            .traces
            .get(trace_index)?
            .events
            .get(event_index)
    }
}

impl TranslateActivityKey for EventLogXes {
    fn translate_using_activity_key(&mut self, to_activity_key: &mut ActivityKey) {
        std::mem::swap(&mut self.activity_key, to_activity_key);
        self.create_activity_key();
        let mut cloned = self.activity_key.clone();
        std::mem::swap(to_activity_key, &mut cloned);
    }
}

impl Importable for EventLogXes {
    const FILE_FORMAT_SPECIFICATION_LATEX: &str =
        "An event log file follows the IEEE XES format~\\cite{DBLP:journals/cim/AcamporaVSAGV17}. 
Parsing is performed by the Rust4PM crate~\\cite{DBLP:conf/bpm/KustersA24}.
For instance:
    \\lstinputlisting[language=xml, style=boxed]{../testfiles/a-b.xes}";

    const IMPORTER_PARAMETERS: &[ImporterParameter] = &[XES_IMPORTER_PARAMETER_ACTIVITY];

    fn import_as_object(
        reader: &mut dyn BufRead,
        parameter_values: &ImporterParameterValues,
    ) -> Result<EbiObject> {
        Ok(EbiObject::EventLogXes(Self::import(
            reader,
            parameter_values,
        )?))
    }

    fn import(reader: &mut dyn BufRead, parameter_values: &ImporterParameterValues) -> Result<Self>
    where
        Self: Sized,
    {
        let import_options = XESImportOptions {
            verbose: false,
            ..Default::default()
        };
        let (mut stream, log_data) = match stream_xes_bufread(reader, false, import_options) {
            Ok(l) => l,
            Err(e) => return Err(anyhow!("{}", e)),
        };
        let traces = stream.collect::<Vec<_>>();
        if traces.is_empty() && log_data.xes_version.is_none() {
            return Err(anyhow!(
                "If an XES log has no traces, it must have a xes.version attribute on its log tag, in order to distinguish it from Ocel."
            ));
        }
        let log = EventLog::from_traces_and_log_data(traces, log_data);

        //create the classifier
        let key = parameter_values
            .get(&XES_IMPORTER_PARAMETER_ACTIVITY)
            .ok_or_else(|| anyhow!("expected parameter not found"))?;
        let classifier = EventLogClassifier {
            name: key.0.as_string()?.clone(),
            keys: vec![key.0.as_string()?.clone()],
        };

        let resource = parameter_values
            .get(&XES_IMPORTER_PARAMETER_RESOURCE)
            .unwrap_or(&(
                ImporterParameterValue::String(
                    XES_DEFAULT_PARAMETER_RESOURCE_ATTRIBUTE.to_string(),
                ),
                false,
            ))
            .0
            .as_string()?;
        let time = parameter_values
            .get(&XES_IMPORTER_PARAMETER_TIME)
            .unwrap_or(&(
                ImporterParameterValue::String(
                    XES_DEFAULT_PARAMETER_TIMESTAMP_ATTRIBUTE.to_string(),
                ),
                false,
            ))
            .0
            .as_string()?;

        Ok((log, classifier, resource, time).into())
    }
}
from_string!(EventLogXes);

impl Exportable for EventLogXes {
    fn export_from_object(object: EbiObject, f: &mut dyn Write) -> Result<()> {
        match object {
            EbiObject::EventLog(log) => log.export(f),
            EbiObject::EventLogXes(log) => log.export(f),
            EbiObject::EventLogPython(log) => log.export(f),
            EbiObject::EventLogCsv(log) => {
                let xes: EventLogXes = log
                    .try_into()
                    .with_context(|| anyhow!("Cannot transform csv to xes."))?;
                xes.export(f)
            }
            _ => Err(anyhow!("Cannot export as xes event log.")),
        }
    }

    fn export(&self, f: &mut dyn std::io::Write) -> Result<()> {
        export_xes_event_log(f, &self.rust4pm_log)?;
        Ok(())
    }
}

impl fmt::Display for EventLogXes {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "event log with {} traces", self.number_of_traces())
    }
}

impl Infoable for EventLogXes {
    fn info(&self, f: &mut impl std::io::Write) -> Result<()> {
        let lengths = self.rust4pm_log.traces.iter().map(|t| t.events.len());
        log_infoable_stats!(f, self, lengths);

        writeln!(f)?;
        self.activity_key().info(f)?;

        log_infoable_startend!(f, self);

        Ok(writeln!(f)?)
    }
}

impl NumberOfTraces for EventLogXes {
    fn number_of_traces(&self) -> usize {
        self.rust4pm_log.traces.len()
    }

    fn number_of_events(&self) -> usize {
        self.rust4pm_log.traces.iter().map(|t| t.events.len()).sum()
    }
}

impl StartEndActivities for EventLogXes {
    fn start_activities(&self) -> intmap::IntMap<Activity, Fraction> {
        let mut result = IntMap::new();
        for trace in self.rust4pm_log.traces.iter() {
            if let Some(event) = trace.events.first() {
                let activity_label = self.event_classifier().get_class_identity(event);
                let activity = self.activity_key.try_label_to_activity(&activity_label);
                if let Some(activity) = activity {
                    match result.entry(activity) {
                        intmap::Entry::Occupied(mut occupied_entry) => {
                            *occupied_entry.get_mut() += 1
                        }
                        intmap::Entry::Vacant(vacant_entry) => {
                            vacant_entry.insert(Fraction::one());
                        }
                    }
                }
            }
        }
        result
    }

    fn end_activities(&self) -> intmap::IntMap<Activity, Fraction> {
        let mut result = IntMap::new();
        for trace in self.rust4pm_log.traces.iter() {
            if let Some(event) = trace.events.iter().last() {
                let activity_label = self.event_classifier().get_class_identity(event);
                let activity = self.activity_key.try_label_to_activity(&activity_label);
                if let Some(activity) = activity {
                    match result.entry(activity) {
                        intmap::Entry::Occupied(mut occupied_entry) => {
                            *occupied_entry.get_mut() += 1
                        }
                        intmap::Entry::Vacant(vacant_entry) => {
                            vacant_entry.insert(Fraction::one());
                        }
                    }
                }
            }
        }
        result
    }
}

impl IntoTraceIterator for EventLogXes {
    fn iter_traces(&'_ self) -> TraceIterator<'_> {
        TraceIterator::Xes(self.into())
    }

    fn par_iter_traces(&self) -> ParallelTraceIterator<'_> {
        self.into()
    }
}

#[cfg(any(test, doctest, feature = "testactivities"))]
impl TestActivityKey for EventLogXes {
    fn test_activity_key(&self) {
        //no activities are stored
    }
}

#[cfg(test)]
mod test {
    use crate::{EventLogXes, ProcessTreeMarkupLanguage};
    use ebi_activity_key::{HasActivityKey, TestActivityKey, TranslateActivityKey};
    use std::fs;

    #[test]
    fn translate() {
        let fin = fs::read_to_string("testfiles/a-b.xes").unwrap();
        let mut model1 = fin.parse::<EventLogXes>().unwrap();

        let fin2 = fs::read_to_string("testfiles/aa-ab-ba.ptml").unwrap();
        let mut model2 = fin2.parse::<ProcessTreeMarkupLanguage>().unwrap();

        model1.translate_using_activity_key(model2.activity_key_mut());

        model2.test_activity_key();
        model1.test_activity_key();
    }
}
