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
use fnv::FnvBuildHasher;
use intmap::IntMap;
use process_mining::{
    Importable as I, OCEL,
    core::{
        event_data::object_centric::{OCELObject, OCELType, ocel_xml::export_ocel_xml},
        process_models::ocpt::ObjectType,
    },
};
use std::{
    collections::{HashMap, HashSet},
    fmt::Display,
    io::BufRead,
};

pub const OCEL_DEFAULT_CASE_OBJECT_TYPE: &str = "0";
pub const OCEL_DEFAULT_RESOURCE_OBJECT_TYPE: &str = "1";
pub const OCEL_DEFAULT_TIMESTAMP_ATTRIBUTE: &str = "time";

pub const OCEL_IMPORTER_PARAMETER_CASE_OBJECT_TYPE: ImporterParameter = ImporterParameter::String {
    name: "ocel_case_object_type",
    short_name: "ocot",
    explanation: "The object type that defines what a trace is. May be given as the name of the object type (which takes preference) or as the index of the object-type in the order of declaration.",
    allowed_values: None,
    default_value: OCEL_DEFAULT_CASE_OBJECT_TYPE,
};

pub const OCEL_IMPORTER_PARAMETER_RESOURCE_OBJECT_TYPE: ImporterParameter =
    ImporterParameter::String {
        name: "ocel_resource_object_type",
        short_name: "orot",
        explanation: "The object type that defines what a resource is. May be given as the name of the object type (which takes preference) or as the index of the object-type in the order of declaration.",
        allowed_values: None,
        default_value: OCEL_DEFAULT_RESOURCE_OBJECT_TYPE,
    };

pub const OCEL_IMPORTER_PARAMETER_TIME_ATTRIBUTE: ImporterParameter = ImporterParameter::String {
    name: "ocel_time_attribute",
    short_name: "ota",
    explanation: "The attribute that denotes the timestamp of an event.",
    allowed_values: None,
    default_value: OCEL_DEFAULT_TIMESTAMP_ATTRIBUTE,
};

/// An OCEL event log is a wrapper for a Rust4PM OCEL struct.
/// It also keeps an `object_type` to allow projection to case-centric event logs.
/// Pretty much all operations (including extracting a single trace) require a search through all events,
/// thus it may be advisable to first convert an `EventLogOCEL` to another object before applying operations to it.
#[derive(Clone, ActivityKey)]
pub struct EventLogOcel {
    pub(crate) activity_key: ActivityKey,
    pub rust4pm_log: process_mining::OCEL,
    /// The object type that determines the traces, in case an event log is extracted.
    pub case_object_type: ObjectType,
    /// The object type that determines the resource, in case an event log is extracted.
    pub(crate) resource_object_type: Option<ObjectType>,
    pub(crate) time_attribute: String,
}

impl EventLogOcel {
    pub fn create_activity_key(&mut self) {
        for event_type in &self.rust4pm_log.event_types {
            self.activity_key.label_to_activity(&event_type.name);
        }
    }

    pub fn get_relevant_objects(objects: &[OCELObject], object_type: &str) -> HashSet<String> {
        objects
            .iter()
            .filter_map(|ob| {
                if ob.object_type == object_type {
                    Some(ob.id.clone())
                } else {
                    None
                }
            })
            .collect::<HashSet<_>>()
    }

    pub fn get_trace_lengths(&self) -> Vec<usize> {
        let mut object_id2length = HashMap::<_, _, FnvBuildHasher>::default();
        let objects = Self::get_relevant_objects(&self.rust4pm_log.objects, &self.case_object_type);
        for event in &self.rust4pm_log.events {
            for relation in &event.relationships {
                if objects.contains(&relation.object_id) {
                    *object_id2length
                        .entry(relation.object_id.clone())
                        .or_insert_with(|| 0) += 1;
                }
            }
        }

        object_id2length.into_values().collect()
    }

    pub fn find_object_type<'a>(
        object_types: &'a [OCELType],
        name_or_number: &str,
    ) -> Option<&'a ObjectType> {
        if let Some(object_type) = object_types.iter().find(|t| t.name == name_or_number) {
            Some(&object_type.name)
        } else if let Ok(rank) = name_or_number.parse::<usize>()
            && rank < object_types.len()
        {
            Some(&object_types[rank].name)
        } else {
            None
        }
    }

    pub const IMPORTER_PARAMETERS_EVENT_ATTRIBUTES: &[ImporterParameter] = &[
        OCEL_IMPORTER_PARAMETER_CASE_OBJECT_TYPE,
        OCEL_IMPORTER_PARAMETER_RESOURCE_OBJECT_TYPE,
        OCEL_IMPORTER_PARAMETER_TIME_ATTRIBUTE,
    ];
}

impl Importable for EventLogOcel {
    const IMPORTER_PARAMETERS: &[ImporterParameter] = &[OCEL_IMPORTER_PARAMETER_CASE_OBJECT_TYPE];

    const FILE_FORMAT_SPECIFICATION_LATEX: &str = "An object-centric event log file follows the Ocel 2.0 format~\\cite{DBLP:journals/corr/abs-2403-01975}. 
Parsing is performed by the Rust4PM crate~\\cite{DBLP:conf/bpm/KustersA24}.
Note that if a case-centric process is abstracted using a single object type, then events are assumed to be ordered. 
That is, timestamps are not taken into account.
For instance:
    \\lstinputlisting[language=xml, style=boxed]{../testfiles/oc-log.ocel}";

    fn import_as_object(
        reader: &mut dyn BufRead,
        parameter_values: &ImporterParameterValues,
    ) -> Result<EbiObject> {
        Ok(EbiObject::EventLogOcel(Self::import(
            reader,
            parameter_values,
        )?))
    }

    fn import(reader: &mut dyn BufRead, parameter_values: &ImporterParameterValues) -> Result<Self>
    where
        Self: Sized,
    {
        let log = OCEL::import_from_reader_with_options(reader, "xml", ())
            .with_context(|| "cannot read Ocel XML log")?;

        //create the case object-type
        let case_object_type_parameter_value = parameter_values
            .get(&OCEL_IMPORTER_PARAMETER_CASE_OBJECT_TYPE)
            .ok_or_else(|| anyhow!("expected parameter case object type not found"))?
            .0
            .as_string()?;
        let case_object_type =
            Self::find_object_type(&log.object_types, &case_object_type_parameter_value)
                .ok_or_else(|| {
                    anyhow!(
                        "Case object-type `{}` not found.",
                        case_object_type_parameter_value
                    )
                })?
                .clone();

        //find resource object type
        let resource_object_type = if let Some((
            resource_object_type_parameter_value,
            resource_object_type_parameter_given,
        )) =
            parameter_values.get(&OCEL_IMPORTER_PARAMETER_RESOURCE_OBJECT_TYPE)
        {
            let x = Self::find_object_type(
                &log.object_types,
                &resource_object_type_parameter_value.as_string()?,
            )
            .cloned();

            if *resource_object_type_parameter_given && x.is_none() {
                return Err(anyhow!(
                    "Resource object-type `{}` not found.",
                    resource_object_type_parameter_value.as_string()?
                ));
            }

            x
        } else {
            None
        };

        //obtain timestamp attribute
        let time_parameter_value = parameter_values
            .get(&OCEL_IMPORTER_PARAMETER_TIME_ATTRIBUTE)
            .unwrap_or(&(
                ImporterParameterValue::String(OCEL_DEFAULT_TIMESTAMP_ATTRIBUTE.to_string()),
                false,
            ))
            .0
            .as_string()?;

        Ok((
            log,
            case_object_type,
            resource_object_type,
            time_parameter_value,
        )
            .into())
    }
}
from_string!(EventLogOcel);

impl Display for EventLogOcel {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "ocel event log with {} events", self.number_of_events())
    }
}

impl Infoable for EventLogOcel {
    fn info(&self, f: &mut impl std::io::Write) -> Result<()> {
        writeln!(
            f,
            "Number of unique events\t\t{}",
            self.rust4pm_log.events.len()
        )?;
        writeln!(
            f,
            "Number of objects\t\t\t{}",
            self.rust4pm_log.objects.len()
        )?;

        let lengths = self.get_trace_lengths();
        log_infoable_stats!(f, self, lengths.iter());

        writeln!(f)?;
        self.activity_key().info(f)?;

        log_infoable_startend!(f, self);

        writeln!(
            f,
            "Event types\n\t{}",
            self.rust4pm_log
                .event_types
                .iter()
                .map(|et| et.name.as_str())
                .collect::<Vec<_>>()
                .join("\n\t")
        )?;

        writeln!(f)?;
        writeln!(
            f,
            "Object types\n\t{}",
            self.rust4pm_log
                .object_types
                .iter()
                .map(|ot| ot.name.as_str())
                .collect::<Vec<_>>()
                .join("\n\t")
        )?;

        Ok(writeln!(f)?)
    }
}

impl Exportable for EventLogOcel {
    fn export_from_object(object: EbiObject, f: &mut dyn std::io::Write) -> Result<()> {
        match object {
            EbiObject::EventLogOcel(log) => log.export(f),
            _ => Err(anyhow!("Cannot export as ocel event log.")),
        }
    }

    fn export(&self, f: &mut dyn std::io::Write) -> Result<()> {
        match export_ocel_xml(f, &self.rust4pm_log) {
            Ok(_) => Ok(()),
            Err(e) => Err(e.into()),
        }
    }
}

impl TranslateActivityKey for EventLogOcel {
    fn translate_using_activity_key(&mut self, to_activity_key: &mut ActivityKey) {
        std::mem::swap(&mut self.activity_key, to_activity_key);
        self.create_activity_key();
        let mut cloned = self.activity_key.clone();
        std::mem::swap(to_activity_key, &mut cloned);
    }
}

impl StartEndActivities for EventLogOcel {
    fn start_activities(&self) -> IntMap<Activity, Fraction> {
        let relevant_objects =
            Self::get_relevant_objects(&self.rust4pm_log.objects, &self.case_object_type);
        let mut started_traces = HashSet::new();
        let mut result = IntMap::new();
        for event in &self.rust4pm_log.events {
            for relation in &event.relationships {
                if relevant_objects.contains(&relation.object_id) {
                    let activity = self.activity_key().try_label_to_activity(&event.event_type);
                    if let Some(activity) = activity
                        && started_traces.insert(relation.object_id.clone())
                    {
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
        }
        result
    }

    fn end_activities(&self) -> IntMap<Activity, Fraction> {
        let relevant_objects =
            Self::get_relevant_objects(&self.rust4pm_log.objects, &self.case_object_type);
        let mut started_traces = HashSet::new();
        let mut result = IntMap::new();
        for event in self.rust4pm_log.events.iter().rev() {
            for relation in &event.relationships {
                if relevant_objects.contains(&relation.object_id)
                    && started_traces.insert(relation.object_id.clone())
                {
                    let activity = self.activity_key().try_label_to_activity(&event.event_type);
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
        }
        result
    }
}

impl NumberOfTraces for EventLogOcel {
    /// returns the number of traces in the log view
    fn number_of_traces(&self) -> usize {
        self.rust4pm_log.objects.iter().fold(0, |count, obj| {
            if obj.object_type == self.case_object_type {
                count + 1
            } else {
                count
            }
        })
    }

    /// returns the number of events in the log view
    fn number_of_events(&self) -> usize {
        self.get_trace_lengths().iter().sum()
    }
}

impl IntoTraceIterator for EventLogOcel {
    /// This trace iterator is hugely inefficient. If you can spare the memory, it is suggested to convert the Ocel into an EventLog first.
    fn iter_traces(&'_ self) -> TraceIterator<'_> {
        TraceIterator::Ocel(self.into())
    }

    /// This trace iterator is hugely inefficient. If you can spare the memory, it is suggested to convert the Ocel into an EventLog first.
    fn par_iter_traces(&self) -> ParallelTraceIterator<'_> {
        self.into()
    }
}

#[cfg(any(test, doctest, feature = "testactivities"))]
impl TestActivityKey for EventLogOcel {
    fn test_activity_key(&self) {
        //no activities are stored
    }
}

#[cfg(test)]
mod tests {
    use crate::{
        EventLogOcel, Importable, NumberOfTraces, ProcessTreeMarkupLanguage,
        ebi_objects::event_log_ocel::OCEL_IMPORTER_PARAMETER_CASE_OBJECT_TYPE,
        traits::importable::ImporterParameterValue,
    };
    use ebi_activity_key::{HasActivityKey, TestActivityKey, TranslateActivityKey};
    use std::{
        fs::{self, File},
        io::BufReader,
    };

    #[test]
    fn ocel_import() {
        let fin = fs::read_to_string("testfiles/oc-log.ocel").unwrap();
        let log = fin.parse::<EventLogOcel>().unwrap();
        assert_eq!(log.number_of_traces(), 1);
        assert_eq!(log.number_of_events(), 2);
        assert_eq!(log.case_object_type, "Invoice");

        //parse again with a different trace id column
        let mut parameter_values = EventLogOcel::default_importer_parameter_values();
        parameter_values.insert(
            OCEL_IMPORTER_PARAMETER_CASE_OBJECT_TYPE,
            (ImporterParameterValue::String("Payment".to_string()), false),
        );
        let log = EventLogOcel::import(
            &mut BufReader::new(File::open("testfiles/oc-log.ocel").unwrap()),
            &parameter_values,
        )
        .unwrap();
        assert_eq!(log.number_of_traces(), 1);
        assert_eq!(log.number_of_events(), 1);
        assert_eq!(log.case_object_type, "Payment");
    }

    #[test]
    fn translate() {
        let fin = fs::read_to_string("testfiles/oc-log.ocel").unwrap();
        let mut model1 = fin.parse::<EventLogOcel>().unwrap();

        let fin2 = fs::read_to_string("testfiles/aa-ab-ba.ptml").unwrap();
        let mut model2 = fin2.parse::<ProcessTreeMarkupLanguage>().unwrap();

        model1.translate_using_activity_key(model2.activity_key_mut());

        model2.test_activity_key();
        model1.test_activity_key();
    }
}
