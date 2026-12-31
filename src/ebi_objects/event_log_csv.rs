use crate::{
    Activity, ActivityKey, Attribute, AttributeKey, EbiObject, EventLog, Exportable,
    HasActivityKey, Importable, Infoable, IntoRefTraceIterator, IntoTraceIterator, NumberOfTraces,
    TranslateActivityKey,
    ebi_objects::event_log::{log_infoable_startend, log_infoable_stats},
    iterators::{
        event_attribute_iterator::{
            CategoricalEventAttributeIterator, NumericEventAttributeIterator,
            TimeEventAttributeIterator,
        },
        parallel_ref_trace_iterator::ParallelRefTraceIterator,
        parallel_trace_iterator::ParallelTraceIterator,
        ref_trace_iterator::RefTraceIterator,
        trace_iterator::TraceIterator,
    },
    traits::{
        event_attribute_iterators::IntoEventAttributeIterator,
        event_attributes::EventAttributes,
        importable::{ImporterParameter, ImporterParameterValues, from_string},
        start_end_activities::StartEndActivities,
    },
};
use chrono::{DateTime, FixedOffset};
#[cfg(any(test, doctest, feature = "testactivities"))]
use ebi_activity_key::TestActivityKey;
use ebi_bpmn::ebi_arithmetic::anyhow::{Context, Result, anyhow};
use ebi_bpmn::ebi_arithmetic::{Fraction, One};
use ebi_derive::{ActivityKey, AttributeKey};
use fnv::FnvBuildHasher;
use intmap::IntMap;
use process_mining::core::event_data::case_centric::AttributeValue;
use std::{
    collections::{HashMap, hash_map::Entry},
    fmt,
    io::{BufRead, Write},
    sync::OnceLock,
};

pub const DEFAULT_SEPARATOR: &str = ",";
pub const DEFAULT_QUOTE_CHARACTER: &str = "\"";

pub const CSV_IMPORTER_PARAMETER_TRACE_ID: ImporterParameter = ImporterParameter::String {
    name: "csv_trace_id",
    short_name: "cti",
    explanation: "The name or number of the column that contains the trace id.",
    allowed_values: None,
    default_value: "0",
};
pub const CSV_IMPORTER_PARAMETER_ACTIVITY: ImporterParameter = ImporterParameter::String {
    name: "csv_activity",
    short_name: "cec",
    explanation: "The name or number of the column that contains the activity.",
    allowed_values: None,
    default_value: "1",
};
pub const CSV_IMPORTER_PARAMETER_RESOURCE: ImporterParameter = ImporterParameter::String {
    name: "csv_resource",
    short_name: "cre",
    explanation: "The name or number of the column that contains the resource.",
    allowed_values: None,
    default_value: "2",
};
pub const CSV_IMPORTER_PARAMETER_TIMESTAMP: ImporterParameter = ImporterParameter::String {
    name: "csv_time",
    short_name: "cet",
    explanation: "The name or number of the column that contains the timestamp.",
    allowed_values: None,
    default_value: "3",
};
pub const CSV_IMPORTER_PARAMETER_HAS_NO_HEADER: ImporterParameter = ImporterParameter::Flag {
    name: "csv_no_header",
    short_name: "cnh",
    explanation: "Without this flag set, the first line is read as the header. 
    With this flag set, the first line is read as an event. In the latter case, the columns are given numbers, starting from 0.",
};
pub const CSV_IMPORTER_PARAMETER_SEPARATOR: ImporterParameter = ImporterParameter::String {
    name: "csv_separator",
    short_name: "csep",
    explanation: "The character(s) that separate the columns.",
    allowed_values: None,
    default_value: DEFAULT_SEPARATOR,
};
pub const CSV_IMPORTER_PARAMETER_QUOTE_CHARACTER: ImporterParameter = ImporterParameter::String {
    name: "csv_quote_character",
    short_name: "cqc",
    explanation: "The character(s) that begin and end a quote.",
    allowed_values: None,
    default_value: DEFAULT_QUOTE_CHARACTER,
};

#[derive(Clone, AttributeKey, ActivityKey)]
pub struct EventLogCsv {
    pub(crate) trace_id_attribute: Attribute,
    pub(crate) activity_attribute: Attribute,
    pub(crate) activity_key: ActivityKey,
    pub(crate) attribute_key: AttributeKey,
    pub(crate) event_attributes: IntMap<Attribute, ()>,
    pub(crate) traces: Vec<(String, Vec<IntMap<Attribute, String>>)>,

    pub(crate) separator: u8,
    pub(crate) quote_character: u8,
    pub(crate) resource_attribute: Option<Attribute>,
    pub(crate) time_attribute: Option<Attribute>,
    pub(crate) cached_event_log: OnceLock<EventLog>,
}

impl EventLogCsv {
    pub fn trace_id_attribute(&self) -> Attribute {
        self.trace_id_attribute
    }

    pub fn find_column(
        attribute_key: &AttributeKey,
        column_name_or_number: &str,
    ) -> Option<Attribute> {
        if let Some(attribute) = attribute_key.label_to_attribute(column_name_or_number) {
            Some(attribute)
        } else if let Ok(attribute_id) = column_name_or_number.parse::<usize>()
            && attribute_id < attribute_key.len()
        {
            Some(attribute_key.id_to_attribute(attribute_id))
        } else {
            None
        }
    }

    pub const IMPORTER_PARAMETERS_EVENT_ATTRIBUTES: &[ImporterParameter] = &[
        CSV_IMPORTER_PARAMETER_TRACE_ID,
        CSV_IMPORTER_PARAMETER_ACTIVITY,
        CSV_IMPORTER_PARAMETER_RESOURCE,
        CSV_IMPORTER_PARAMETER_TIMESTAMP,
        CSV_IMPORTER_PARAMETER_HAS_NO_HEADER,
        CSV_IMPORTER_PARAMETER_SEPARATOR,
        CSV_IMPORTER_PARAMETER_QUOTE_CHARACTER,
    ];

    /// Returns the activity of the given event, or `None` if the event does not exist.
    /// If the event does not have the required attribute, returns an [Activity] of the empty string.
    pub fn activity(&self, trace_index: usize, event_index: usize) -> Option<Activity> {
        Some(self.activity_from_event_attributes(self.traces.get(trace_index)?.1.get(event_index)?))
    }

    /// Returns the activity of the given event.
    /// If the event does not have the required attribute, returns an [Activity] of the empty string.
    /// Panics if that is not in the [ActivityKey].
    pub fn activity_from_event_attributes(
        &self,
        event_attributes: &IntMap<Attribute, String>,
    ) -> Activity {
        let empty = String::new();
        let activity_label = event_attributes
            .get(self.activity_attribute)
            .unwrap_or(&empty);
        self.activity_key
            .try_label_to_activity(activity_label)
            .unwrap()
    }
}

impl Importable for EventLogCsv {
    const FILE_FORMAT_SPECIFICATION_LATEX: &str =
        "A text file, of which each row is a comma-separated list of attribute values. 
    The first row contains the names of the attributes (unless the no-header flag is provided).
    You'll likely need to set some import parameters to make importing succeed.
    A restriction imposed by Ebi is that there must be at least two attributes and at least two events.
    For instance:
    \\lstinputlisting[style=boxed]{../testfiles/a-b.csv}";

    const IMPORTER_PARAMETERS: &[ImporterParameter] = &[
        CSV_IMPORTER_PARAMETER_TRACE_ID,
        CSV_IMPORTER_PARAMETER_ACTIVITY,
        CSV_IMPORTER_PARAMETER_HAS_NO_HEADER,
        CSV_IMPORTER_PARAMETER_SEPARATOR,
        CSV_IMPORTER_PARAMETER_QUOTE_CHARACTER,
    ];

    fn import_as_object(
        reader: &mut dyn BufRead,
        parameter_values: &ImporterParameterValues,
    ) -> Result<EbiObject> {
        Ok(EbiObject::EventLogCsv(Self::import(
            reader,
            parameter_values,
        )?))
    }

    fn import(reader: &mut dyn BufRead, parameter_values: &ImporterParameterValues) -> Result<Self>
    where
        Self: Sized,
    {
        //create csv reader
        let has_header;
        let separator;
        let quote_character;
        let mut csv = {
            //base reader
            let mut csv = csv::ReaderBuilder::new();

            //headers
            if parameter_values
                .get(&CSV_IMPORTER_PARAMETER_HAS_NO_HEADER)
                .ok_or_else(|| anyhow!("parameter not found"))?
                .0
                .as_bool()?
            {
                csv.has_headers(false);
                has_header = false;
            } else {
                csv.has_headers(true);
                has_header = true;
            }

            //separator
            let sep = parameter_values
                .get(&CSV_IMPORTER_PARAMETER_SEPARATOR)
                .ok_or_else(|| anyhow!("parameter not found"))?
                .0
                .as_string()?;
            if sep.len() != 1 {
                return Err(anyhow!(
                    "separator must be a one one-byte character, found `{}`",
                    sep
                ));
            }
            separator = sep.as_bytes()[0];
            csv.delimiter(separator);

            //quote character
            let quote = parameter_values
                .get(&CSV_IMPORTER_PARAMETER_QUOTE_CHARACTER)
                .ok_or_else(|| anyhow!("parameter not found"))?
                .0
                .as_string()?;
            if quote.len() != 1 {
                return Err(anyhow!(
                    "quote character must be a one one-byte character, found `{}`",
                    quote
                ));
            }
            quote_character = quote.as_bytes()[0];
            csv.quote(quote_character);

            csv
        }
        .from_reader(reader);

        //create the intermediate event structure
        let mut attribute_key = AttributeKey::default();
        let mut events = vec![];
        for record in csv.records() {
            let record = record?;

            //To prevent false positives, we add a restriction to .csv files: they must contain at least 2 columns.
            if record.len() <= 1 {
                return Err(anyhow!("the csv must contain at least 2 columns"));
            }

            let mut data = IntMap::new();
            for (column_index, cell) in record.into_iter().enumerate() {
                let attribute = attribute_key.process_attribute_column(column_index, cell);
                data.insert(attribute, cell.to_string());
            }
            events.push(data);
        }

        if events.len() <= 1 {
            return Err(anyhow!("the csv must contain at least 2 events"));
        }

        //update the headers if headers were requested
        if has_header {
            let record = csv.headers()?;
            for (attribute_id, head) in record.iter().enumerate() {
                attribute_key.set_label(attribute_key.id_to_attribute(attribute_id), head);
            }
        }

        //find the trace id column
        let trace_id_parameter_value = &parameter_values
            .get(&CSV_IMPORTER_PARAMETER_TRACE_ID)
            .ok_or_else(|| anyhow!("parameter not found"))?
            .0
            .as_string()?;
        let trace_id_attribute = Self::find_column(&attribute_key, trace_id_parameter_value)
            .ok_or_else(|| {
                anyhow!(
                    "Trace id attribute `{}` not found as a column.",
                    trace_id_parameter_value
                )
            })?;

        //find the activity column
        let activity_parameter_value = parameter_values
            .get(&CSV_IMPORTER_PARAMETER_ACTIVITY)
            .ok_or_else(|| anyhow!("parameter not found"))?
            .0
            .as_string()?;
        let activity_attribute = Self::find_column(&attribute_key, &activity_parameter_value)
            .ok_or_else(|| {
                anyhow!(
                    "Activity attribute `{}` not found as a column.",
                    activity_parameter_value
                )
            })?;

        //find the resource column
        let resource_attribute = if let Some((resource_parameter_value, resource_parameter_given)) =
            parameter_values.get(&CSV_IMPORTER_PARAMETER_RESOURCE)
        {
            if let Some(att) =
                Self::find_column(&attribute_key, &resource_parameter_value.as_string()?)
            {
                Some(att)
            } else if *resource_parameter_given {
                return Err(anyhow!(
                    "Resource attribute `{}` not found as a column.",
                    resource_parameter_value.as_string()?
                ));
            } else {
                None
            }
        } else {
            None
        };

        //find the time column
        let time_attribute = if let Some((time_parameter_value, time_parameter_given)) =
            parameter_values.get(&CSV_IMPORTER_PARAMETER_TIMESTAMP)
        {
            if let Some(att) = Self::find_column(&attribute_key, &time_parameter_value.as_string()?)
            {
                Some(att)
            } else if *time_parameter_given {
                return Err(anyhow!(
                    "Time attribute `{}` not found as a column.",
                    time_parameter_value.as_string()?
                ));
            } else {
                None
            }
        } else {
            None
        };

        //combine events into traces
        let mut traces: HashMap<String, Vec<IntMap<Attribute, String>>, FnvBuildHasher> =
            HashMap::default();
        for event in events {
            if let Some(trace_id) = event.get(trace_id_attribute) {
                match traces.entry(trace_id.to_string()) {
                    Entry::Occupied(mut occupied_entry) => occupied_entry.get_mut().push(event),
                    Entry::Vacant(vacant_entry) => {
                        vacant_entry.insert(vec![event]);
                    }
                }
            }
        }
        let traces = traces.into_iter().collect();

        let event_attributes = attribute_key.attributes().map(|a| (a, ())).collect();

        let mut result = Self {
            trace_id_attribute,
            activity_attribute,
            activity_key: ActivityKey::default(),
            attribute_key,
            event_attributes,
            traces,
            separator,
            quote_character,
            resource_attribute,
            time_attribute,
            cached_event_log: OnceLock::default(),
        };

        result.create_activity_key();
        Ok(result)
    }
}
from_string!(EventLogCsv);

impl Exportable for EventLogCsv {
    fn export_from_object(object: EbiObject, f: &mut dyn Write) -> Result<()> {
        match object {
            EbiObject::EventLog(log) => {
                let csv: Self = log
                    .try_into()
                    .with_context(|| anyhow!("Cannot transform event log to csv."))?;
                csv.export(f)
            }
            EbiObject::EventLogTraceAttributes(log) => {
                let csv: Self = log
                    .try_into()
                    .with_context(|| anyhow!("Cannot transform event log to csv."))?;
                csv.export(f)
            }
            EbiObject::EventLogXes(log) => {
                let csv: Self = log
                    .try_into()
                    .with_context(|| anyhow!("Cannot transform event log to csv."))?;
                csv.export(f)
            }
            EbiObject::EventLogCsv(log) => log.export(f),
            _ => Err(anyhow!("Cannot export as csv event log.")),
        }
    }

    fn export(&self, f: &mut dyn Write) -> Result<()> {
        let mut wtr = csv::WriterBuilder::new()
            .delimiter(self.separator)
            .quote(self.quote_character)
            .from_writer(f);

        //write header
        for attribute_label in &self.attribute_key.attribute2name {
            wtr.write_field(attribute_label)?;
        }
        wtr.write_record(None::<&[u8]>)?;

        //write events
        for (_, events) in &self.traces {
            for event in events {
                for attribute_id in 0..self.attribute_key.len() {
                    if let Some(value) = event.get(self.attribute_key.id_to_attribute(attribute_id))
                    {
                        wtr.write_field(value)?;
                    } else {
                        wtr.write_field("")?;
                    }
                }
                wtr.write_record(None::<&[u8]>)?;
            }
        }

        wtr.flush()?;
        Ok(())
    }
}

impl TranslateActivityKey for EventLogCsv {
    fn translate_using_activity_key(&mut self, to_activity_key: &mut ActivityKey) {
        std::mem::swap(&mut self.activity_key, to_activity_key);
        self.create_activity_key();
        let mut cloned = self.activity_key.clone();
        std::mem::swap(to_activity_key, &mut cloned);
    }
}

impl Infoable for EventLogCsv {
    fn info(&self, f: &mut impl std::io::Write) -> Result<()> {
        let lengths = self.traces.iter().map(|t| t.1.len());
        log_infoable_stats!(f, self, lengths);

        writeln!(f)?;
        self.activity_key().info(f)?;

        log_infoable_startend!(f, self);

        Ok(writeln!(f)?)
    }
}

impl fmt::Display for EventLogCsv {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "event log with {} traces", self.number_of_traces())
    }
}

impl NumberOfTraces for EventLogCsv {
    fn number_of_traces(&self) -> usize {
        self.traces.len()
    }

    fn number_of_events(&self) -> usize {
        self.traces.iter().map(|(_, t)| t.len()).sum()
    }
}

impl StartEndActivities for EventLogCsv {
    fn start_activities(&self) -> IntMap<Activity, Fraction> {
        let mut result = IntMap::new();
        for (_, trace) in self.traces.iter() {
            if let Some(event) = trace.iter().next() {
                let activity_label = event.get(self.activity_attribute);
                if let Some(activity_label) = activity_label {
                    let activity = self.activity_key.try_label_to_activity(activity_label);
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

    fn end_activities(&self) -> IntMap<crate::Activity, Fraction> {
        let mut result = IntMap::new();
        for (_, trace) in self.traces.iter() {
            if let Some(event) = trace.iter().last() {
                let activity_label = event.get(self.activity_attribute);
                if let Some(activity_label) = activity_label
                    && let Some(activity) = self.activity_key.try_label_to_activity(activity_label)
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
        result
    }
}

impl IntoTraceIterator for EventLogCsv {
    fn iter_traces(&'_ self) -> TraceIterator<'_> {
        TraceIterator::Csv(self.into())
    }

    fn par_iter_traces(&self) -> ParallelTraceIterator<'_> {
        self.into()
    }
}

impl IntoRefTraceIterator for EventLogCsv {
    /// Creates a copy of the log.
    fn iter_traces(&'_ self) -> RefTraceIterator<'_> {
        self.cached_event_log
            .get_or_init(|| EventLog::from(self))
            .iter_traces()
    }

    /// Creates a copy of the log.
    fn par_iter_traces(&self) -> ParallelRefTraceIterator<'_> {
        self.cached_event_log
            .get_or_init(|| EventLog::from(self))
            .par_iter_traces()
    }
}

impl EventAttributes for EventLogCsv {
    fn event_attributes(&self) -> &IntMap<Attribute, ()> {
        &self.event_attributes
    }

    fn get_event_attributes(
        &self,
        trace_index: usize,
        event_index: usize,
    ) -> Option<IntMap<Attribute, AttributeValue>> {
        Some(
            self.traces
                .get(trace_index)?
                .1
                .get(event_index)?
                .iter()
                .map(|(attribute, value)| (attribute, AttributeValue::String(value.to_string())))
                .collect(),
        )
    }

    fn get_event_attribute_categorical(
        &self,
        trace_index: usize,
        event_index: usize,
        attribute: Attribute,
    ) -> Option<String> {
        self.traces
            .get(trace_index)?
            .1
            .get(event_index)?
            .get(attribute)
            .cloned()
    }

    fn get_event_attribute_time(
        &self,
        trace_index: usize,
        event_index: usize,
        attribute: Attribute,
    ) -> Option<DateTime<FixedOffset>> {
        let value = self
            .traces
            .get(trace_index)?
            .1
            .get(event_index)?
            .get(attribute)?;
        value.parse::<DateTime<FixedOffset>>().ok()
    }

    fn get_event_attribute_numeric(
        &self,
        trace_index: usize,
        event_index: usize,
        attribute: Attribute,
    ) -> Option<Fraction> {
        let value = self
            .traces
            .get(trace_index)?
            .1
            .get(event_index)?
            .get(attribute)?;
        value.parse::<Fraction>().ok()
    }

    fn get_event_resource(&self, trace_index: usize, event_index: usize) -> Option<&String> {
        let resource_attribute = self.resource_attribute?;
        self.traces
            .get(trace_index)?
            .1
            .get(event_index)?
            .get(resource_attribute)
    }

    fn get_event_time(
        &self,
        trace_index: usize,
        event_index: usize,
    ) -> Option<DateTime<FixedOffset>> {
        let time_attribute = self.time_attribute?;
        let value = self
            .traces
            .get(trace_index)?
            .1
            .get(event_index)?
            .get(time_attribute)?;
        value.parse::<DateTime<FixedOffset>>().ok()
    }
}

impl IntoEventAttributeIterator for EventLogCsv {
    fn iter_categorical_attribute_and_events(
        &self,
        attribute: Attribute,
    ) -> CategoricalEventAttributeIterator<'_> {
        (self, attribute).into()
    }

    fn iter_numeric_attribute_and_events(
        &self,
        attribute: Attribute,
    ) -> NumericEventAttributeIterator<'_> {
        (self, attribute).into()
    }

    fn iter_time_attribute_and_events(
        &self,
        attribute: Attribute,
    ) -> TimeEventAttributeIterator<'_> {
        (self, attribute).into()
    }

    fn iter_time_and_events(&self) -> Option<TimeEventAttributeIterator<'_>> {
        Some(TimeEventAttributeIterator::from((
            self,
            self.time_attribute?,
        )))
    }

    fn iter_time_and_resources(&self) -> Option<CategoricalEventAttributeIterator<'_>> {
        Some(CategoricalEventAttributeIterator::from((
            self,
            self.resource_attribute?,
        )))
    }
}

mod edit {
    use crate::{Attribute, EventLogCsv};
    use ebi_activity_key::Activity;
    use intmap::IntMap;
    use process_mining::core::event_data::case_centric::AttributeValue;
    use std::sync::OnceLock;

    impl EventLogCsv {
        pub fn create_activity_key(&mut self) {
            self.traces.iter().for_each(|(_, trace)| {
                trace.iter().for_each(|event| {
                    if let Some(activity) = event.get(self.activity_attribute) {
                        self.activity_key.label_to_activity(activity);
                    }
                })
            });
        }
        
        /// Keeps those traces for which the closure returns `true`.
        pub fn retain_traces<'a>(&'a mut self, f: Box<dyn Fn(&Vec<Activity>) -> bool + 'static>) {
            self.traces.retain(|(_, trace_of_event_attributes)| {
                let mut trace_of_activities = Vec::with_capacity(trace_of_event_attributes.len());
                for event in trace_of_event_attributes.iter() {
                    let empty = String::new();
                    let activity_label = event.get(self.activity_attribute).unwrap_or(&empty);
                    let activity = self
                        .activity_key
                        .try_label_to_activity(activity_label)
                        .unwrap();
                    trace_of_activities.push(activity);
                }
                (f)(&trace_of_activities)
            });
            self.cached_event_log = OnceLock::new();
        }

        /// Keeps those traces for which the closure returns `true`.
        pub fn retain_traces_attributes<'a>(
            &'a mut self,
            f: Box<
                dyn Fn(&(Vec<Activity>, Vec<IntMap<Attribute, AttributeValue>>)) -> bool + 'static,
            >,
        ) {
            self.traces.retain(|(_, trace_of_event_attributes)| {
                let mut trace_of_activities = Vec::with_capacity(trace_of_event_attributes.len());
                for event in trace_of_event_attributes.iter() {
                    let empty = String::new();
                    let activity_label = event.get(self.activity_attribute).unwrap_or(&empty);
                    let activity = self
                        .activity_key
                        .try_label_to_activity(activity_label)
                        .unwrap();
                    trace_of_activities.push(activity);
                }
                let trace_of_event_attributes = trace_of_event_attributes
                    .iter()
                    .map(|arr| {
                        arr.into_iter()
                            .map(|(attribute, value)| {
                                (attribute, AttributeValue::String(value.clone()))
                            })
                            .collect()
                    })
                    .collect();
                (f)(&(trace_of_activities, trace_of_event_attributes))
            });
            self.cached_event_log = OnceLock::new();
        }
    }
}

#[cfg(any(test, doctest, feature = "testactivities"))]
impl TestActivityKey for EventLogCsv {
    fn test_activity_key(&self) {
        //no activities are stored
    }
}

#[cfg(test)]
mod tests {
    use ebi_activity_key::{HasActivityKey, TestActivityKey, TranslateActivityKey};

    use crate::{
        Importable, NumberOfTraces, ProcessTreeMarkupLanguage,
        ebi_objects::event_log_csv::{
            CSV_IMPORTER_PARAMETER_SEPARATOR, CSV_IMPORTER_PARAMETER_TRACE_ID, EventLogCsv,
        },
        traits::importable::ImporterParameterValue,
    };
    use std::{
        fs::{self, File},
        io::BufReader,
    };

    #[test]
    fn csv_parameters() {
        //default
        let fin = fs::read_to_string("testfiles/a-b_multiple_separators.csv").unwrap();
        let csv: EventLogCsv = fin.parse::<EventLogCsv>().unwrap();
        assert_eq!(csv.number_of_traces(), 1);

        //parse again with a different trace id column
        let mut parameter_values = EventLogCsv::default_importer_parameter_values();
        parameter_values.insert(
            CSV_IMPORTER_PARAMETER_TRACE_ID,
            (
                ImporterParameterValue::String("alternative_case_id".to_string()),
                false,
            ),
        );
        let csv = EventLogCsv::import(
            &mut BufReader::new(File::open("testfiles/a-b_multiple_separators.csv").unwrap()),
            &parameter_values,
        )
        .unwrap();
        assert_eq!(csv.number_of_traces(), 2);

        //parse again with a different separator (invalid)
        parameter_values.insert(
            CSV_IMPORTER_PARAMETER_SEPARATOR,
            (
                ImporterParameterValue::String("alternative_case_id".to_string()),
                false,
            ),
        );
        assert!(
            EventLogCsv::import(
                &mut BufReader::new(File::open("testfiles/a-b_multiple_separators.csv").unwrap()),
                &parameter_values,
            )
            .is_err()
        );

        //parse again with a different separator
        parameter_values.insert(
            CSV_IMPORTER_PARAMETER_SEPARATOR,
            (ImporterParameterValue::String(";".to_string()), false),
        );
        parameter_values.insert(
            CSV_IMPORTER_PARAMETER_TRACE_ID,
            (
                ImporterParameterValue::String("case_column".to_string()),
                false,
            ),
        );
        let csv = EventLogCsv::import(
            &mut BufReader::new(File::open("testfiles/a-b_multiple_separators.csv").unwrap()),
            &parameter_values,
        )
        .unwrap();
        assert_eq!(csv.number_of_traces(), 1);
    }

    #[test]
    fn csv_restrictive() {
        let fin = fs::read_to_string("testfiles/a-b.xes").unwrap();
        assert!(fin.parse::<EventLogCsv>().is_err());

        let fin = fs::read_to_string("testfiles/a-b.exs").unwrap();
        assert!(fin.parse::<EventLogCsv>().is_err());
    }

    #[test]
    fn translate() {
        let fin = fs::read_to_string("testfiles/a-b.csv").unwrap();
        let mut model1 = fin.parse::<EventLogCsv>().unwrap();

        let fin2 = fs::read_to_string("testfiles/aa-ab-ba.ptml").unwrap();
        let mut model2 = fin2.parse::<ProcessTreeMarkupLanguage>().unwrap();

        model1.translate_using_activity_key(model2.activity_key_mut());

        model2.test_activity_key();
        model1.test_activity_key();
    }
}
