use crate::{
    AttributeKey, Attributes, Importable, Infoable, Move,
    attribute_key::attributes,
    constants::ebi_object::EbiObject,
    json,
    traits::importable::{ImporterParameter, ImporterParameterValues, from_string},
};
use anyhow::{Context, anyhow};
use chrono::{DateTime, FixedOffset};
use ebi_activity_key::{Activity, ActivityKey, ActivityKeyTranslator, TranslateActivityKey};
#[cfg(any(test, doctest, feature = "testactivities"))]
use ebi_activity_key::{HasActivityKey, TestActivityKey};
use ebi_bpmn::ebi_arithmetic::anyhow::Result;
use ebi_derive::{ActivityKey, AttributeKey};
use serde_json::Value;
use std::io::BufRead;

pub const JSON_KEY_TRACES: &str = "traces";
pub const JSON_KEY_AMOVES: &str = "amoves";
pub const JSON_KEY_ACTIVITY: &str = "activity";
pub const JSON_KEY_ALSO_IN_LOG: &str = "also_in_log";
pub const JSON_KEY_FIRED_TRANSITION: &str = "fired_transition";
pub const JSON_KEY_TIME: &str = "time";
pub const JSON_KEY_RESOURCE: &str = "resource";
pub const JSON_KEY_EVENT_ATTRIBUTES: &str = "event_attributes";
pub const JSON_KEY_TRACE_ATTRIBUTES: &str = "trace_attributes";

#[derive(Clone, ActivityKey, AttributeKey)]
pub struct LogOfAlignments {
    activity_key: ActivityKey,
    resource_key: ActivityKey,
    attribute_key: AttributeKey,
    traces: Vec<LTrace>,
}

impl LogOfAlignments {
    pub fn new(
        activity_key: ActivityKey,
        resource_key: ActivityKey,
        attribute_key: AttributeKey,
        traces: Vec<LTrace>,
    ) -> Self {
        Self {
            activity_key,
            resource_key,
            attribute_key,
            traces,
        }
    }

    /// Deconstructs the log into an [ActivityKey], key of resources, [AttributeKey] and traces.
    pub fn take(self) -> (ActivityKey, ActivityKey, AttributeKey, Vec<LTrace>) {
        (
            self.activity_key,
            self.resource_key,
            self.attribute_key,
            self.traces,
        )
    }

    pub fn len(&self) -> usize {
        self.traces.len()
    }

    pub fn is_empty(&self) -> bool {
        self.traces.is_empty()
    }

    pub fn number_of_moves(&self) -> usize {
        self.traces.iter().map(|trace| trace.moves.len()).sum()
    }

    pub fn resource_key(&self) -> &ActivityKey {
        &self.resource_key
    }

    pub fn resource_key_mut(&mut self) -> &mut ActivityKey {
        &mut self.resource_key
    }

    pub fn get(&self, trace_index: usize) -> Option<&LTrace> {
        self.traces.get(trace_index)
    }
}

impl Importable for LogOfAlignments {
    const FILE_FORMAT_SPECIFICATION_LATEX: &str = "An executions file is a JSON structure, of which the root is an object with one element called `traces`.
    This is a list of traces of a-moves, where each a-move contains:
    \\begin{itemize}
        \\item An activity label (may be null).
        \\item Whether the transition was also in the log (true = synchronous move, false = model move or silent move).
        \\item The index of the transition that fired (may be null).
        \\item The name of the resource of the execution (may be null).
        \\item The time of execution (may be null). In case of a model move, contains the time of the next synchronous or log move.
        \\item Event attributes.
    \\end{itemize} 
    Within a trace, the executions should be sorted in order of increasing execution time; the position of missing execution timestamps is arbitrary.
    A trace also contaions a list of event attributes.
    
    For instance:
    \\lstinputlisting[language=ebilines, style=boxed]{../testfiles/a-b.lali}";

    const IMPORTER_PARAMETERS: &[ImporterParameter] = &[];

    fn import_as_object(
        reader: &mut dyn BufRead,
        parameter_values: &ImporterParameterValues,
    ) -> Result<EbiObject> {
        Ok(EbiObject::LogOfAlignments(Self::import(
            reader,
            parameter_values,
        )?))
    }

    fn import(reader: &mut dyn BufRead, _: &ImporterParameterValues) -> Result<Self>
    where
        Self: Sized,
    {
        let json: Value = serde_json::from_reader(reader)?;
        let json_traces = json::read_field_list(&json, JSON_KEY_TRACES)
            .with_context(|| anyhow!("Could not read list named `{}`.", JSON_KEY_TRACES))?;

        let mut activity_key = ActivityKey::default();
        let mut resource_key = ActivityKey::default();
        let mut attribute_key = AttributeKey::default();
        let mut traces = Vec::with_capacity(json_traces.len());

        for (trace_i, json_trace) in json_traces.iter().enumerate() {
            //moves
            let json_amoves = json::read_field_list(json_trace, JSON_KEY_AMOVES)
                .with_context(|| anyhow!("Could not read list of moves for trace {trace_i}."))?;

            let mut moves = Vec::with_capacity(json_amoves.len());

            for (move_i, json_move) in json_amoves.iter().enumerate() {
                //activity
                let activity = json::read_field_string_or_null(json_trace, "activity")
                    .with_context(|| {
                        anyhow!("Could not read activity of trace {trace_i} move {move_i}.")
                    })?
                    .map(|activity| activity_key.label_to_activity(&activity));

                //also in log
                let also_in_log = json::read_field_bool(json_trace, JSON_KEY_ALSO_IN_LOG)
                    .with_context(|| {
                        anyhow!(
                            "Could not read {JSON_KEY_ALSO_IN_LOG} for trace {trace_i} move {move_i}."
                        )
                    })?;

                //fired transition
                let fired_transition =
                    json::read_field_index_or_null(json_trace, JSON_KEY_FIRED_TRANSITION)
                        .with_context(|| {
                            anyhow!("Could not read transition for trace {trace_i} move {move_i}.")
                        })?;

                // construct amove
                let amove = match (activity, also_in_log, fired_transition) {
                    (None, true, None) => {
                        return Err(anyhow!(
                            "Invalid alignment move in trace {trace_i}, move {move_i}"
                        ));
                    }
                    (None, true, Some(transition)) => Move::SilentMove { transition },
                    (None, false, None) => {
                        return Err(anyhow!(
                            "Invalid alignment move in trace {trace_i}, move {move_i}"
                        ));
                    }
                    (None, false, Some(transition)) => Move::SilentMove { transition },
                    (Some(activity), true, None) => Move::LogMove { activity },
                    (Some(activity), true, Some(transition)) => Move::SynchronousMove {
                        activity,
                        transition,
                    },
                    (Some(activity), false, None) => Move::LogMove { activity },
                    (Some(activity), false, Some(transition)) => Move::ModelMove {
                        activity,
                        transition,
                    },
                };

                //time of execution
                let time = json::read_field_time_or_null(json_trace, JSON_KEY_TIME).with_context(
                    || anyhow!("Could not read time of trace {trace_i} move {move_i}."),
                )?;

                //resource
                let resource = json::read_field_string_or_null(json_trace, JSON_KEY_RESOURCE)
                    .with_context(|| {
                        anyhow!("Could not read resource of trace {trace_i} move {move_i}.")
                    })?
                    .map(|resource| resource_key.label_to_activity(&resource));

                //event attributes
                let json_event_attributes = json::read_field_object(
                    json_move,
                    JSON_KEY_EVENT_ATTRIBUTES,
                )
                .with_context(|| {
                    anyhow!("Event attributes are missing for trace {trace_i} move {move_i}.")
                })?;
                let event_attributes =
                    attributes::from_json(json_event_attributes, &mut attribute_key)?;

                moves.push(LMove {
                    amove,
                    resource,
                    time,
                    event_attributes,
                });
            }

            // read trace attribute
            let json_trace_attributes =
                json::read_field_object(json_trace, JSON_KEY_TRACE_ATTRIBUTES).with_context(
                    || anyhow!("Trace attributes are missing for trace {trace_i}."),
                )?;
            let trace_attributes = attributes::from_json(json_trace_attributes, &mut attribute_key)
                .with_context(|| {
                    anyhow!("Could not transform trace attributes for trace {trace_i}.")
                })?;

            traces.push(LTrace {
                moves,
                trace_attributes,
            });
        }

        Ok(Self::new(activity_key, resource_key, attribute_key, traces))
    }
}
from_string!(LogOfAlignments);

impl Infoable for LogOfAlignments {
    fn info(&self, f: &mut impl std::io::Write) -> Result<()> {
        writeln!(f, "Number of traces\t\t{}", self.len())?;
        writeln!(f, "Number of moves\t\t{}", self.number_of_moves())?;

        Ok(writeln!(f)?)
    }
}

mod export {
    use crate::{
        AttributeKey, EbiObject, Exportable, LogOfAlignments, Move,
        ebi_objects::{
            executions::JSON_KEY_ACTIVITY,
            log_of_alignments::{
                JSON_KEY_ALSO_IN_LOG, JSON_KEY_AMOVES, JSON_KEY_EVENT_ATTRIBUTES,
                JSON_KEY_FIRED_TRANSITION, JSON_KEY_RESOURCE, JSON_KEY_TIME, JSON_KEY_TRACES,
                LMove, LTrace,
            },
        },
        json::ToJson,
    };
    use anyhow::{Result, anyhow};
    use ebi_activity_key::ActivityKey;
    use serde_json::Value;
    use std::fmt::{self, Display};

    impl Display for LogOfAlignments {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            write!(
                f,
                "{}",
                serde_json::to_string_pretty(&self.to_json(&())).unwrap()
            )
        }
    }

    impl Exportable for LogOfAlignments {
        fn export_from_object(object: EbiObject, f: &mut dyn std::io::Write) -> Result<()> {
            match object {
                EbiObject::Executions(exe) => exe.export(f),
                _ => Err(anyhow!("Cannot export as executions.")),
            }
        }

        fn export(&self, f: &mut dyn std::io::Write) -> Result<()> {
            Ok(write!(f, "{}", self)?)
        }
    }

    impl ToJson for LogOfAlignments {
        type T = ();

        fn to_json(&self, _maps: &Self::T) -> Value {
            let json_traces = self
                .traces
                .iter()
                .map(|trace| {
                    trace.to_json(&self.activity_key, &self.resource_key, &self.attribute_key)
                })
                .collect();
            let mut json = serde_json::Map::new();
            json.insert(
                JSON_KEY_TRACES.to_string(),
                serde_json::Value::Array(json_traces),
            );
            Value::Object(json)
        }
    }

    impl LTrace {
        fn to_json(
            &self,
            activity_key: &ActivityKey,
            resource_key: &ActivityKey,
            attribute_key: &AttributeKey,
        ) -> Value {
            let mut json_trace = serde_json::Map::new();

            //moves
            json_trace.insert(
                JSON_KEY_AMOVES.to_string(),
                Value::Array(
                    self.moves
                        .iter()
                        .map(|lmove| lmove.to_json(activity_key, resource_key, attribute_key))
                        .collect(),
                ),
            );

            //trace attributes
            json_trace.insert(
                JSON_KEY_EVENT_ATTRIBUTES.to_string(),
                self.trace_attributes.to_json(attribute_key),
            );

            Value::Object(json_trace)
        }
    }

    impl LMove {
        fn to_json(
            &self,
            activity_key: &ActivityKey,
            resource_key: &ActivityKey,
            attribute_key: &AttributeKey,
        ) -> Value {
            let mut json = serde_json::Map::new();

            //activity
            json.insert(
                JSON_KEY_ACTIVITY.to_string(),
                if let Some(activity) = self.activity() {
                    Value::String(activity_key.activity_to_label(&activity).to_string())
                } else {
                    Value::Null
                },
            );

            //also in log
            json.insert(
                JSON_KEY_ALSO_IN_LOG.to_string(),
                match self.amove {
                    Move::LogMove { .. } | Move::SynchronousMove { .. } => Value::Bool(true),
                    Move::ModelMove { .. } | Move::SilentMove { .. } => Value::Bool(false),
                },
            );

            //fired transition
            json.insert(
                JSON_KEY_FIRED_TRANSITION.to_string(),
                if let Some(transition) = self.transition() {
                    Value::Number(transition.into())
                } else {
                    Value::Null
                },
            );

            //time of execution
            json.insert(
                JSON_KEY_TIME.to_string(),
                if let Some(time) = self.time {
                    Value::String(time.to_string())
                } else {
                    Value::Null
                },
            );

            //resource
            json.insert(
                JSON_KEY_RESOURCE.to_string(),
                if let Some(resource) = self.resource {
                    Value::String(resource_key.activity_to_label(&resource).to_string())
                } else {
                    Value::Null
                },
            );

            //event attributes
            json.insert(
                JSON_KEY_EVENT_ATTRIBUTES.to_string(),
                self.event_attributes.to_json(attribute_key),
            );

            Value::Object(json)
        }
    }
}

mod iterators {
    use crate::{
        LogOfAlignments,
        ebi_objects::log_of_alignments::{LMove, LTrace},
    };

    impl IntoIterator for LogOfAlignments {
        type Item = LTrace;
        type IntoIter = std::vec::IntoIter<LTrace>;
        fn into_iter(self) -> Self::IntoIter {
            self.traces.into_iter()
        }
    }

    impl<'a> IntoIterator for &'a LogOfAlignments {
        type Item = &'a LTrace;
        type IntoIter = core::slice::Iter<'a, LTrace>;
        fn into_iter(self) -> Self::IntoIter {
            self.traces.iter()
        }
    }

    impl LogOfAlignments {
        pub fn iter<'a>(&'a self) -> core::slice::Iter<'a, LTrace> {
            self.into_iter()
        }
    }

    impl<'a> IntoIterator for &'a LTrace {
        type Item = &'a LMove;
        type IntoIter = core::slice::Iter<'a, LMove>;
        fn into_iter(self) -> Self::IntoIter {
            self.moves.iter()
        }
    }

    impl IntoIterator for LTrace {
        type Item = LMove;
        type IntoIter = std::vec::IntoIter<LMove>;
        fn into_iter(self) -> Self::IntoIter {
            self.moves.into_iter()
        }
    }

    impl LTrace {
        pub fn iter<'a>(&'a self) -> core::slice::Iter<'a, LMove> {
            self.into_iter()
        }
    }
}

impl TranslateActivityKey for LogOfAlignments {
    fn translate_using_activity_key(&mut self, to_activity_key: &mut ActivityKey) {
        let translator = ActivityKeyTranslator::new(&self.activity_key, to_activity_key);

        self.traces.iter_mut().for_each(|trace| {
            trace
                .moves
                .iter_mut()
                .for_each(|lmove| match &mut lmove.amove {
                    Move::LogMove { activity }
                    | Move::ModelMove { activity, .. }
                    | Move::SynchronousMove { activity, .. } => {
                        translator.translate_activity_mut(activity)
                    }
                    Move::SilentMove { .. } => {}
                })
        });
        self.activity_key = to_activity_key.clone();
    }
}

#[derive(Clone, Debug)]
pub struct LTrace {
    moves: Vec<LMove>,
    trace_attributes: Attributes,
}

impl LTrace {
    pub fn len(&self) -> usize {
        self.moves.len()
    }

    pub fn is_empty(&self) -> bool {
        self.moves.is_empty()
    }

    pub fn get(&self, index: usize) -> Option<&LMove> {
        self.moves.get(index)
    }

    pub fn trace_attributes(&self) -> &Attributes {
        &self.trace_attributes
    }
}

impl From<(Vec<LMove>, Attributes)> for LTrace {
    fn from(value: (Vec<LMove>, Attributes)) -> Self {
        Self {
            moves: value.0,
            trace_attributes: value.1,
        }
    }
}

#[derive(Clone, Debug)]
pub struct LMove {
    amove: Move,
    resource: Option<Activity>,
    time: Option<DateTime<FixedOffset>>,
    event_attributes: Attributes,
}

impl LMove {
    pub fn amove(&self) -> Move {
        self.amove
    }

    pub fn activity(&self) -> Option<Activity> {
        match self.amove {
            Move::LogMove { activity }
            | Move::ModelMove { activity, .. }
            | Move::SynchronousMove { activity, .. } => Some(activity),
            Move::SilentMove { .. } => None,
        }
    }

    pub fn transition(&self) -> Option<usize> {
        match self.amove {
            Move::LogMove { .. } => None,
            Move::ModelMove { transition, .. }
            | Move::SynchronousMove { transition, .. }
            | Move::SilentMove { transition } => Some(transition),
        }
    }

    pub fn time(&self) -> Option<DateTime<FixedOffset>> {
        self.time
    }

    pub fn resource(&self) -> Option<Activity> {
        self.resource
    }
}

impl
    From<(
        Move,
        Attributes,
        Option<Activity>,
        Option<DateTime<FixedOffset>>,
    )> for LMove
{
    fn from(
        value: (
            Move,
            Attributes,
            Option<Activity>,
            Option<DateTime<FixedOffset>>,
        ),
    ) -> Self {
        Self {
            amove: value.0,
            resource: value.2,
            time: value.3,
            event_attributes: value.1,
        }
    }
}

#[cfg(any(test, doctest, feature = "testactivities"))]
impl TestActivityKey for LogOfAlignments {
    fn test_activity_key(&self) {
        self.traces.iter().for_each(|trace| {
            trace.moves.iter().for_each(|lmove| match lmove.amove {
                Move::LogMove { activity }
                | Move::ModelMove { activity, .. }
                | Move::SynchronousMove { activity, .. } => {
                    self.activity_key().assert_activity_is_of_key(&activity)
                }
                Move::SilentMove { .. } => {}
            });
        });
    }
}

#[cfg(test)]
mod tests {
    use ebi_activity_key::{HasActivityKey, TestActivityKey, TranslateActivityKey};

    use crate::{Executions, ProcessTreeMarkupLanguage};
    use std::fs;

    #[test]
    fn executions() {
        let fin = fs::read_to_string("testfiles/a-b.exs").unwrap();
        let exs = fin.parse::<Executions>().unwrap();

        println!("{}", exs);

        assert_eq!(exs.to_string() + "\n", fin);
    }

    #[test]
    fn translate() {
        let fin = fs::read_to_string("testfiles/a-b.exs").unwrap();
        let mut model1 = fin.parse::<Executions>().unwrap();

        let fin2 = fs::read_to_string("testfiles/aa-ab-ba.ptml").unwrap();
        let mut model2 = fin2.parse::<ProcessTreeMarkupLanguage>().unwrap();

        model1.translate_using_activity_key(model2.activity_key_mut());

        model2.test_activity_key();
        model1.test_activity_key();
    }
}
