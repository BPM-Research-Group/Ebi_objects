use crate::{
    Attribute, AttributeKey, Exportable, Importable, Infoable,
    constants::ebi_object::EbiObject,
    json,
    traits::importable::{ImporterParameter, ImporterParameterValues, from_string},
};
use anyhow::{Context, anyhow};
use chrono::{DateTime, FixedOffset};
use ebi_activity_key::{Activity, ActivityKey, ActivityKeyTranslator, TranslateActivityKey};
#[cfg(any(test, doctest, feature = "testactivities"))]
use ebi_activity_key::{HasActivityKey, TestActivityKey};
use ebi_bpmn::ebi_arithmetic::{Fraction, anyhow::Result};
use ebi_derive::ActivityKey;
use intmap::IntMap;
use process_mining::core::event_data::case_centric::AttributeValue;
use serde_json::{Number, Value, json};
use std::{
    fmt::{self, Display},
    io::BufRead,
};

pub const JSON_KEY_TRACE: &str = "trace";
pub const JSON_KEY_MOVE_INDEX: &str = "move_index";
pub const JSON_KEY_EXECUTIONS: &str = "executions";
pub const JSON_KEY_ACTIVITY: &str = "activity";
pub const JSON_KEY_ALSO_IN_LOG: &str = "also_in_log";
pub const JSON_KEY_FIRED_TRANSITION: &str = "fired_transition";
pub const JSON_KEY_OTHER_ENABLED_TRANSITIONS: &str = "other_enabled_transitions";
pub const JSON_KEY_MOVE_INDEX_OF_ENABLEMENT: &str = "move_index_of_enablement";
pub const JSON_KEY_TIME_OF_ENABLEMENT: &str = "time_of_enablement";
pub const JSON_KEY_TIME_OF_EXECUTION: &str = "time_of_execution";
pub const JSON_KEY_RESOURCE: &str = "resource";
pub const JSON_KEY_RESOURCE_UTILISATION_FIRED_TRANSITION: &str =
    "resource_utilisation_fired_transition";
pub const JSON_KEY_RESOURCE_UTILISATION_OTHER_ENABLED_TRANSITIONS: &str =
    "other_enabled_transitions_resource_utilisation";
pub const JSON_KEY_EVENT_ATTRIBUTES: &str = "event_attributes";

#[derive(Clone, ActivityKey)]
pub struct Executions {
    pub(crate) activity_key: ActivityKey,
    pub resource_key: ActivityKey,
    pub attribute_key: AttributeKey,
    pub executions: Vec<Execution>,
}

impl TranslateActivityKey for Executions {
    fn translate_using_activity_key(&mut self, to_activity_key: &mut ActivityKey) {
        let translator = ActivityKeyTranslator::new(&self.activity_key, to_activity_key);

        self.executions.iter_mut().for_each(|execution| {
            if let Some(activity) = &mut execution.activity {
                translator.translate_activity_mut(activity);
            }
        });

        self.activity_key = to_activity_key.clone();
    }
}

impl Importable for Executions {
    const FILE_FORMAT_SPECIFICATION_LATEX: &str = "An executions file is a JSON structure, of which the root is an object with one element called `executions`.
    This is a list of executions, where each execution contains:
    \\begin{itemize}
        \\item The trace.
        \\item The index of the move within the trace.
        \\item An activity label (may be null).
        \\item Whether the transition was also in the log (true = synchronous move, false = model move or silent move).
        \\item The index of the transition that fired.
        \\item A list of other enabled transitions.
        \\item The name of the resource of the execution (may be null).
        \\item The index of the move that enabled the execution (may be null).
        \\item The time of execution (may be null). In case of a model move, contains the time of the next synchronous or log move.
        \\item The resource utilisation of the transition that fired.
        \\item A list of the resource utilisation for each other enabled transition.
    \\end{itemize} 
    The executions should be sorted in order of increasing execution time; the position of missing execution timestamps is arbitrary.
    
    For instance:
    \\lstinputlisting[language=ebilines, style=boxed]{../testfiles/a-b.exs}";

    const IMPORTER_PARAMETERS: &[ImporterParameter] = &[];

    fn import_as_object(
        reader: &mut dyn BufRead,
        parameter_values: &ImporterParameterValues,
    ) -> Result<EbiObject> {
        Ok(EbiObject::Executions(Self::import(
            reader,
            parameter_values,
        )?))
    }

    fn import(reader: &mut dyn BufRead, _: &ImporterParameterValues) -> Result<Self>
    where
        Self: Sized,
    {
        let json: Value = serde_json::from_reader(reader)?;
        let json_executions = json::read_field_list(&json, JSON_KEY_EXECUTIONS)
            .with_context(|| anyhow!("Could not read list named `{}`.", JSON_KEY_EXECUTIONS))?;

        let mut activity_key = ActivityKey::default();
        let mut resource_key = ActivityKey::default();
        let mut attribute_key = AttributeKey::default();
        let mut executions = Vec::with_capacity(json_executions.len());

        for (execution_i, json_execution) in json_executions.iter().enumerate() {
            //trace
            let trace =
                json::read_field_index(json_execution, JSON_KEY_TRACE).with_context(|| {
                    anyhow!(
                        "Could not read what trace contained execution {}.",
                        execution_i
                    )
                })?;

            //move index
            let move_index = json::read_field_index(json_execution, JSON_KEY_MOVE_INDEX)
                .with_context(|| {
                    anyhow!(
                        "Could not read the move index of execution {}.",
                        execution_i
                    )
                })?;

            //activity
            let activity = json::read_field_string_or_null(json_execution, "activity")
                .with_context(|| anyhow!("Could not reach activity of execution {}.", execution_i))?
                .map(|activity| activity_key.label_to_activity(&activity));

            //also in log
            let also_in_log = json::read_field_bool(json_execution, JSON_KEY_ALSO_IN_LOG)
                .with_context(|| {
                    anyhow!(
                        "Could not read whether execution {} was also in the log.",
                        execution_i
                    )
                })?;

            //fired transition
            let fired_transition =
                json::read_field_index(json_execution, JSON_KEY_FIRED_TRANSITION).with_context(
                    || {
                        anyhow!(
                            "Could not read what transition fired for execution {}.",
                            execution_i
                        )
                    },
                )?;

            //enabled transitions
            let json_enabled =
                json::read_field_list(json_execution, JSON_KEY_OTHER_ENABLED_TRANSITIONS)
                    .with_context(|| {
                        anyhow!(
                            "Enabled transitions are missing for execution {}.",
                            execution_i
                        )
                    })?;
            let mut other_enabled_transitions = Vec::with_capacity(json_enabled.len());
            for (enabledd_i, json_enabledd) in json_enabled.iter().enumerate() {
                other_enabled_transitions.push(json::read_index(json_enabledd).with_context(
                    || {
                        anyhow!(
                            "Could not read enabled transition {} of execution {}.",
                            enabledd_i,
                            execution_i
                        )
                    },
                )?);
            }

            //move index of enablement
            let move_index_of_enablement =
                json::read_field_index_or_null(json_execution, JSON_KEY_MOVE_INDEX_OF_ENABLEMENT)
                    .with_context(|| {
                    anyhow!(
                        "Could not read the move index of enablement of execution {}.",
                        execution_i
                    )
                })?;

            //time of execution
            let time_of_execution =
                json::read_field_time_or_null(json_execution, JSON_KEY_TIME_OF_EXECUTION)
                    .with_context(|| {
                        anyhow!(
                            "Could not read time of execution of execution {}.",
                            execution_i
                        )
                    })?;

            //resource
            let resource = json::read_field_string_or_null(json_execution, JSON_KEY_RESOURCE)
                .with_context(|| anyhow!("Could not read resource of execution {}.", execution_i))?
                .map(|resource| resource_key.label_to_activity(&resource));

            let resource_utilisation_fired_transition = json::read_field_fraction_or_null(
                json_execution,
                JSON_KEY_RESOURCE_UTILISATION_FIRED_TRANSITION,
            )
            .with_context(|| {
                anyhow!(
                    "Could not read resource utilisation of fired execution {}.",
                    execution_i
                )
            })?;

            //utilisation of enabled transitions
            let json_utilisation_enabled = json::read_field_list(
                json_execution,
                JSON_KEY_RESOURCE_UTILISATION_OTHER_ENABLED_TRANSITIONS,
            )
            .with_context(|| {
                anyhow!(
                    "Resource utilisation of enabled transitions are missing for execution {}.",
                    execution_i
                )
            })?;
            let mut resource_utilisation_other_enabled_transitions =
                Vec::with_capacity(json_utilisation_enabled.len());
            for (enabledd_i, json_enabledd) in json_utilisation_enabled.iter().enumerate() {
                resource_utilisation_other_enabled_transitions.push(
                    json::read_fraction_or_null(json_enabledd).with_context(|| {
                        anyhow!(
                            "Could not read utilisation of enabled transition {} of execution {}.",
                            enabledd_i,
                            execution_i
                        )
                    })?,
                );
            }

            //event attributes
            let json_event_attributes =
                json::read_field_object_or_null(json_execution, JSON_KEY_EVENT_ATTRIBUTES)
                    .with_context(|| {
                        anyhow!(
                            "Event attributes of enabled transitions are missing for execution {}.",
                            execution_i
                        )
                    })?;
            let event_attributes = if let Some(json_event_attributes) = json_event_attributes {
                let mut map = IntMap::new();
                for (attribute_name, json_attribute_value) in json_event_attributes.into_iter() {
                    let attribute_value = AttributeKey::json_attribute_value2attribute_value(
                        json_attribute_value.clone(),
                    )
                    .with_context(|| {
                        anyhow!(
                            "Could not transform attribute {} with value {} to XES",
                            attribute_name,
                            json_attribute_value
                        )
                    })?;
                    let attribute =
                        attribute_key.process_attribute_value(attribute_name, &attribute_value);
                    map.insert(attribute, attribute_value);
                }
                Some(map)
            } else {
                None
            };

            executions.push(Execution {
                trace,
                move_index,
                activity,
                also_in_log,
                fired_transition,
                other_enabled_transitions,
                move_index_of_enablement,
                time_of_execution,
                event_attributes,
                resource,
                resource_utilisation_fired_transition,
                resource_utilisation_other_enabled_transitions,
            });
        }

        Ok((activity_key, resource_key, attribute_key, executions).into())
    }
}
from_string!(Executions);

impl Infoable for Executions {
    fn info(&self, f: &mut impl std::io::Write) -> Result<()> {
        writeln!(f, "Number of executions\t\t{}", self.executions.len())?;

        Ok(writeln!(f)?)
    }
}

impl Display for Executions {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let mut json_executions = Vec::with_capacity(self.executions.len());
        for execution in &self.executions {
            json_executions.push(execution.to_json(
                &self.activity_key,
                &self.resource_key,
                &self.attribute_key,
            ));
        }
        let mut json = serde_json::Map::new();
        json.insert(
            JSON_KEY_EXECUTIONS.to_string(),
            serde_json::Value::Array(json_executions),
        );
        let json = Value::Object(json);
        write!(f, "{}", serde_json::to_string_pretty(&json).unwrap())
    }
}

impl Exportable for Executions {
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

#[derive(Clone, Debug)]
pub struct Execution {
    pub trace: usize,
    pub move_index: usize,
    pub activity: Option<Activity>,
    pub also_in_log: bool,
    pub fired_transition: usize,
    pub other_enabled_transitions: Vec<usize>,
    pub move_index_of_enablement: Option<usize>,
    pub time_of_execution: Option<DateTime<FixedOffset>>,
    pub resource: Option<Activity>,
    pub resource_utilisation_fired_transition: Option<Fraction>,
    pub resource_utilisation_other_enabled_transitions: Vec<Option<Fraction>>,
    pub event_attributes: Option<IntMap<Attribute, AttributeValue>>,
}

impl Execution {
    fn to_json(
        &self,
        activity_key: &ActivityKey,
        resource_key: &ActivityKey,
        attribute_key: &AttributeKey,
    ) -> Value {
        let mut json_execution = serde_json::Map::new();

        //trace
        json_execution.insert(JSON_KEY_TRACE.to_string(), json!(self.trace));

        //move index
        json_execution.insert(JSON_KEY_MOVE_INDEX.to_string(), json!(self.move_index));

        //activity
        json_execution.insert(
            JSON_KEY_ACTIVITY.to_string(),
            if let Some(activity) = self.activity {
                Value::String(activity_key.activity_to_label(&activity).to_string())
            } else {
                Value::Null
            },
        );

        //also in log
        json_execution.insert(
            JSON_KEY_ALSO_IN_LOG.to_string(),
            Value::Bool(self.also_in_log),
        );

        //fired transition
        json_execution.insert(
            JSON_KEY_FIRED_TRANSITION.to_string(),
            json!(self.fired_transition),
        );

        //enabled transitions
        json_execution.insert(
            JSON_KEY_OTHER_ENABLED_TRANSITIONS.to_string(),
            Value::Array(
                self.other_enabled_transitions
                    .iter()
                    .map(|i| Value::Number(Number::from_u128(*i as u128).unwrap()))
                    .collect(),
            ),
        );

        //move index of enablement
        json_execution.insert(
            JSON_KEY_MOVE_INDEX_OF_ENABLEMENT.to_string(),
            json!(self.move_index_of_enablement),
        );

        //time of execution
        json_execution.insert(
            JSON_KEY_TIME_OF_EXECUTION.to_string(),
            if let Some(time) = self.time_of_execution {
                Value::String(time.to_string())
            } else {
                Value::Null
            },
        );

        //resource
        json_execution.insert(
            JSON_KEY_RESOURCE.to_string(),
            if let Some(resource) = self.resource {
                Value::String(resource_key.activity_to_label(&resource).to_string())
            } else {
                Value::Null
            },
        );

        //resource utilisation
        json_execution.insert(
            JSON_KEY_RESOURCE_UTILISATION_FIRED_TRANSITION.to_string(),
            if let Some(resource_utilisation) = &self.resource_utilisation_fired_transition {
                Value::String(format!("{}", resource_utilisation))
            } else {
                Value::Null
            },
        );

        //resource utilisation of other enabled transitions
        json_execution.insert(
            JSON_KEY_RESOURCE_UTILISATION_OTHER_ENABLED_TRANSITIONS.to_string(),
            Value::Array(
                self.resource_utilisation_other_enabled_transitions
                    .iter()
                    .map(|i| {
                        if let Some(resource_utilisation) = i {
                            Value::String(format!("{}", resource_utilisation))
                        } else {
                            Value::Null
                        }
                    })
                    .collect(),
            ),
        );

        //event attributes
        if let Some(event_attributes) = &self.event_attributes {
            json_execution.insert(
                JSON_KEY_EVENT_ATTRIBUTES.to_string(),
                Value::Object(
                    event_attributes
                        .iter()
                        .map(|(attribute, value)| {
                            //name
                            let name = attribute_key
                                .attribute_to_label(attribute)
                                .unwrap()
                                .to_string();

                            //value
                            let value = Value::String(value.to_string());
                            (name, value)
                        })
                        .collect::<serde_json::Map<_, _>>(),
                ),
            );
        } else {
            json_execution.insert(JSON_KEY_EVENT_ATTRIBUTES.to_string(), Value::Null);
        }

        Value::Object(json_execution)
    }
}

impl Display for Execution {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{:?}", self)
    }
}

#[cfg(any(test, doctest, feature = "testactivities"))]
impl TestActivityKey for Executions {
    fn test_activity_key(&self) {
        self.executions.iter().for_each(|execution| {
            if let Some(activity) = execution.activity {
                self.activity_key().assert_activity_is_of_key(&activity)
            }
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
