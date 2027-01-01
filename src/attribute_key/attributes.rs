use crate::{Attribute, AttributeKey, json::ToJson};
use anyhow::{Context, Result, anyhow};
use intmap::IntMap;
use process_mining::core::event_data::case_centric::AttributeValue;
use serde_json::{Map, Value};

pub type Attributes = IntMap<Attribute, AttributeValue>;

pub fn from_json(
    json_attributes: &Map<String, Value>,
    attribute_key: &mut AttributeKey,
) -> Result<Attributes> {
    let mut map = IntMap::new();
    for (attribute_name, json_attribute_value) in json_attributes.into_iter() {
        let attribute_value =
            AttributeKey::json_attribute_value2attribute_value(json_attribute_value.clone())
                .with_context(|| {
                    anyhow!(
                        "Could not transform attribute {} with value {} to XES.",
                        attribute_name,
                        json_attribute_value
                    )
                })?;
        let attribute = attribute_key.process_attribute_value(attribute_name, &attribute_value);
        map.insert(attribute, attribute_value);
    }
    Ok(map)
}

impl ToJson for Attributes {
    type T = AttributeKey;

    fn to_json(&self, attribute_key: &AttributeKey) -> Value {
        Value::Object(
            self.iter()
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
        )
    }
}
