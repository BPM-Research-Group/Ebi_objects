use crate::Attribute;
use chrono::{DateTime, FixedOffset};
use ebi_bpmn::ebi_arithmetic::Fraction;
use intmap::IntMap;
use process_mining::core::event_data::case_centric::AttributeValue;
use uuid::Timestamp;

pub trait EventAttributes {
    /// Returns a list of all event attributes that appear in the log.
    fn event_attributes(&self) -> &IntMap<Attribute, ()>;

    /// Return a map of event attributes for the given trace and event, if it exists.
    /// This is an expensive operation, as the returned values are cloned.
    fn get_event_attributes(
        &self,
        trace_index: usize,
        event_index: usize,
    ) -> Option<IntMap<Attribute, AttributeValue>>;

    fn get_event_attribute_categorical(
        &self,
        trace_index: usize,
        event_index: usize,
        attribute: Attribute,
    ) -> Option<String>;

    fn get_event_attribute_time(
        &self,
        trace_index: usize,
        event_index: usize,
        attribute: Attribute,
    ) -> Option<DateTime<FixedOffset>>;

    fn get_event_attribute_numeric(
        &self,
        trace_index: usize,
        event_index: usize,
        attribute: Attribute,
    ) -> Option<Fraction>;

    /// Returns the resource of the given event, if the event and the trace exist, it has a resource attribute, and the attribute was declared correctly on import.
    fn get_event_resource(&self, trace_index: usize, event_index: usize) -> Option<&String>;

    /// Returns the time of the given event, if the event and the trace exist, it has a time-parseable attribute, and the attribute was declared correctly on import.
    fn get_event_time<'a>(
        &'a self,
        trace_index: usize,
        event_index: usize,
    ) -> Option<TimeStamp<'a>>;
}

pub enum TimeStamp<'a> {
    Owned(DateTime<FixedOffset>),
    Ref(&'a DateTime<FixedOffset>),
}

impl<'a> Clone for TimeStamp<'a> {
    fn clone(&self) -> Self {
        match self {
            Self::Owned(arg0) => Self::Owned(arg0.clone()),
            Self::Ref(arg0) => Self::Owned((*arg0).clone()),
        }
    }
}

impl<'a> Into<DateTime<FixedOffset>> for TimeStamp<'a> {
    fn into(self) -> DateTime<FixedOffset> {
        match self {
            TimeStamp::Owned(date_time) => date_time,
            TimeStamp::Ref(date_time) => date_time.clone(),
        }
    }
}
