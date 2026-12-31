use crate::{
    Attribute, EventLogCsv, NumberOfTraces,
    ebi_objects::event_log_event_attributes::EventLogEventAttributes,
    traits::event_attributes::EventAttributes,
};
use chrono::{DateTime, FixedOffset};
use ebi_activity_key::Activity;
use ebi_bpmn::ebi_arithmetic::Fraction;
use pastey::paste;

#[derive(Copy, Clone)]
enum LogWrapper<'a> {
    EventLogEventAttributes(&'a EventLogEventAttributes),
    EventLogCsv(&'a EventLogCsv),
}

impl<'a> LogWrapper<'a> {
    fn activity(&self, trace_index: usize, event_index: usize) -> Option<Activity> {
        match self {
            LogWrapper::EventLogEventAttributes(log) => {
                log.traces.get(trace_index)?.0.get(event_index).copied()
            }
            LogWrapper::EventLogCsv(log) => log.activity(trace_index, event_index),
        }
    }

    fn get_event_attribute_categorical(
        &self,
        trace_index: usize,
        event_index: usize,
        attribute: Attribute,
    ) -> Option<String> {
        match self {
            LogWrapper::EventLogEventAttributes(log) => {
                log.get_event_attribute_categorical(trace_index, event_index, attribute)
            }
            LogWrapper::EventLogCsv(log) => {
                log.get_event_attribute_categorical(trace_index, event_index, attribute)
            }
        }
    }

    fn get_event_attribute_numeric(
        &self,
        trace_index: usize,
        event_index: usize,
        attribute: Attribute,
    ) -> Option<Fraction> {
        match self {
            LogWrapper::EventLogEventAttributes(log) => {
                log.get_event_attribute_numeric(trace_index, event_index, attribute)
            }
            LogWrapper::EventLogCsv(log) => {
                log.get_event_attribute_numeric(trace_index, event_index, attribute)
            }
        }
    }

    fn get_event_attribute_time(
        &self,
        trace_index: usize,
        event_index: usize,
        attribute: Attribute,
    ) -> Option<DateTime<FixedOffset>> {
        match self {
            LogWrapper::EventLogEventAttributes(log) => {
                log.get_event_attribute_time(trace_index, event_index, attribute)
            }
            LogWrapper::EventLogCsv(log) => {
                log.get_event_attribute_time(trace_index, event_index, attribute)
            }
        }
    }
}

macro_rules! iterator {
    ($t:expr, $u:expr, $v:ty) => {
        paste! {
            pub struct [<$t EventAttributeIterator>]<'a> {
                log: LogWrapper<'a>,
                number_of_traces: usize,
                attribute: Attribute,
                next: usize,
            }

            impl<'a> Iterator for [<$t EventAttributeIterator>]<'a> {
                type Item = [<$t EventAttributeIteratorEvent>]<'a>;

                fn next(&mut self) -> Option<Self::Item> {
                    let result = if self.next < self.number_of_traces {
                        Some([<$t EventAttributeIteratorEvent>] {
                            log: self.log,
                            attribute: self.attribute,
                            trace: self.next,
                            next: 0,
                        })
                    } else {
                        None
                    };
                    self.next += 1;
                    result
                }
            }

            impl<'a> From<(&'a EventLogEventAttributes, Attribute)> for [<$t EventAttributeIterator>]<'a> {
                fn from(value: (&'a EventLogEventAttributes, Attribute)) -> Self {
                    Self {
                        log: LogWrapper::EventLogEventAttributes(value.0),
                        number_of_traces: value.0.number_of_traces(),
                        attribute: value.1,
                        next: 0,
                    }
                }
            }

            impl<'a> From<(&'a EventLogCsv, Attribute)> for [<$t EventAttributeIterator>]<'a> {
                fn from(value: (&'a EventLogCsv, Attribute)) -> Self {
                    Self {
                        log: LogWrapper::EventLogCsv(value.0),
                        number_of_traces: value.0.number_of_traces(),
                        attribute: value.1,
                        next: 0,
                    }
                }
            }

            pub struct [<$t EventAttributeIteratorEvent>]<'a> {
                log: LogWrapper<'a>,
                attribute: Attribute,
                trace: usize,
                next: usize,
            }

            impl<'a> Iterator for [<$t EventAttributeIteratorEvent>]<'a> {
                type Item = (Activity, Option<$v>);

                fn next(&mut self) -> Option<Self::Item> {
                    let activity = self.log.activity(self.trace, self.next)?;
                    let attribute_value = self.log.[<get_event_attribute_ $u >](self.trace, self.next, self.attribute);
                    self.next += 1;
                    Some((activity, attribute_value))
                }
            }
        }
    };
}

iterator!(Categorical, categorical, String);
iterator!(Numeric, numeric, Fraction);
iterator!(Time, time, DateTime<FixedOffset>);
