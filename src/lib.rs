#![allow(clippy::needless_range_loop)]
#![allow(clippy::type_complexity)]
#![allow(clippy::too_many_arguments)]
#![deny(rustdoc::broken_intra_doc_links)]
#![deny(rustdoc::private_intra_doc_links)]
#![deny(rustdoc::invalid_html_tags)]
#![deny(rustdoc::bare_urls)]
#![doc = include_str!("../README.md")]

//! ## Sister crates
//!
//! Ebi has several sister crates:
//! 1. The crate [Ebi](https://docs.rs/ebi/latest/ebi/) contains the framework, surfaces (CLI and libraries for other languages), traits, documentation and manual.
//! 1. The crate [Ebi_objects](https://docs.rs/ebi_objects/latest/ebi_objects/) contains the logs, models and other object structs, as well as conversions between them.
//! 1. The crate [Ebi_bpmn](https://docs.rs/ebi_bpmn/latest/ebi_bpmn/) takes care of BPMN models.
//! 1. The crate [Ebi_arithmetic](https://docs.rs/ebi_arithmetic/latest/ebi_arithmetic/) contains exact and approximate arithmetic machinery.
//! 1. The crate [Ebi_activity_key](https://docs.rs/ebi_activity_key/latest/ebi_activity_key/) contains a string-deduplication abstraction.
//! 1. The crate [Ebi_optimisation](https://docs.rs/ebi_optimisation/latest/ebi_optimisation/) contains optimisation routines.
//! 1. The crate [Ebi_derive](https://docs.rs/ebi_derive/latest/ebi_derive/) contains derivation macros.

/// Attribute keys de-duplicate strings in attributes.
pub mod attribute_key {
    pub mod attribute;
    pub mod attribute_key_struct;
    pub mod attributes;
    pub mod data_type;
    pub mod has_attribute_key;
}

/// Lists of objects and types for the Ebi framework.
pub mod constants {
    pub mod ebi_object;
    pub mod ebi_object_type;
}

/// Conversions from objects into other objects.
pub mod conversions {
    pub mod to_business_process_model_and_notation;
    pub mod to_compressed_event_log;
    pub mod to_compressed_event_log_event_attributes;
    pub mod to_compressed_event_log_trace_attributes;
    pub mod to_compressed_event_log_xes;
    pub mod to_deterministic_finite_automaton;
    pub mod to_directly_follows_model;
    pub mod to_event_log;
    pub mod to_event_log_csv;
    pub mod to_event_log_event_attributes;
    pub mod to_event_log_ocel;
    pub mod to_event_log_python;
    pub mod to_event_log_trace_attributes;
    pub mod to_event_log_xes;
    pub mod to_executions;
    pub mod to_finite_language;
    pub mod to_finite_stochastic_language;
    pub mod to_finite_stochastic_partially_ordered_language;
    pub mod to_labelled_petri_net;
    pub mod to_language_of_alignments;
    pub mod to_lola_net;
    pub mod to_nondeterministic_finite_automaton;
    pub mod to_partially_ordered_workflow_language;
    pub mod to_petri_net_markup_language;
    pub mod to_process_tree;
    pub mod to_stochastic_deterministic_finite_automaton;
    pub mod to_stochastic_directly_follows_model;
    pub mod to_stochastic_labelled_petri_net;
    pub mod to_stochastic_language_of_alignments;
    pub mod to_stochastic_nondeterministic_finite_automaton;
    pub mod to_stochastic_process_tree;
}

#[doc(hidden)]
/// Object structs.
pub mod ebi_objects {
    pub mod business_process_model_and_notation;
    pub mod compressed_event_log;
    pub mod compressed_event_log_event_attributes;
    pub mod compressed_event_log_trace_attributes;
    pub mod compressed_event_log_xes;
    pub mod deterministic_finite_automaton;
    pub mod directly_follows_graph;
    pub mod directly_follows_model;
    pub mod event_log;
    pub mod event_log_csv;
    pub mod event_log_event_attributes;
    pub mod event_log_ocel;
    pub mod event_log_python;
    pub mod event_log_trace_attributes;
    pub mod event_log_xes;
    pub mod executions;
    pub mod finite_language;
    pub mod finite_stochastic_language;
    pub mod finite_stochastic_partially_ordered_language;
    pub mod labelled_petri_net;
    pub mod language_of_alignments;
    pub mod log_of_alignments;
    pub mod lola_net;
    pub mod nondeterministic_finite_automaton;
    pub mod partially_ordered_workflow_language;
    pub mod petri_net_markup_language;
    pub mod portable_document_format;
    pub mod portable_network_graphics;

    /// A process tree is a block-structured process model.
    pub mod process_tree;
    pub mod process_tree_markup_language;
    pub mod scalable_vector_graphics;
    pub mod stochastic_business_process_model_and_notation;
    pub mod stochastic_deterministic_finite_automaton;
    pub mod stochastic_directly_follows_model;
    pub mod stochastic_labelled_petri_net;
    pub mod stochastic_language_of_alignments;
    pub mod stochastic_nondeterministic_finite_automaton;
    pub mod stochastic_process_tree;
}

/// Dedicated iterators for event logs.
pub mod iterators {
    pub mod event_attribute_iterator;
    pub mod parallel_ref_probability_trace_iterator;
    pub mod parallel_ref_trace_iterator;
    pub mod parallel_trace_iterator;
    pub mod ref_trace_iterator;
    pub mod trace_attribute_iterator;
    pub mod trace_iterator;
}

/// Common traits.
pub mod traits {
    pub mod attributes;
    pub mod automaton_semantics;
    pub mod event_attribute_iterators;
    pub mod event_attributes;
    pub mod exportable;
    pub mod graphable;
    pub mod importable;
    pub mod infoable;
    pub mod number_of_traces;
    pub mod start_end_activities;
    pub mod stochastic_automaton_semantics;
    pub mod trace_attribute_iterators;
    pub mod trace_attributes;
    pub mod trace_iterators;
}

/// Functions to read values from JSON structures in type-safe ways.
pub mod json;
mod line_reader;
pub mod strongly_connected_components;
pub mod tests;

pub use crate::attribute_key::attribute::Attribute;
pub use crate::attribute_key::attribute_key_struct::AttributeKey;
pub use crate::attribute_key::attributes::Attributes;
pub use crate::attribute_key::data_type::DataType;
pub use crate::constants::ebi_object::EbiObject;
pub use crate::constants::ebi_object_type::EbiObjectType;
pub use crate::traits::automaton_semantics::*;
pub use crate::traits::exportable::Exportable;
pub use crate::traits::graphable::Graphable;
pub use crate::traits::importable::Importable;
pub use crate::traits::infoable::Infoable;
pub use crate::traits::number_of_traces::NumberOfTraces;
pub use crate::traits::stochastic_automaton_semantics::*;
pub use crate::traits::trace_attribute_iterators::*;
pub use crate::traits::trace_attributes::*;
pub use crate::traits::trace_iterators::*;
pub use ebi_activity_key::Activity;
pub use ebi_activity_key::ActivityKey;
pub use ebi_activity_key::ActivityKeyTranslator;
pub use ebi_activity_key::HasActivityKey;
pub use ebi_activity_key::TranslateActivityKey;
pub use ebi_bpmn::BusinessProcessModelAndNotation;
pub use ebi_bpmn::StochasticBusinessProcessModelAndNotation;
pub use ebi_objects::compressed_event_log::CompressedEventLog;
pub use ebi_objects::compressed_event_log_trace_attributes::CompressedEventLogTraceAttributes;
pub use ebi_objects::compressed_event_log_xes::CompressedEventLogXes;
pub use ebi_objects::deterministic_finite_automaton::DeterministicFiniteAutomaton;
pub use ebi_objects::directly_follows_graph::DirectlyFollowsGraph;
pub use ebi_objects::directly_follows_model::DirectlyFollowsModel;
pub use ebi_objects::event_log::EventLog;
pub use ebi_objects::event_log_csv::EventLogCsv;
pub use ebi_objects::event_log_event_attributes::EventLogEventAttributes;
pub use ebi_objects::event_log_ocel::EventLogOcel;
pub use ebi_objects::event_log_python::EventLogPython;
pub use ebi_objects::event_log_trace_attributes::EventLogTraceAttributes;
pub use ebi_objects::event_log_xes::EventLogXes;
pub use ebi_objects::executions::Executions;
pub use ebi_objects::finite_language::FiniteLanguage;
pub use ebi_objects::finite_language::semantics::LangState;
pub use ebi_objects::finite_stochastic_language::FiniteStochasticLanguage;
pub use ebi_objects::finite_stochastic_partially_ordered_language::FiniteStochasticPartiallyOrderedLanguage;
pub use ebi_objects::finite_stochastic_partially_ordered_language::semantics::FspolangMarking;
pub use ebi_objects::labelled_petri_net::LabelledPetriNet;
pub use ebi_objects::labelled_petri_net::TransitionIndex;
pub use ebi_objects::labelled_petri_net::semantics::marking::{LPNMarking, Marking};
pub use ebi_objects::language_of_alignments::LanguageOfAlignments;
pub use ebi_objects::language_of_alignments::Move;
pub use ebi_objects::log_of_alignments::LogOfAlignments;
pub use ebi_objects::lola_net::LolaNet;
pub use ebi_objects::nondeterministic_finite_automaton::NondeterministicFiniteAutomaton;
pub use ebi_objects::partially_ordered_workflow_language::{
    PartiallyOrderedWorkflowLanguage, PowlNode,
};
pub use ebi_objects::petri_net_markup_language::PetriNetMarkupLanguage;
pub use ebi_objects::portable_document_format::PortableDocumentFormat;
pub use ebi_objects::portable_network_graphics::PortableNetworkGraphics;
pub use ebi_objects::process_tree::ProcessTree;
pub use ebi_objects::process_tree::TreeNode;
pub use ebi_objects::process_tree::TreeOperator;
pub use ebi_objects::process_tree::semantics::NodeState;
pub use ebi_objects::process_tree::semantics::TreeMarking;
pub use ebi_objects::process_tree_markup_language::ProcessTreeMarkupLanguage;
pub use ebi_objects::scalable_vector_graphics::ScalableVectorGraphics;
pub use ebi_objects::stochastic_deterministic_finite_automaton::StochasticDeterministicFiniteAutomaton;
pub use ebi_objects::stochastic_directly_follows_model::StochasticDirectlyFollowsModel;
pub use ebi_objects::stochastic_labelled_petri_net::StochasticLabelledPetriNet;
pub use ebi_objects::stochastic_language_of_alignments::StochasticLanguageOfAlignments;
pub use ebi_objects::stochastic_nondeterministic_finite_automaton::StochasticNondeterministicFiniteAutomaton;
pub use ebi_objects::stochastic_process_tree::StochasticProcessTree;
pub use traits::importable::ImporterParameter;

pub use ebi_activity_key;
pub use ebi_arithmetic::anyhow;
pub use ebi_arithmetic::malachite;
pub use ebi_arithmetic::rand;
pub use ebi_bpmn;
pub use ebi_bpmn::ebi_arithmetic;
pub use ebi_derive;
