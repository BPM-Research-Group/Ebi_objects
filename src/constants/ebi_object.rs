use crate::{
    BusinessProcessModelAndNotation, EventLogPython, EventLogTraceAttributes, LogOfAlignments,
    NondeterministicFiniteAutomaton, PortableDocumentFormat, PortableNetworkGraphics, ProcessTree,
    StochasticNondeterministicFiniteAutomaton,
    constants::ebi_object_type::EbiObjectType,
    ebi_objects::{
        deterministic_finite_automaton::DeterministicFiniteAutomaton,
        directly_follows_graph::DirectlyFollowsGraph, directly_follows_model::DirectlyFollowsModel,
        event_log::EventLog, event_log_csv::EventLogCsv,
        event_log_event_attributes::EventLogEventAttributes, event_log_ocel::EventLogOcel,
        event_log_xes::EventLogXes, executions::Executions, finite_language::FiniteLanguage,
        finite_stochastic_language::FiniteStochasticLanguage,
        finite_stochastic_partially_ordered_language::FiniteStochasticPartiallyOrderedLanguage,
        labelled_petri_net::LabelledPetriNet, language_of_alignments::LanguageOfAlignments,
        partially_ordered_workflow_language::PartiallyOrderedWorkflowLanguage,
        scalable_vector_graphics::ScalableVectorGraphics,
        stochastic_deterministic_finite_automaton::StochasticDeterministicFiniteAutomaton,
        stochastic_directly_follows_model::StochasticDirectlyFollowsModel,
        stochastic_labelled_petri_net::StochasticLabelledPetriNet,
        stochastic_language_of_alignments::StochasticLanguageOfAlignments,
        stochastic_process_tree::StochasticProcessTree,
    },
    traits::infoable::Infoable,
};
use anyhow::Result;
#[cfg(any(test, doctest, feature = "testactivities"))]
use ebi_activity_key::TestActivityKey;
use ebi_bpmn::StochasticBusinessProcessModelAndNotation;
use std::fmt::Display;

#[derive(Clone)]
pub enum EbiObject {
    BusinessProcessModelAndNotation(BusinessProcessModelAndNotation),
    DeterministicFiniteAutomaton(DeterministicFiniteAutomaton),
    DirectlyFollowsGraph(DirectlyFollowsGraph),
    DirectlyFollowsModel(DirectlyFollowsModel),
    Executions(Executions),
    EventLog(EventLog),
    EventLogCsv(EventLogCsv),
    EventLogEventAttributes(EventLogEventAttributes),
    EventLogOcel(EventLogOcel),
    EventLogPython(EventLogPython),
    EventLogTraceAttributes(EventLogTraceAttributes),
    EventLogXes(EventLogXes),
    FiniteLanguage(FiniteLanguage),
    FiniteStochasticLanguage(FiniteStochasticLanguage),
    FiniteStochasticPartiallyOrderedLanguage(FiniteStochasticPartiallyOrderedLanguage),
    LabelledPetriNet(LabelledPetriNet),
    LanguageOfAlignments(LanguageOfAlignments),
    LogOfAlignments(LogOfAlignments),
    NondeterministicFiniteAutomaton(NondeterministicFiniteAutomaton),
    PartiallyOrderedWorkflowLanguage(PartiallyOrderedWorkflowLanguage),
    PortableDocumentFormat(PortableDocumentFormat),
    PortableNetworkGraphics(PortableNetworkGraphics),
    ProcessTree(ProcessTree),
    ScalableVectorGraphics(ScalableVectorGraphics),
    StochasticBusinessProcessModelAndNotation(StochasticBusinessProcessModelAndNotation),
    StochasticDeterministicFiniteAutomaton(StochasticDeterministicFiniteAutomaton),
    StochasticDirectlyFollowsModel(StochasticDirectlyFollowsModel),
    StochasticLabelledPetriNet(StochasticLabelledPetriNet),
    StochasticLanguageOfAlignments(StochasticLanguageOfAlignments),
    StochasticNondeterministicFiniteAutomaton(StochasticNondeterministicFiniteAutomaton),
    StochasticProcessTree(StochasticProcessTree),
}

impl EbiObject {
    pub fn get_type(&self) -> EbiObjectType {
        match self {
            EbiObject::BusinessProcessModelAndNotation(_) => {
                EbiObjectType::BusinessProcessModelAndNotation
            }
            EbiObject::StochasticBusinessProcessModelAndNotation(_) => {
                EbiObjectType::StochasticBusinessProcessModelAndNotation
            }
            EbiObject::LabelledPetriNet(_) => EbiObjectType::LabelledPetriNet,
            EbiObject::StochasticLabelledPetriNet(_) => EbiObjectType::StochasticLabelledPetriNet,
            EbiObject::StochasticDeterministicFiniteAutomaton(_) => {
                EbiObjectType::StochasticDeterministicFiniteAutomaton
            }
            EbiObject::StochasticNondeterministicFiniteAutomaton(_) => {
                EbiObjectType::StochasticNondeterministicFiniteAutomaton
            }
            EbiObject::NondeterministicFiniteAutomaton(_) => {
                EbiObjectType::NondeterministicFiniteAutomaton
            }
            EbiObject::EventLog(_) => EbiObjectType::EventLog,
            EbiObject::EventLogCsv(_) => EbiObjectType::EventLogCsv,
            EbiObject::EventLogEventAttributes(_) => EbiObjectType::EventLogEventAttributes,
            EbiObject::EventLogOcel(_) => EbiObjectType::EventLogOcel,
            EbiObject::EventLogPython(_) => EbiObjectType::EventLogPython,
            EbiObject::EventLogTraceAttributes(_) => EbiObjectType::EventLogTraceAttributes,
            EbiObject::EventLogXes(_) => EbiObjectType::EventLogXes,
            EbiObject::FiniteLanguage(_) => EbiObjectType::FiniteLanguage,
            EbiObject::FiniteStochasticLanguage(_) => EbiObjectType::FiniteStochasticLanguage,
            EbiObject::FiniteStochasticPartiallyOrderedLanguage(_) => {
                EbiObjectType::FiniteStochasticPartiallyOrderedLanguage
            }
            EbiObject::DirectlyFollowsModel(_) => EbiObjectType::DirectlyFollowsModel,
            EbiObject::StochasticDirectlyFollowsModel(_) => {
                EbiObjectType::StochasticDirectlyFollowsModel
            }
            EbiObject::LanguageOfAlignments(_) => EbiObjectType::LanguageOfAlignments,
            EbiObject::LogOfAlignments(_) => EbiObjectType::LogOfAlignments,

            EbiObject::StochasticLanguageOfAlignments(_) => {
                EbiObjectType::StochasticLanguageOfAlignments
            }
            EbiObject::DeterministicFiniteAutomaton(_) => {
                EbiObjectType::DeterministicFiniteAutomaton
            }
            EbiObject::ProcessTree(_) => EbiObjectType::ProcessTree,
            EbiObject::StochasticProcessTree(_) => EbiObjectType::StochasticProcessTree,
            EbiObject::Executions(_) => EbiObjectType::Executions,
            EbiObject::DirectlyFollowsGraph(_) => EbiObjectType::DirectlyFollowsGraph,
            EbiObject::ScalableVectorGraphics(_) => EbiObjectType::ScalableVectorGraphics,
            EbiObject::PortableDocumentFormat(_) => EbiObjectType::PortableDocumentFormat,
            EbiObject::PortableNetworkGraphics(_) => EbiObjectType::PortableNetworkGraphics,
            EbiObject::PartiallyOrderedWorkflowLanguage(_) => {
                EbiObjectType::PartiallyOrderedWorkflowLanguage
            }
        }
    }
}

impl Display for EbiObject {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            EbiObject::BusinessProcessModelAndNotation(o) => write!(f, "{}", o),
            EbiObject::NondeterministicFiniteAutomaton(o) => write!(f, "{}", o),
            EbiObject::StochasticBusinessProcessModelAndNotation(o) => write!(f, "{}", o),
            EbiObject::LabelledPetriNet(o) => write!(f, "{}", o),
            EbiObject::StochasticLabelledPetriNet(o) => write!(f, "{}", o),
            EbiObject::StochasticDeterministicFiniteAutomaton(o) => write!(f, "{}", o),
            EbiObject::StochasticNondeterministicFiniteAutomaton(o) => write!(f, "{}", o),
            EbiObject::EventLog(o) => write!(f, "{}", o),
            EbiObject::EventLogCsv(o) => write!(f, "{}", o),
            EbiObject::EventLogEventAttributes(o) => write!(f, "{}", o),
            EbiObject::EventLogOcel(o) => write!(f, "{}", o),
            EbiObject::EventLogPython(o) => write!(f, "{}", o),
            EbiObject::EventLogTraceAttributes(o) => write!(f, "{}", o),
            EbiObject::EventLogXes(o) => write!(f, "{}", o),
            EbiObject::FiniteLanguage(o) => write!(f, "{}", o),
            EbiObject::FiniteStochasticLanguage(o) => write!(f, "{}", o),
            EbiObject::FiniteStochasticPartiallyOrderedLanguage(o) => write!(f, "{}", o),
            EbiObject::DirectlyFollowsModel(o) => write!(f, "{}", o),
            EbiObject::StochasticDirectlyFollowsModel(o) => write!(f, "{}", o),
            EbiObject::LanguageOfAlignments(o) => write!(f, "{}", o),
            EbiObject::LogOfAlignments(o) => write!(f, "{}", o),
            EbiObject::StochasticLanguageOfAlignments(o) => write!(f, "{}", o),
            EbiObject::DeterministicFiniteAutomaton(o) => write!(f, "{}", o),
            EbiObject::ProcessTree(o) => write!(f, "{}", o),
            EbiObject::StochasticProcessTree(o) => write!(f, "{}", o),
            EbiObject::Executions(o) => write!(f, "{}", o),
            EbiObject::DirectlyFollowsGraph(o) => write!(f, "{}", o),
            EbiObject::ScalableVectorGraphics(o) => write!(f, "{}", o),
            EbiObject::PortableDocumentFormat(o) => write!(f, "{}", o),
            EbiObject::PortableNetworkGraphics(o) => write!(f, "{}", o),
            EbiObject::PartiallyOrderedWorkflowLanguage(o) => write!(f, "{}", o),
        }
    }
}

impl Infoable for EbiObject {
    fn info(&self, f: &mut impl std::io::Write) -> Result<()> {
        match self {
            EbiObject::BusinessProcessModelAndNotation(o) => o.info(f),
            EbiObject::NondeterministicFiniteAutomaton(o) => o.info(f),
            EbiObject::StochasticBusinessProcessModelAndNotation(o) => o.info(f),
            EbiObject::LabelledPetriNet(o) => o.info(f),
            EbiObject::StochasticLabelledPetriNet(o) => o.info(f),
            EbiObject::StochasticDeterministicFiniteAutomaton(o) => o.info(f),
            EbiObject::StochasticNondeterministicFiniteAutomaton(o) => o.info(f),
            EbiObject::EventLog(o) => o.info(f),
            EbiObject::EventLogCsv(o) => o.info(f),
            EbiObject::EventLogEventAttributes(o) => o.info(f),
            EbiObject::EventLogOcel(o) => o.info(f),
            EbiObject::EventLogPython(o) => o.info(f),
            EbiObject::EventLogTraceAttributes(o) => o.info(f),
            EbiObject::EventLogXes(o) => o.info(f),
            EbiObject::FiniteLanguage(o) => o.info(f),
            EbiObject::FiniteStochasticLanguage(o) => o.info(f),
            EbiObject::FiniteStochasticPartiallyOrderedLanguage(o) => o.info(f),
            EbiObject::DirectlyFollowsModel(o) => o.info(f),
            EbiObject::StochasticDirectlyFollowsModel(o) => o.info(f),
            EbiObject::LanguageOfAlignments(o) => o.info(f),
            EbiObject::LogOfAlignments(o) => o.info(f),
            EbiObject::StochasticLanguageOfAlignments(o) => o.info(f),
            EbiObject::DeterministicFiniteAutomaton(o) => o.info(f),
            EbiObject::ProcessTree(o) => o.info(f),
            EbiObject::StochasticProcessTree(o) => o.info(f),
            EbiObject::Executions(o) => o.info(f),
            EbiObject::DirectlyFollowsGraph(o) => o.info(f),
            EbiObject::ScalableVectorGraphics(o) => o.info(f),
            EbiObject::PortableDocumentFormat(o) => o.info(f),
            EbiObject::PortableNetworkGraphics(o) => o.info(f),
            EbiObject::PartiallyOrderedWorkflowLanguage(o) => o.info(f),
        }
    }
}

#[cfg(any(test, doctest, feature = "testactivities"))]
impl TestActivityKey for EbiObject {
    fn test_activity_key(&self) {
        match self {
            EbiObject::BusinessProcessModelAndNotation(o) => o.test_activity_key(),
            EbiObject::NondeterministicFiniteAutomaton(o) => o.test_activity_key(),
            EbiObject::StochasticBusinessProcessModelAndNotation(o) => o.test_activity_key(),
            EbiObject::LabelledPetriNet(o) => o.test_activity_key(),
            EbiObject::StochasticLabelledPetriNet(o) => o.test_activity_key(),
            EbiObject::StochasticDeterministicFiniteAutomaton(o) => o.test_activity_key(),
            EbiObject::StochasticNondeterministicFiniteAutomaton(o) => o.test_activity_key(),
            EbiObject::EventLog(o) => o.test_activity_key(),
            EbiObject::EventLogCsv(o) => o.test_activity_key(),
            EbiObject::EventLogEventAttributes(o) => o.test_activity_key(),
            EbiObject::EventLogOcel(o) => o.test_activity_key(),
            EbiObject::EventLogPython(o) => o.test_activity_key(),
            EbiObject::EventLogTraceAttributes(o) => o.test_activity_key(),
            EbiObject::EventLogXes(o) => o.test_activity_key(),
            EbiObject::FiniteLanguage(o) => o.test_activity_key(),
            EbiObject::FiniteStochasticLanguage(o) => o.test_activity_key(),
            EbiObject::FiniteStochasticPartiallyOrderedLanguage(o) => o.test_activity_key(),
            EbiObject::DirectlyFollowsModel(o) => o.test_activity_key(),
            EbiObject::StochasticDirectlyFollowsModel(o) => o.test_activity_key(),
            EbiObject::LanguageOfAlignments(o) => o.test_activity_key(),
            EbiObject::LogOfAlignments(o) => o.test_activity_key(),
            EbiObject::StochasticLanguageOfAlignments(o) => o.test_activity_key(),
            EbiObject::DeterministicFiniteAutomaton(o) => o.test_activity_key(),
            EbiObject::ProcessTree(o) => o.test_activity_key(),
            EbiObject::StochasticProcessTree(o) => o.test_activity_key(),
            EbiObject::Executions(o) => o.test_activity_key(),
            EbiObject::DirectlyFollowsGraph(o) => o.test_activity_key(),
            EbiObject::ScalableVectorGraphics(o) => o.test_activity_key(),
            EbiObject::PortableNetworkGraphics(o) => o.test_activity_key(),
            EbiObject::PortableDocumentFormat(o) => o.test_activity_key(),
            EbiObject::PartiallyOrderedWorkflowLanguage(o) => o.test_activity_key(),
        }
    }
}
