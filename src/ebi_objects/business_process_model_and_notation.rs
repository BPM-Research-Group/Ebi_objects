use crate::{
    EbiObject, Exportable, Graphable, Importable, Infoable,
    traits::{
        graphable::{create_edge, create_gateway, create_place, create_transition},
        importable::{ImporterParameter, ImporterParameterValues},
    },
};
use ebi_activity_key::HasActivityKey;
use ebi_bpmn::{
    BusinessProcessModelAndNotation,
    ebi_arithmetic::anyhow::{Result, anyhow},
    element::BPMNElement,
    elements::{
        manual_task::BPMNManualTask, receive_task::BPMNReceiveTask, task::BPMNTask,
        user_task::BPMNUserTask,
    },
    traits::objectable::BPMNObject,
};
use fnv::FnvBuildHasher;
use layout::{core::base::Orientation, topo::layout::VisualGraph};
use std::{collections::HashMap, io::Write};

impl Importable for BusinessProcessModelAndNotation {
    const IMPORTER_PARAMETERS: &[ImporterParameter] = &[];

    const FILE_FORMAT_SPECIFICATION_LATEX: &str =
        "A Business Process Model and Notation (BPMN) model follows the OMG 2.0.2 standard~\\cite{omg2011bpmn}.
    Currently, a sub-set of elements is supported.";

    fn import_as_object(
        reader: &mut dyn std::io::BufRead,
        parameter_values: &ImporterParameterValues,
    ) -> Result<EbiObject> {
        Ok(EbiObject::BusinessProcessModelAndNotation(Self::import(
            reader,
            parameter_values,
        )?))
    }

    fn import(
        reader: &mut dyn std::io::BufRead,
        _parameter_values: &ImporterParameterValues,
    ) -> Result<Self>
    where
        Self: Sized,
    {
        BusinessProcessModelAndNotation::import_from_reader(reader, true)
    }
}

impl Exportable for BusinessProcessModelAndNotation {
    fn export_from_object(object: EbiObject, f: &mut dyn std::io::Write) -> Result<()> {
        match object {
            EbiObject::BusinessProcessModelAndNotation(bpmn) => bpmn.export(f),
            EbiObject::StochasticBusinessProcessModelAndNotation(sbpmn) => {
                BusinessProcessModelAndNotation::from(sbpmn).export(f)
            }
            EbiObject::DeterministicFiniteAutomaton(obj) => {
                BusinessProcessModelAndNotation::try_from(obj)?.export(f)
            }
            EbiObject::NondeterministicFiniteAutomaton(obj) => {
                BusinessProcessModelAndNotation::try_from(obj)?.export(f)
            }
            EbiObject::DirectlyFollowsGraph(obj) => {
                BusinessProcessModelAndNotation::try_from(obj)?.export(f)
            }
            EbiObject::DirectlyFollowsModel(obj) => {
                BusinessProcessModelAndNotation::try_from(obj)?.export(f)
            }
            EbiObject::StochasticDirectlyFollowsModel(obj) => {
                BusinessProcessModelAndNotation::try_from(obj)?.export(f)
            }
            EbiObject::LabelledPetriNet(obj) => {
                BusinessProcessModelAndNotation::try_from(obj)?.export(f)
            }
            EbiObject::ProcessTree(obj) => BusinessProcessModelAndNotation::from(obj).export(f),
            EbiObject::PartiallyOrderedWorkflowLanguage(obj) => {
                BusinessProcessModelAndNotation::from(obj).export(f)
            }
            EbiObject::StochasticProcessTree(obj) => {
                BusinessProcessModelAndNotation::from(obj).export(f)
            }
            EbiObject::StochasticDeterministicFiniteAutomaton(obj) => {
                BusinessProcessModelAndNotation::try_from(obj)?.export(f)
            }
            EbiObject::StochasticNondeterministicFiniteAutomaton(obj) => {
                BusinessProcessModelAndNotation::try_from(obj)?.export(f)
            }
            EbiObject::StochasticLabelledPetriNet(obj) => {
                BusinessProcessModelAndNotation::try_from(obj)?.export(f)
            }

            EbiObject::EventLog(_) => Err(anyhow!("Cannot export event log as BPMN.")),
            EbiObject::EventLogCsv(_) => Err(anyhow!("Cannot export event log as BPMN.")),
            EbiObject::EventLogEventAttributes(_) => {
                Err(anyhow!("Cannot export event log as BPMN."))
            }
            EbiObject::EventLogOcel(_) => Err(anyhow!("Cannot export event log as BPMN.")),
            EbiObject::EventLogPython(_) => Err(anyhow!("Cannot export event log as BPMN.")),
            EbiObject::EventLogTraceAttributes(_) => {
                Err(anyhow!("Cannot export event log as BPMN."))
            }
            EbiObject::EventLogXes(_) => Err(anyhow!("Cannot export event log as BPMN.")),
            EbiObject::Executions(_) => Err(anyhow!("Cannot export executions as BPMN.")),
            EbiObject::FiniteLanguage(_) => Err(anyhow!("Cannot export finite language as BPMN.")),
            EbiObject::FiniteStochasticLanguage(_) => {
                Err(anyhow!("Cannot export finite stochastic language as BPMN."))
            }
            EbiObject::FiniteStochasticPartiallyOrderedLanguage(_) => Err(anyhow!(
                "Cannot export finite stochastic partially ordered language as BPMN."
            )),
            EbiObject::LanguageOfAlignments(_) => {
                Err(anyhow!("Cannot export language of alignments as BPMN."))
            }
            EbiObject::LogOfAlignments(_) => {
                Err(anyhow!("Cannot export log of alignments as BPMN."))
            }
            EbiObject::StochasticLanguageOfAlignments(_) => Err(anyhow!(
                "Cannot export stochastic language of alignments as BPMN."
            )),
            EbiObject::ScalableVectorGraphics(_) => {
                Err(anyhow!("Cannot export scalable vector graphics as BPMN."))
            }
            EbiObject::PortableDocumentFormat(_) => {
                Err(anyhow!("Cannot export portable document format as BPMN."))
            }
            EbiObject::PortableNetworkGraphics(_) => {
                Err(anyhow!("Cannot export portable network graphics as BPMN."))
            }
        }
    }

    fn export(&self, f: &mut dyn std::io::Write) -> Result<()> {
        self.export_to_writer(f)
    }
}

impl Infoable for BusinessProcessModelAndNotation {
    fn info(&self, f: &mut impl Write) -> Result<()> {
        writeln!(f, "Number of processes (pools)\t{}", self.elements.len())?;
        writeln!(f, "Number of elements\t\t{}", self.number_of_elements())?;
        writeln!(f, "Number of message flows\t\t{}", self.message_flows.len())?;
        writeln!(f, "Number of activities\t\t{}", self.activity_key().len())?;

        writeln!(f)?;
        self.activity_key().info(f)?;

        Ok(writeln!(f)?)
    }
}

impl Graphable for BusinessProcessModelAndNotation {
    fn to_dot(&self) -> Result<VisualGraph> {
        let mut graph = VisualGraph::new(Orientation::LeftToRight);

        let mut object_2_node = HashMap::<_, _, FnvBuildHasher>::default();
        for element in &self.elements() {
            //add nodes

            let node = match element {
                BPMNElement::CollapsedPool(_) => create_place(&mut graph, "cp"),
                BPMNElement::EndEvent { .. } => create_place(&mut graph, "e"),
                BPMNElement::MessageEndEvent { .. } => create_place(&mut graph, "me"),
                BPMNElement::StartEvent { .. } => create_place(&mut graph, "s"),
                BPMNElement::MessageStartEvent { .. } => create_place(&mut graph, "ms"),
                BPMNElement::IntermediateCatchEvent { .. } => create_place(&mut graph, "ci"),
                BPMNElement::MessageIntermediateCatchEvent { .. } => {
                    create_place(&mut graph, "mci")
                }
                BPMNElement::IntermediateThrowEvent { .. } => create_place(&mut graph, "ti"),
                BPMNElement::MessageIntermediateThrowEvent { .. } => {
                    create_place(&mut graph, "mti")
                }
                BPMNElement::CollapsedSubProcess { .. } => create_transition(&mut graph, "csp", ""),
                BPMNElement::ExpandedSubProcess { .. } => create_transition(&mut graph, "esp", ""),
                BPMNElement::ExclusiveGateway { .. } => create_gateway(&mut graph, "x"),
                BPMNElement::InclusiveGateway { .. } => create_gateway(&mut graph, "o"),
                BPMNElement::ParallelGateway { .. } => create_gateway(&mut graph, "+"),
                BPMNElement::Process(_) => create_place(&mut graph, "p"),
                BPMNElement::EventBasedGateway { .. } => create_gateway(&mut graph, "e"),
                BPMNElement::Task(BPMNTask { activity, .. }) => create_transition(
                    &mut graph,
                    self.activity_key().activity_to_label(activity),
                    "",
                ),
                BPMNElement::ReceiveTask(BPMNReceiveTask { activity, .. }) => create_transition(
                    &mut graph,
                    self.activity_key().activity_to_label(activity),
                    "rt",
                ),
                BPMNElement::ManualTask(BPMNManualTask { activity, .. }) => create_transition(
                    &mut graph,
                    self.activity_key().activity_to_label(activity),
                    "mt",
                ),
                BPMNElement::UserTask(BPMNUserTask { activity, .. }) => create_transition(
                    &mut graph,
                    self.activity_key().activity_to_label(activity),
                    "rt",
                ),
                BPMNElement::TimerIntermediateCatchEvent(_) => create_place(&mut graph, "tic"),
                BPMNElement::TimerStartEvent(_) => create_place(&mut graph, "tse"),
            };
            object_2_node.insert(element.global_index().0, node);
        }

        //add edges
        for sequence_flow in self.sequence_flows() {
            let from = object_2_node
                .get(&sequence_flow.source_global_index().0)
                .ok_or_else(|| anyhow!("node not found"))?;
            let to = object_2_node
                .get(&sequence_flow.target_global_index().0)
                .ok_or_else(|| anyhow!("node not found"))?;

            create_edge(&mut graph, from, to, "");
        }

        for message_flow in &self.message_flows {
            let from = object_2_node
                .get(&message_flow.source_global_index().0)
                .ok_or_else(|| anyhow!("node not found"))?;
            let to = object_2_node
                .get(&message_flow.target_global_index().0)
                .ok_or_else(|| anyhow!("node not found"))?;

            create_edge(&mut graph, from, to, "m");
        }

        Ok(graph)
    }
}

#[cfg(test)]
mod tests {
    use ebi_activity_key::{HasActivityKey, TestActivityKey};

    use crate::{
        BusinessProcessModelAndNotation, Graphable, Infoable, ProcessTreeMarkupLanguage,
        TranslateActivityKey,
    };
    use std::fs::{self};

    #[test]
    fn bpmn_pool_graphable() {
        let fin = fs::read_to_string("testfiles/model-lanes.bpmn").unwrap();
        let bpmn = fin.parse::<BusinessProcessModelAndNotation>().unwrap();

        bpmn.to_dot().unwrap();
    }

    #[test]
    fn bpmn_pool_translate() {
        let fin = fs::read_to_string("testfiles/model-lanes.bpmn").unwrap();
        let mut bpmn = fin.parse::<BusinessProcessModelAndNotation>().unwrap();

        bpmn.test_activity_key();

        let fin2 = fs::read_to_string("testfiles/model.bpmn").unwrap();
        let mut bpmn2 = fin2.parse::<BusinessProcessModelAndNotation>().unwrap();

        bpmn.translate_using_activity_key(&mut bpmn2.activity_key_mut());

        bpmn.test_activity_key();
    }

    #[test]
    fn bpmn_pool_infoable() {
        let fin = fs::read_to_string("testfiles/model-lanes.bpmn").unwrap();
        let bpmn = fin.parse::<BusinessProcessModelAndNotation>().unwrap();

        let mut f = vec![];
        bpmn.info(&mut f).unwrap();
        println!("{}", String::from_utf8_lossy(&f));
    }

    #[test]
    fn translate() {
        let fin = fs::read_to_string("testfiles/model-lanes.bpmn").unwrap();
        let mut model1 = fin.parse::<BusinessProcessModelAndNotation>().unwrap();

        let fin2 = fs::read_to_string("testfiles/aa-ab-ba.ptml").unwrap();
        let mut model2 = fin2.parse::<ProcessTreeMarkupLanguage>().unwrap();

        model1.translate_using_activity_key(model2.activity_key_mut());

        model2.test_activity_key();
        model1.test_activity_key();
    }
}
