use crate::{EbiObject, Exportable, Graphable, Infoable};
#[cfg(any(test, doctest, feature = "testactivities"))]
use ebi_activity_key::TestActivityKey;
use ebi_bpmn::ebi_arithmetic::anyhow::{Result, anyhow};
use layout::{backends::svg::SVGWriter, topo::layout::VisualGraph};
use std::fmt::Display;

pub const FORMAT_SPECIFICATION: &str = "Ebi does not support importing of SVG files.";

#[derive(Clone)]
pub struct ScalableVectorGraphics(pub String);

impl ScalableVectorGraphics {
    pub fn empty() -> Self {
        Self("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"no\"?><svg width=\"352.5\" height=\"141\" viewBox=\"0 0 352.5 141\" xmlns=\"http://www.w3.org/2000/svg\"></svg>".to_string())
    }
}

impl Display for ScalableVectorGraphics {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.0.fmt(f)
    }
}

impl Infoable for ScalableVectorGraphics {
    fn info(&self, f: &mut impl std::io::Write) -> Result<()> {
        Ok(writeln!(f, "SVG object")?)
    }
}

impl Exportable for ScalableVectorGraphics {
    fn export_from_object(object: EbiObject, f: &mut dyn std::io::Write) -> Result<()> {
        match object {
            EbiObject::BusinessProcessModelAndNotation(object) => object.to_svg()?.export(f),
            EbiObject::StochasticBusinessProcessModelAndNotation(object) => {
                object.to_svg()?.export(f)
            }
            EbiObject::DeterministicFiniteAutomaton(object) => object.to_svg()?.export(f),
            EbiObject::NondeterministicFiniteAutomaton(object) => object.to_svg()?.export(f),
            EbiObject::DirectlyFollowsModel(object) => object.to_svg()?.export(f),
            EbiObject::StochasticDirectlyFollowsModel(object) => object.to_svg()?.export(f),
            EbiObject::EventLog(_) => Err(anyhow!("cannot export event log as SVG")),
            EbiObject::EventLogCsv(_) => Err(anyhow!("cannot export event log as SVG")),
            EbiObject::EventLogEventAttributes(_) => Err(anyhow!("cannot export event log as SVG")),
            EbiObject::EventLogOcel(_) => Err(anyhow!("cannot export event log as SVG")),
            EbiObject::EventLogPython(_) => Err(anyhow!("cannot export event log as SVG")),
            EbiObject::EventLogTraceAttributes(_) => Err(anyhow!("cannot export event log as SVG")),
            EbiObject::EventLogXes(_) => Err(anyhow!("cannot export event log as SVG")),
            EbiObject::Executions(_) => Err(anyhow!("cannot export executions as SVG")),
            EbiObject::FiniteLanguage(_) => Err(anyhow!("cannot export finite language as SVG")),
            EbiObject::FiniteStochasticLanguage(_) => {
                Err(anyhow!("cannot export finite stochastic as SVG"))
            }
            EbiObject::FiniteStochasticPartiallyOrderedLanguage(object) => {
                object.to_svg()?.export(f)
            }
            EbiObject::LabelledPetriNet(object) => object.to_svg()?.export(f),
            EbiObject::LanguageOfAlignments(_) => {
                Err(anyhow!("cannot export language of alignments as SVG"))
            }
            EbiObject::LogOfAlignments(_) => {
                Err(anyhow!("cannot export language of alignments as SVG"))
            }
            EbiObject::ProcessTree(object) => object.to_svg()?.export(f),
            EbiObject::PartiallyOrderedWorkflowLanguage(object) => object.to_svg()?.export(f),
            EbiObject::StochasticDeterministicFiniteAutomaton(object) => object.to_svg()?.export(f),
            EbiObject::StochasticNondeterministicFiniteAutomaton(object) => {
                object.to_svg()?.export(f)
            }
            EbiObject::StochasticLabelledPetriNet(object) => object.to_svg()?.export(f),
            EbiObject::StochasticLanguageOfAlignments(_) => Err(anyhow!(
                "cannot export stochastic language of alignments as SVG"
            )),
            EbiObject::StochasticProcessTree(object) => object.to_svg()?.export(f),
            EbiObject::DirectlyFollowsGraph(object) => object.to_svg()?.export(f),
            EbiObject::ScalableVectorGraphics(object) => object.export(f),
            EbiObject::PortableDocumentFormat(_) => {
                Err(anyhow!("cannot export portable document format as SVG"))
            }
            EbiObject::PortableNetworkGraphics(_) => {
                Err(anyhow!("cannot export portable network graphics as SVG"))
            }
        }
    }

    fn export(&self, f: &mut dyn std::io::Write) -> Result<()> {
        Ok(write!(f, "{}", self)?)
    }
}

impl From<String> for ScalableVectorGraphics {
    fn from(value: String) -> Self {
        Self(value)
    }
}

pub trait ToSVG {
    fn to_svg(&self) -> Result<ScalableVectorGraphics>;
}

impl<T> ToSVG for T
where
    T: Graphable,
{
    fn to_svg(&self) -> Result<ScalableVectorGraphics> {
        let mut svg = SVGWriter::new();
        let mut graph = self.to_dot()?;
        Ok(if graph.num_nodes() == 0 {
            ScalableVectorGraphics::empty()
        } else {
            graph.do_it(false, false, false, &mut svg);
            ScalableVectorGraphics(svg.finalize())
        })
    }
}

pub trait ToSVGMut {
    fn to_svg_mut(&mut self) -> Result<ScalableVectorGraphics>;
}

impl ToSVGMut for VisualGraph {
    fn to_svg_mut(&mut self) -> Result<ScalableVectorGraphics> {
        let mut svg = SVGWriter::new();
        self.do_it(false, false, false, &mut svg);
        Ok(svg.finalize().into())
    }
}

#[cfg(any(test, doctest, feature = "testactivities"))]
impl TestActivityKey for ScalableVectorGraphics {
    fn test_activity_key(&self) {
        //no activities are stored
    }
}
