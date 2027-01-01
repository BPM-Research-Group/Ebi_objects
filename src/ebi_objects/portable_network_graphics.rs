use crate::{
    EbiObject, Exportable, Infoable, ScalableVectorGraphics,
    ebi_objects::scalable_vector_graphics::ToSVG,
};
#[cfg(any(test, doctest, feature = "testactivities"))]
use ebi_activity_key::TestActivityKey;
use ebi_bpmn::ebi_arithmetic::anyhow::{Result, anyhow};
use resvg::usvg::{self, FontdbResolver, Resolvers};
use std::fmt::Display;

#[derive(Clone)]
pub struct PortableNetworkGraphics(pub Vec<u8>);

pub const FORMAT_SPECIFICATION: &str = "Ebi does not support importing PNG files.";

impl Display for PortableNetworkGraphics {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        "png".fmt(f)
    }
}

impl From<Vec<u8>> for PortableNetworkGraphics {
    fn from(value: Vec<u8>) -> Self {
        Self(value)
    }
}

impl Exportable for PortableNetworkGraphics {
    fn export_from_object(object: EbiObject, f: &mut dyn std::io::Write) -> Result<()> {
        match object {
            EbiObject::BusinessProcessModelAndNotation(object) => object.to_png()?.export(f),
            EbiObject::StochasticBusinessProcessModelAndNotation(object) => {
                object.to_png()?.export(f)
            }
            EbiObject::DeterministicFiniteAutomaton(object) => object.to_png()?.export(f),
            EbiObject::NondeterministicFiniteAutomaton(object) => object.to_png()?.export(f),
            EbiObject::DirectlyFollowsModel(object) => object.to_png()?.export(f),
            EbiObject::StochasticDirectlyFollowsModel(object) => object.to_png()?.export(f),
            EbiObject::EventLog(_) => Err(anyhow!("cannot export event log as PNG")),
            EbiObject::EventLogCsv(_) => Err(anyhow!("cannot export event log as PNG")),
            EbiObject::EventLogEventAttributes(_) => Err(anyhow!("cannot export event log as PNG")),
            EbiObject::EventLogOcel(_) => Err(anyhow!("cannot export event log as PNG")),
            EbiObject::EventLogPython(_) => Err(anyhow!("cannot export event log as PNG")),
            EbiObject::EventLogTraceAttributes(_) => Err(anyhow!("cannot export event log as PNG")),
            EbiObject::EventLogXes(_) => Err(anyhow!("cannot export event log as PNG")),
            EbiObject::Executions(_) => Err(anyhow!("cannot export executions as PNG")),
            EbiObject::FiniteLanguage(_) => Err(anyhow!("cannot export finite language as PNG")),
            EbiObject::FiniteStochasticLanguage(_) => {
                Err(anyhow!("cannot export finite stochastic as PNG"))
            }
            EbiObject::FiniteStochasticPartiallyOrderedLanguage(object) => {
                object.to_png()?.export(f)
            }
            EbiObject::LabelledPetriNet(object) => object.to_png()?.export(f),
            EbiObject::LanguageOfAlignments(_) => {
                Err(anyhow!("cannot export language of alignments as PNG"))
            }
            EbiObject::LogOfAlignments(_) => Err(anyhow!("cannot export log of alignments as PNG")),
            EbiObject::ProcessTree(object) => object.to_png()?.export(f),
            EbiObject::StochasticDeterministicFiniteAutomaton(object) => object.to_png()?.export(f),
            EbiObject::StochasticNondeterministicFiniteAutomaton(object) => {
                object.to_png()?.export(f)
            }
            EbiObject::StochasticLabelledPetriNet(object) => object.to_png()?.export(f),
            EbiObject::StochasticLanguageOfAlignments(_) => Err(anyhow!(
                "cannot export stochastic language of alignments as PNG"
            )),
            EbiObject::StochasticProcessTree(object) => object.to_png()?.export(f),
            EbiObject::DirectlyFollowsGraph(object) => object.to_png()?.export(f),
            EbiObject::ScalableVectorGraphics(object) => object.to_png()?.export(f),
            EbiObject::PortableDocumentFormat(_) => {
                Err(anyhow!("cannot export portable document format as PNG"))
            }
            EbiObject::PortableNetworkGraphics(object) => object.export(f),
            EbiObject::PartiallyOrderedWorkflowLanguage(object) => object.to_png()?.export(f),
        }
    }

    fn export(&self, f: &mut dyn std::io::Write) -> Result<()> {
        Ok(f.write_all(&self.0)?)
    }
}

impl Infoable for PortableNetworkGraphics {
    fn info(&self, f: &mut impl std::io::Write) -> Result<()> {
        Ok(writeln!(f, "PNG object")?)
    }
}

pub trait ToPNG {
    fn to_png(&self) -> Result<PortableNetworkGraphics>;
}

impl<T> ToPNG for T
where
    T: ToSVG,
{
    fn to_png(&self) -> Result<PortableNetworkGraphics> {
        self.to_svg()?.to_png()
    }
}

impl ToPNG for ScalableVectorGraphics {
    fn to_png(&self) -> Result<PortableNetworkGraphics> {
        let tree = {
            let opt = usvg::Options::default();
            let font_resolver = FontdbResolver::system();
            let resolvers = Resolvers {
                font: &font_resolver,
                ..usvg::Resolvers::default()
            };
            usvg::Tree::from_str(&self.0, &opt, &resolvers)?
        };

        let size = tree.size().to_int_size();
        let mut pixmap = tiny_skia::Pixmap::new(size.width(), size.height())
            .ok_or_else(|| anyhow!("could not create pixmap"))?;
        resvg::render(&tree, tiny_skia::Transform::default(), &mut pixmap.as_mut());

        Ok(PortableNetworkGraphics(pixmap.encode_png()?))
    }
}

#[cfg(any(test, doctest, feature = "testactivities"))]
impl TestActivityKey for PortableNetworkGraphics {
    fn test_activity_key(&self) {
        //no activities are stored
    }
}

#[cfg(test)]
mod test {
    use crate::{
        StochasticNondeterministicFiniteAutomaton, ebi_objects::portable_network_graphics::ToPNG,
    };
    use std::fs::{self};

    #[test]
    fn png() {
        let fin = fs::read_to_string("testfiles/aa-ab-ba.snfa").unwrap();
        let snfa = fin
            .parse::<StochasticNondeterministicFiniteAutomaton>()
            .unwrap();

        snfa.to_png().unwrap();
    }
}
