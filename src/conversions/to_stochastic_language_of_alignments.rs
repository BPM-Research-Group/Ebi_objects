use crate::{LogOfAlignments, Move, StochasticLanguageOfAlignments};
use ebi_bpmn::ebi_arithmetic::Fraction;
use fnv::FnvBuildHasher;
use std::collections::HashMap;

impl From<LogOfAlignments> for StochasticLanguageOfAlignments {
    fn from(value: LogOfAlignments) -> Self {
        let (activity_key, _, _, ltraces) = value.take();
        let len = ltraces.len();

        let mut map = HashMap::<Vec<Move>, usize, FnvBuildHasher>::default();
        for ltrace in ltraces {
            let trace = ltrace.into_iter().map(|m| m.amove()).collect();
            *map.entry(trace).or_insert(0) += 1;
        }

        let (alignments, probabilities): (Vec<Vec<Move>>, Vec<usize>) = map.into_iter().unzip();
        let probabilities = probabilities
            .into_iter()
            .map(|x| Fraction::from((x, len)))
            .collect();

        Self {
            activity_key,
            alignments,
            probabilities,
        }
    }
}
