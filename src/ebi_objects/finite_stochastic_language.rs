use crate::{
    Activity, ActivityKey, ActivityKeyTranslator, Exportable, HasActivityKey, Importable, Infoable,
    IntoTraceProbabilityIterator, TranslateActivityKey,
    constants::ebi_object::EbiObject,
    iterators::{
        parallel_ref_trace_iterator::ParallelRefTraceIterator, ref_trace_iterator::RefTraceIterator,
    },
    line_reader::LineReader,
    traits::{
        importable::{ImporterParameter, ImporterParameterValues, from_string},
        number_of_traces::NumberOfTraces,
        trace_iterators::{
            IntoRefProbabilityIterator, IntoRefTraceIterator, IntoRefTraceProbabilityIterator,
        },
    },
};
#[cfg(any(test, doctest, feature = "testactivities"))]
use ebi_activity_key::TestActivityKey;
use ebi_bpmn::ebi_arithmetic::anyhow::{Context, Result, anyhow};
use ebi_bpmn::ebi_arithmetic::{Fraction, One, Signed, Zero};
use ebi_derive::ActivityKey;
use fnv::FnvBuildHasher;
use indexmap::{
    IndexMap,
    map::{IntoIter, Iter, MutableKeys},
};
use rayon::iter::{IntoParallelIterator, IntoParallelRefIterator};
use std::{
    fmt,
    io::{BufRead, Write},
};

pub(crate) type Map = IndexMap<Vec<Activity>, Fraction, FnvBuildHasher>;

pub const HEADER: &str = "finite stochastic language";

#[derive(Clone, Debug, ActivityKey)]
pub struct FiniteStochasticLanguage {
    pub activity_key: ActivityKey,
    pub traces: Map,
}

impl FiniteStochasticLanguage {
    /**
     * Does not normalise the distribution.
     */
    pub fn new_raw(traces: Map, activity_key: ActivityKey) -> Self {
        Self {
            activity_key,
            traces,
        }
    }

    pub fn empty() -> Self {
        Self {
            activity_key: ActivityKey::default(),
            traces: Self::new_hashmap(),
        }
    }

    pub fn new_with_activity_key_from<T>(obj: &T) -> Self
    where
        T: HasActivityKey,
    {
        Self {
            activity_key: obj.activity_key().clone(),
            traces: Self::new_hashmap(),
        }
    }

    pub fn new_with_activity_key(activity_key: ActivityKey) -> Self {
        Self {
            activity_key,
            traces: Self::new_hashmap(),
        }
    }

    pub fn new_hashmap() -> Map {
        Map::default()
    }

    pub fn normalise_before(traces: &mut IndexMap<Vec<String>, Fraction, FnvBuildHasher>) {
        if !traces.is_empty() {
            let sum = traces.values().fold(Fraction::zero(), |mut x, y| {
                x += y;
                x
            });
            log::info!("the extracted traces cover a sum of {}", sum);
            traces.retain(|_, v| {
                *v /= &sum;
                true
            });
        }
    }

    pub fn normalise(&mut self) {
        if self.number_of_traces() != 0 {
            let sum = self.traces.values().fold(Fraction::zero(), |mut x, y| {
                x += y;
                x
            });
            if !sum.is_one() {
                log::info!("the extracted traces cover a sum of {}", sum);
                self.traces.retain(|_, v| {
                    *v /= &sum;
                    true
                });
            }
        }
    }

    fn contains(&self, atrace_b: Vec<&str>, probability_b: &Fraction) -> bool {
        for trace_a in self.traces.iter() {
            let atrace_a = self.activity_key.trace_to_trace_of_labels(trace_a.0);

            if atrace_a == atrace_b && trace_a.1 == probability_b {
                return true;
            }
        }
        false
    }

    /// Adds the trace to the language. Does not normalise, thus the total probability mass of all traces will increase.
    /// Return an error if probability is not positive.
    pub fn push_raw(&mut self, trace: Vec<Activity>, probability: &Fraction) -> Result<()> {
        if probability.is_not_positive() {
            return Err(anyhow!("Cannot add a trace with a negative probability."));
        }

        *self.traces.entry(trace).or_insert_with(Fraction::zero) += probability;

        Ok(())
    }

    /// Removes the traces for which `f` return false.
    /// Traces may be changed by `f`.
    /// Will re-normalise the probabilities, that is, after the call, the sum of probabilities is 1, unless the language has no traces.
    pub fn retain_traces_mut<F>(&mut self, f: &mut F)
    where
        F: FnMut(&Vec<Activity>) -> bool,
    {
        self.traces.retain2(|trace, _| f(trace));
        self.normalise();
    }

    /**
     * Remove traces for which the function returns false.
     * Normalisation is applied afterwards, that is, after the call, the sum of probabilities is 1, unless the language is empty.
     *
     * Note to callers: please put the closure definition inside the Box::new in the call of retain_traces.
     * Otherwise, Rust may give weird compile errors.
     */
    #[allow(clippy::type_complexity)]
    pub fn retain_traces_probabilities<'a>(
        &'a mut self,
        f: Box<dyn Fn(&Vec<Activity>, &Fraction) -> bool + 'static>,
    ) {
        self.traces
            .retain(|trace, probability| f(trace, probability));
        self.normalise();
    }

    /**
     * Remove traces for which the function returns false.
     * It is the responsibility of the caller to ensure normalisation. That is, probabilities will not be re-scaled.
     *
     * Note to callers: please put the closure definition inside the Box::new in the call of retain_traces.
     * Otherwise, Rust may give weird compile errors.
     */
    #[allow(clippy::type_complexity)]
    pub fn retain_traces_probabilities_mut<'a>(
        &'a mut self,
        f: Box<dyn FnMut(&Vec<Activity>, &mut Fraction) -> bool + 'static>,
    ) {
        self.traces.retain(f);
    }

    /**
     * Empties the language.
     */
    pub fn clear(&mut self) {
        self.traces.clear();
    }
}

impl TranslateActivityKey for FiniteStochasticLanguage {
    fn translate_using_activity_key(&mut self, to_activity_key: &mut ActivityKey) {
        let translator = ActivityKeyTranslator::new(&self.activity_key, to_activity_key);

        self.traces.retain2(|trace, _| {
            translator.translate_trace_mut(trace);
            true
        });

        self.activity_key = to_activity_key.clone();
    }
}

impl NumberOfTraces for FiniteStochasticLanguage {
    fn number_of_traces(&self) -> usize {
        self.traces.len()
    }

    fn number_of_events(&self) -> usize {
        self.traces.keys().map(|t| t.len()).sum()
    }
}

impl Eq for FiniteStochasticLanguage {}

impl PartialEq for FiniteStochasticLanguage {
    fn eq(&self, other: &Self) -> bool {
        if self.traces.len() != other.traces.len() {
            return false;
        }
        for trace_b in other.traces.iter() {
            let atrace_b = other.activity_key.trace_to_trace_of_labels(trace_b.0);
            if !self.contains(atrace_b, trace_b.1) {
                return false;
            }
        }

        true
    }
}

impl Importable for FiniteStochasticLanguage {
    const FILE_FORMAT_SPECIFICATION_LATEX: &str = "A finite stochastic language is a line-based structure. Lines starting with a \\# are ignored.
    This first line is exactly `finite stochastic language'.
    The second line is the number of traces in the language.
    For each trace, the first line is the probability of the trace as a positive fraction or a decimal value.
    The second line contains the number of events in the trace.
    Then, each subsequent line contains the activity name of one event.
    For a single-line event, escape a starting `\\$' by doubling it to `\\$'.
    For a multiline event, start with a line `\\$multiline', and end with a line `multiline\\$'
    To end any line end with `\\$', double it to `\\$\\$'.

    The sum of the probabilities of the traces in the language needs to be $\\leq$ 1.
    
    For instance:
    \\lstinputlisting[language=ebilines, style=boxed]{../testfiles/aa-ab-ba.slang}";

    const IMPORTER_PARAMETERS: &[ImporterParameter] = &[];

    fn import_as_object(
        reader: &mut dyn BufRead,
        parameter_values: &ImporterParameterValues,
    ) -> Result<EbiObject> {
        Ok(EbiObject::FiniteStochasticLanguage(Self::import(
            reader,
            parameter_values,
        )?))
    }

    fn import(reader: &mut dyn BufRead, _: &ImporterParameterValues) -> Result<Self> {
        let mut lreader = LineReader::new(reader);

        let head = lreader
            .next_line_string()
            .with_context(|| format!("failed to read header, which should be `{}`", HEADER))?;
        if head != HEADER {
            return Err(anyhow!(
                "first line should be exactly `{}`, but found `{}`",
                HEADER,
                head
            ));
        }

        let number_of_traces = lreader
            .next_line_index()
            .context("Failed to read number of traces.")?;

        let mut traces = Self::new_hashmap();
        let mut sum = Fraction::zero();
        let mut activity_key = ActivityKey::default();
        for trace_i in 0..number_of_traces {
            let probability = lreader.next_line_weight().with_context(|| {
                format!(
                    "Failed to read weight for trace {} at line {}.",
                    trace_i,
                    lreader.get_last_line_number()
                )
            })?;

            if !probability.is_positive() {
                return Err(anyhow!(
                    "trace {} at line {} has non-positive probability",
                    trace_i,
                    lreader.get_last_line_number()
                ));
            } else if probability > Fraction::one() {
                return Err(anyhow!(
                    "trace {} at line {} has a probability higher than 1",
                    trace_i,
                    lreader.get_last_line_number()
                ));
            }

            sum += &probability;

            let number_of_events = lreader.next_line_index().with_context(|| {
                format!(
                    "failed to read number of events for trace {} at line {}",
                    trace_i,
                    lreader.get_last_line_number()
                )
            })?;

            let mut trace = vec![];
            trace.reserve_exact(number_of_events);

            for event_i in 0..number_of_events {
                trace.push(lreader.next_activity(&mut activity_key).with_context(|| {
                    format!("failed to read event {} of trace {}", event_i, trace_i,)
                })?);
            }

            if traces.insert(trace, probability).is_some() {
                return Err(anyhow!(
                    "trace {} ending at line {} appears twice in language",
                    trace_i,
                    lreader.get_last_line_number()
                ));
            }
        }

        if sum > Fraction::one() && !sum.is_one() {
            //avoid rounding errors in approximate mode
            return Err(anyhow!(
                "probabilities in stochastic language sum to {}, which is greater than 1",
                sum
            ));
        }

        Ok(Self {
            activity_key,
            traces,
        })
    }
}
from_string!(FiniteStochasticLanguage);

impl Exportable for FiniteStochasticLanguage {
    fn export_from_object(object: EbiObject, f: &mut dyn Write) -> Result<()> {
        match object {
            EbiObject::FiniteStochasticLanguage(slang) => slang.export(f),
            EbiObject::EventLog(log) => Into::<Self>::into(log).export(f),
            EbiObject::EventLogTraceAttributes(log) => Into::<Self>::into(log).export(f),
            EbiObject::EventLogXes(log) => Into::<Self>::into(log).export(f),
            EbiObject::EventLogCsv(log) => Into::<Self>::into(log).export(f),
            _ => Err(anyhow!("Cannot export as finite stochastic language.")),
        }
    }

    fn export(&self, f: &mut dyn std::io::Write) -> Result<()> {
        Ok(write!(f, "{}", self)?)
    }
}

impl Infoable for FiniteStochasticLanguage {
    fn info(&self, f: &mut impl std::io::Write) -> Result<()> {
        writeln!(f, "Number of traces\t{}", self.traces.len())?;
        writeln!(
            f,
            "Number of events\t{}",
            self.traces.iter().map(|t| t.0.len()).sum::<usize>()
        )?;
        writeln!(f, "Number of activities\t{}", self.activity_key().len())?;
        writeln!(
            f,
            "Sum of probabilities\t{:.4}",
            self.traces.values().fold(Fraction::zero(), |mut x, y| {
                x += y;
                x
            })
        )?;

        writeln!(f)?;
        self.activity_key().info(f)?;

        Ok(writeln!(f)?)
    }
}

impl fmt::Display for FiniteStochasticLanguage {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        writeln!(f, "{}", HEADER)?;
        writeln!(f, "# number of traces\n{}", self.traces.len())?;

        for (pos, (trace, probability)) in self.traces.iter().enumerate() {
            writeln!(f, "# trace {}", pos)?;

            writeln!(f, "# probability\n{}", probability)?;

            writeln!(f, "# number of events\n{}", trace.len())?;
            for event in trace {
                LineReader::write_multiline_activity(f, event, &self.activity_key)?
            }
        }

        write!(f, "")
    }
}

impl IntoRefTraceIterator for FiniteStochasticLanguage {
    fn iter_traces(&self) -> RefTraceIterator<'_> {
        RefTraceIterator::Keys(self.traces.keys())
    }

    fn par_iter_traces(&self) -> ParallelRefTraceIterator<'_> {
        ParallelRefTraceIterator::HashMap(self.traces.par_keys())
    }
}

impl IntoRefProbabilityIterator for FiniteStochasticLanguage {
    fn iter_probabilities(&self) -> indexmap::map::Values<'_, Vec<Activity>, Fraction> {
        self.traces.values()
    }
}

impl IntoRefTraceProbabilityIterator for FiniteStochasticLanguage {
    fn iter_traces_probabilities(&'_ self) -> indexmap::map::Iter<'_, Vec<Activity>, Fraction> {
        self.traces.iter()
    }

    fn par_iter_traces_probabilities(
        &'_ self,
    ) -> indexmap::map::rayon::ParIter<'_, Vec<Activity>, Fraction> {
        self.traces.par_iter()
    }
}

impl IntoTraceProbabilityIterator for FiniteStochasticLanguage {
    fn into_iter_trace_probabilities(self) -> indexmap::map::IntoIter<Vec<Activity>, Fraction> {
        self.traces.into_iter()
    }

    fn into_par_iter_trace_probabilities(
        self,
    ) -> indexmap::map::rayon::IntoParIter<Vec<Activity>, Fraction> {
        self.traces.into_par_iter()
    }
}

impl IntoIterator for FiniteStochasticLanguage {
    type Item = (Vec<Activity>, Fraction);
    type IntoIter = IntoIter<Vec<Activity>, Fraction>;

    fn into_iter(self) -> Self::IntoIter {
        self.traces.into_iter()
    }
}

impl<'a> IntoIterator for &'a FiniteStochasticLanguage {
    type Item = (&'a Vec<Activity>, &'a Fraction);
    type IntoIter = Iter<'a, Vec<Activity>, Fraction>;

    fn into_iter(self) -> Self::IntoIter {
        self.traces.iter()
    }
}

impl IntoParallelIterator for FiniteStochasticLanguage {
    type Iter = indexmap::map::rayon::IntoParIter<Vec<Activity>, Fraction>;
    type Item = (Vec<Activity>, Fraction);

    fn into_par_iter(self) -> Self::Iter {
        self.traces.into_par_iter()
    }
}

impl<'a> IntoParallelIterator for &'a FiniteStochasticLanguage {
    type Iter = indexmap::map::rayon::ParIter<'a, Vec<Activity>, Fraction>;
    type Item = (&'a Vec<Activity>, &'a Fraction);

    fn into_par_iter(self) -> Self::Iter {
        self.traces.par_iter()
    }
}

pub mod semantics {
    use crate::{
        FiniteStochasticLanguage, LangState, NumberOfTraces, TransitionIndex,
        ebi_objects::finite_language::semantics::semantics_for_lang,
    };
    use ebi_activity_key::Activity;

    semantics_for_lang!(FiniteStochasticLanguage);

    pub fn get_transition_activity(
        lang: &FiniteStochasticLanguage,
        state: &LangState,
    ) -> Option<Activity> {
        lang.traces
            .get_index(state.trace?)?
            .0
            .get(state.next_event_to_execute)
            .copied()
    }

    pub fn get_enabled_transitions(
        lang: &FiniteStochasticLanguage,
        state: &LangState,
    ) -> Vec<TransitionIndex> {
        if let Some(trace) = state.trace {
            // once a trace is selected, every transition is an event
            if state.next_event_to_execute < lang.traces.get_index(trace).unwrap().0.len() {
                vec![0]
            } else {
                vec![]
            }
        } else {
            // first step: select a trace
            (0..lang.number_of_traces()).collect()
        }
    }

    pub fn is_final_state(lang: &FiniteStochasticLanguage, state: &LangState) -> bool {
        if let Some(trace) = state.trace {
            state.next_event_to_execute == lang.traces.get_index(trace).unwrap().0.len()
        } else {
            false
        }
    }
}

pub mod stochastic_semantics {
    use crate::{
        FiniteStochasticLanguage, LangState, TransitionIndex,
        anyhow::{Result, anyhow},
        ebi_objects::finite_stochastic_language::semantics::is_final_state,
    };
    use ebi_bpmn::ebi_arithmetic::{Fraction, One, Zero};
    use std::sync::LazyLock;

    static ONE: LazyLock<Fraction> = LazyLock::new(|| Fraction::one());

    pub fn get_transition_weight<'a> (
        slang: &'a FiniteStochasticLanguage,
        state: &LangState,
        transition: TransitionIndex,
    ) -> Result<&'a Fraction> {
        if state.has_trace_been_selected() {
            Ok(slang
                .traces
                .get_index(transition)
                .ok_or_else(|| anyhow!("Transition not found."))?
                .1)
        } else {
            Ok(&*ONE)
        }
    }

    pub fn get_total_weight_of_enabled_transitions(
        lang: &FiniteStochasticLanguage,
        state: &LangState,
    ) -> Result<Fraction> {
        if is_final_state(lang, state) {
            Ok(Fraction::zero())
        } else {
            Ok(Fraction::one())
        }
    }
}

#[cfg(any(test, doctest, feature = "testactivities"))]
impl TestActivityKey for FiniteStochasticLanguage {
    fn test_activity_key(&self) {
        self.traces.iter().for_each(|(trace, _)| {
            trace
                .iter()
                .for_each(|activity| self.activity_key().assert_activity_is_of_key(activity))
        });
    }
}

#[cfg(test)]
mod tests {
    use crate::{
        ProcessTreeMarkupLanguage, StochasticLabelledPetriNet,
        StochasticNondeterministicFiniteAutomaton,
        ebi_objects::finite_stochastic_language::{
            FiniteStochasticLanguage,
            semantics::{execute_transition, get_initial_state, is_final_state},
        },
        traits::number_of_traces::NumberOfTraces,
    };
    use ebi_activity_key::{HasActivityKey, TestActivityKey, TranslateActivityKey};
    use ebi_bpmn::ebi_arithmetic::{Fraction, Zero};
    use std::fs;

    #[test]
    fn empty_slang() {
        let fin = fs::read_to_string("testfiles/empty.slang").unwrap();
        let mut slang = fin.parse::<FiniteStochasticLanguage>().unwrap();
        slang.normalise();

        assert_eq!(slang.number_of_traces(), 0);
        assert_eq!(
            slang.traces.values().fold(Fraction::zero(), |mut x, y| {
                x += y;
                x
            }),
            Fraction::zero()
        );
    }

    #[test]
    fn slang_to_slpn_via_snfa() {
        let fin = fs::read_to_string("testfiles/ba-aa-ab.slang").unwrap();
        let slang = fin.parse::<FiniteStochasticLanguage>().unwrap();
        slang.to_string();

        let snfa = StochasticNondeterministicFiniteAutomaton::from(slang);
        snfa.to_string();

        let slpn = StochasticLabelledPetriNet::from(snfa);
        slpn.to_string();
    }

    #[test]
    fn translate() {
        let fin = fs::read_to_string("testfiles/a-b.slang").unwrap();
        let mut model1 = fin.parse::<FiniteStochasticLanguage>().unwrap();

        let fin2 = fs::read_to_string("testfiles/aa-ab-ba.ptml").unwrap();
        let mut model2 = fin2.parse::<ProcessTreeMarkupLanguage>().unwrap();

        model1.translate_using_activity_key(model2.activity_key_mut());

        model2.test_activity_key();
        model1.test_activity_key();
    }

    #[test]
    fn semantics() {
        let fin = fs::read_to_string("testfiles/aa.slang").unwrap();
        let slang = fin.parse::<FiniteStochasticLanguage>().unwrap();

        let mut state = get_initial_state(&slang).unwrap();

        assert!(!is_final_state(&slang, &state));

        execute_transition(&mut state, 0);

        assert!(!is_final_state(&slang, &state));

        execute_transition(&mut state, 0);

        println!("{:?}", state);

        assert!(!is_final_state(&slang, &state));

        execute_transition(&mut state, 0);

        assert!(is_final_state(&slang, &state));
    }
}
