use crate::{
    Activity, ActivityKey, ActivityKeyTranslator, Exportable, HasActivityKey, Importable, Infoable,
    IntoRefTraceIterator, NumberOfTraces, TranslateActivityKey,
    constants::ebi_object::EbiObject,
    iterators::{
        parallel_ref_trace_iterator::ParallelRefTraceIterator::{self},
        ref_trace_iterator::RefTraceIterator,
    },
    line_reader::LineReader,
    traits::importable::{ImporterParameter, ImporterParameterValues, from_string},
};
#[cfg(any(test, doctest, feature = "testactivities"))]
use ebi_activity_key::TestActivityKey;
use ebi_bpmn::ebi_arithmetic::anyhow::{Context, Result, anyhow};
use ebi_derive::ActivityKey;
use fnv::FnvBuildHasher;
use indexmap::{
    IndexSet,
    set::{IntoIter, Iter, MutableValues},
};
use rayon::iter::{IntoParallelIterator, IntoParallelRefIterator};
use std::{fmt::Display, io::BufRead};

pub(crate) type Set = IndexSet<Vec<Activity>, FnvBuildHasher>;

pub const HEADER: &str = "finite language";

#[derive(ActivityKey, Clone, Debug, Default)]
pub struct FiniteLanguage {
    pub activity_key: ActivityKey,
    pub traces: Set,
}

impl FiniteLanguage {
    pub fn new_with_activity_key_from<T>(obj: &T) -> Self
    where
        T: HasActivityKey,
    {
        Self {
            activity_key: obj.activity_key().clone(),
            traces: IndexSet::default(),
        }
    }

    pub fn new_with_activity_key(activity_key: ActivityKey) -> Self {
        Self {
            activity_key,
            traces: Set::default(),
        }
    }

    pub fn new_hashmap() -> Set {
        Set::default()
    }

    pub fn push_string(&mut self, trace: Vec<String>) {
        self.traces.insert(self.activity_key.process_trace(&trace));
    }

    pub fn push(&mut self, trace: Vec<Activity>) {
        self.traces.insert(trace);
    }

    /// Removes the traces for which `f` return false.
    /// Traces may be changed by `f`.
    pub fn retain_traces_mut<F>(&mut self, f: &mut F)
    where
        F: FnMut(&Vec<Activity>) -> bool,
    {
        //get our hands free to change the traces without cloning
        let mut traces = Set::default();
        std::mem::swap(&mut self.traces, &mut traces);

        traces = traces
            .into_iter()
            .filter_map(|mut trace| if f(&mut trace) { Some(trace) } else { None })
            .collect();

        //swap the the traces back
        std::mem::swap(&mut self.traces, &mut traces);
    }
}

impl TranslateActivityKey for FiniteLanguage {
    fn translate_using_activity_key(&mut self, to_activity_key: &mut ActivityKey) {
        let translator = ActivityKeyTranslator::new(&self.activity_key, to_activity_key);

        //An [IndexMap] keeps order and therefore we may change the traces directly without re-hashing
        self.traces.retain2(|trace| {
            translator.translate_trace_mut(trace);
            true
        });

        self.activity_key = to_activity_key.clone();
    }
}

impl Exportable for FiniteLanguage {
    fn export_from_object(object: EbiObject, f: &mut dyn std::io::Write) -> Result<()> {
        match object {
            EbiObject::EventLog(log) => Into::<Self>::into(log).export(f),
            EbiObject::EventLogTraceAttributes(log) => Into::<Self>::into(log).export(f),
            EbiObject::EventLogXes(log) => Into::<Self>::into(log).export(f),
            EbiObject::EventLogCsv(log) => Into::<Self>::into(log).export(f),
            EbiObject::FiniteLanguage(slang) => slang.export(f),
            EbiObject::FiniteStochasticLanguage(slang) => Into::<Self>::into(slang).export(f),
            _ => Err(anyhow!(
                "Cannote export {} {} as a finite language.",
                object.get_type().get_article(),
                object.get_type()
            )),
        }
    }

    fn export(&self, f: &mut dyn std::io::Write) -> Result<()> {
        Ok(write!(f, "{}", self)?)
    }
}

impl Infoable for FiniteLanguage {
    fn info(&self, f: &mut impl std::io::Write) -> Result<()> {
        writeln!(f, "Number of traces\t{}", self.traces.len())?;
        writeln!(
            f,
            "Number of events\t{}",
            self.traces.iter().map(|t| t.len()).sum::<usize>()
        )?;
        writeln!(f, "Number of activities\t{}", self.activity_key().len())?;

        writeln!(f)?;
        self.activity_key().info(f)?;

        Ok(writeln!(f)?)
    }
}

impl Display for FiniteLanguage {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        writeln!(f, "{}", HEADER)?;
        writeln!(f, "# number of traces\n{}", self.number_of_traces())?;

        for (pos, trace) in self.traces.iter().enumerate() {
            writeln!(f, "# trace {}", pos)?;

            writeln!(f, "# number of events\n{}", trace.len())?;
            for activity in trace {
                LineReader::write_multiline_activity(f, activity, &self.activity_key)?;
            }
        }

        write!(f, "")
    }
}

impl Importable for FiniteLanguage {
    const FILE_FORMAT_SPECIFICATION_LATEX: &str =
        "A finite language is a line-based structure. Lines starting with a \\# are ignored.
    This first line is exactly `finite language'.
    The second line is the number of traces in the language.
    For each trace, the first line contains the number of events in the trace.
    Then, each subsequent line contains the activity name of one event.
    For a single-line event, escape a starting `\\$' by doubling it to `\\$'.
    For a multiline event, start with a line `\\$multiline', and end with a line `multiline\\$'
    To end any line end with `\\$', double it to `\\$\\$'.
    
    For instance:
    \\lstinputlisting[language=ebilines, style=boxed]{../testfiles/aa-ab-ba.lang}";

    const IMPORTER_PARAMETERS: &[ImporterParameter] = &[];

    fn import_as_object(
        reader: &mut dyn BufRead,
        parameter_values: &ImporterParameterValues,
    ) -> Result<EbiObject> {
        Ok(EbiObject::FiniteLanguage(Self::import(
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
            .context("failed to read number of places")?;

        let mut traces = Set::default();
        let mut activity_key = ActivityKey::default();
        for trace_i in 0..number_of_traces {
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
                    format!("failed to read event {} of trace {}", event_i, trace_i)
                })?);
            }

            if !traces.insert(trace) {
                return Err(anyhow!(
                    "trace {} ending at line {} appears twice in language",
                    trace_i,
                    lreader.get_last_line_number()
                ));
            }
        }

        Ok(Self {
            activity_key,
            traces,
        })
    }
}
from_string!(FiniteLanguage);

impl NumberOfTraces for FiniteLanguage {
    fn number_of_traces(&self) -> usize {
        self.traces.len()
    }

    fn number_of_events(&self) -> usize {
        self.traces.iter().map(|t| t.len()).sum()
    }
}

impl IntoRefTraceIterator for FiniteLanguage {
    fn iter_traces(&self) -> RefTraceIterator<'_> {
        RefTraceIterator::HashSet(self.traces.iter())
    }

    fn par_iter_traces(&self) -> ParallelRefTraceIterator<'_> {
        ParallelRefTraceIterator::HashSet((&self.traces).into())
    }
}

impl IntoIterator for FiniteLanguage {
    type Item = Vec<Activity>;
    type IntoIter = IntoIter<Vec<Activity>>;

    fn into_iter(self) -> Self::IntoIter {
        self.traces.into_iter()
    }
}

impl<'a> IntoIterator for &'a FiniteLanguage {
    type Item = &'a Vec<Activity>;
    type IntoIter = Iter<'a, Vec<Activity>>;

    fn into_iter(self) -> Self::IntoIter {
        self.traces.iter()
    }
}

impl IntoParallelIterator for FiniteLanguage {
    type Iter = indexmap::set::rayon::IntoParIter<Vec<Activity>>;
    type Item = Vec<Activity>;

    fn into_par_iter(self) -> Self::Iter {
        self.traces.into_par_iter()
    }
}

impl<'a> IntoParallelIterator for &'a FiniteLanguage {
    type Iter = indexmap::set::rayon::ParIter<'a, Vec<Activity>>;
    type Item = &'a Vec<Activity>;

    fn into_par_iter(self) -> Self::Iter {
        self.traces.par_iter()
    }
}

pub mod semantics {
    use crate::{FiniteLanguage, NumberOfTraces, TransitionIndex};
    use std::fmt::{Display, Formatter};

    #[derive(Clone, Eq, PartialEq, Hash, Debug)]
    pub struct LangState {
        /// The number of the trace if it has been selected.
        pub(crate) trace: Option<usize>,
        pub(crate) next_event_to_execute: usize,
    }

    impl LangState {
        pub fn has_trace_been_selected(&self) -> bool {
            self.trace.is_some()
        }
    }

    impl Display for LangState {
        fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
            write!(
                f,
                "trace: {:?}, next event: {:?}",
                self.trace, self.next_event_to_execute
            )
        }
    }

    macro_rules! semantics_for_lang {
        ($t:ty) => {
            pub fn get_initial_state(lang: &$t) -> Option<$crate::LangState> {
                if !$crate::NumberOfTraces::number_of_traces(lang) == 0 {
                    Some($crate::LangState {
                        trace: None,
                        next_event_to_execute: 0,
                    })
                } else {
                    None
                }
            }

            pub fn execute_transition(
                state: &mut $crate::LangState,
                transition: $crate::TransitionIndex,
            ) {
                if state.trace.is_some() {
                    // transition = event
                    state.next_event_to_execute += 1;
                } else {
                    // transition = select trace
                    state.trace = Some(transition);
                    state.next_event_to_execute = 0;
                }
            }

            pub fn is_final_state(lang: &$t, state: &$crate::LangState) -> bool {
                if state.trace.is_some() {
                    state.next_event_to_execute >= $crate::NumberOfTraces::number_of_traces(lang)
                } else {
                    true
                }
            }

            pub fn is_transition_silent(state: &$crate::LangState) -> bool {
                //only the trace selection is silent
                state.trace.is_none()
            }
        };
    }
    use ebi_activity_key::Activity;
    pub(crate) use semantics_for_lang;
    semantics_for_lang!(FiniteLanguage);

    pub fn get_transition_activity(lang: &FiniteLanguage, state: &LangState) -> Option<Activity> {
        lang.traces
            .get_index(state.trace?)?
            .get(state.next_event_to_execute)
            .copied()
    }

    pub fn get_enabled_transitions(
        lang: &FiniteLanguage,
        state: &LangState,
    ) -> Vec<TransitionIndex> {
        if let Some(trace) = state.trace {
            // once a trace is selected, every transition is an event
            if state.next_event_to_execute < lang.traces.get_index(trace).unwrap().len() {
                vec![0]
            } else {
                vec![]
            }
        } else {
            // first step: select a trace
            (0..lang.number_of_traces()).collect()
        }
    }
}

#[cfg(any(test, doctest, feature = "testactivities"))]
impl TestActivityKey for FiniteLanguage {
    fn test_activity_key(&self) {
        self.traces.iter().for_each(|trace| {
            trace
                .iter()
                .for_each(|activity| self.activity_key().assert_activity_is_of_key(activity))
        });
    }
}

#[cfg(test)]
mod test {
    use crate::{FiniteLanguage, ProcessTreeMarkupLanguage};
    use ebi_activity_key::{HasActivityKey, TestActivityKey, TranslateActivityKey};
    use std::fs;

    #[test]
    fn translate() {
        let fin = fs::read_to_string("testfiles/ba.lang").unwrap();
        let mut model1 = fin.parse::<FiniteLanguage>().unwrap();

        let fin2 = fs::read_to_string("testfiles/aa-ab-ba.ptml").unwrap();
        let mut model2 = fin2.parse::<ProcessTreeMarkupLanguage>().unwrap();

        model1.translate_using_activity_key(model2.activity_key_mut());

        model2.test_activity_key();
        model1.test_activity_key();
    }
}
