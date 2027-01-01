use super::{
    deterministic_finite_automaton::DeterministicFiniteAutomaton,
    directly_follows_graph::DirectlyFollowsGraph, directly_follows_model::DirectlyFollowsModel,
    process_tree::ProcessTree,
    stochastic_deterministic_finite_automaton::StochasticDeterministicFiniteAutomaton,
    stochastic_directly_follows_model::StochasticDirectlyFollowsModel,
    stochastic_labelled_petri_net::StochasticLabelledPetriNet,
    stochastic_process_tree::StochasticProcessTree,
};
use crate::{
    Activity, ActivityKey, ActivityKeyTranslator, Exportable, Graphable, HasActivityKey,
    Importable, Infoable, NondeterministicFiniteAutomaton,
    StochasticNondeterministicFiniteAutomaton, TranslateActivityKey,
    constants::ebi_object::EbiObject,
    ebi_objects::{
        labelled_petri_net::semantics::marking::Marking,
        partially_ordered_workflow_language::PartiallyOrderedWorkflowLanguage,
    },
    line_reader::LineReader,
    traits::{
        graphable,
        importable::{ImporterParameter, ImporterParameterValues, from_string},
    },
};
#[cfg(any(test, doctest, feature = "testactivities"))]
use ebi_activity_key::TestActivityKey;
use ebi_bpmn::{
    ebi_arithmetic::anyhow::{Context, Ok, Result, anyhow},
    if_not::IfNot,
};
use ebi_derive::ActivityKey;
use layout::topo::layout::VisualGraph;
use std::{
    fmt::{self, Debug},
    io::BufRead,
};

pub type TransitionIndex = usize;

pub const HEADER: &str = "labelled Petri net";

#[derive(Clone, Debug, ActivityKey)]
pub struct LabelledPetriNet {
    pub activity_key: ActivityKey,
    pub initial_marking: Option<Marking>,
    pub labels: Vec<Option<Activity>>,
    pub place2output_transitions: Vec<Vec<usize>>,
    pub transition2input_places: Vec<Vec<usize>>,
    pub transition2output_places: Vec<Vec<usize>>,
    pub transition2input_places_cardinality: Vec<Vec<u64>>,
    pub transition2output_places_cardinality: Vec<Vec<u64>>, //fields are the same as in StochasticLabelledPetriNet
}

impl Default for LabelledPetriNet {
    fn default() -> Self {
        Self {
            activity_key: ActivityKey::default(),
            initial_marking: Some(Marking::new(0)),
            labels: vec![],
            place2output_transitions: vec![],
            transition2input_places: vec![],
            transition2output_places: vec![],
            transition2input_places_cardinality: vec![],
            transition2output_places_cardinality: vec![],
        }
    }
}

impl LabelledPetriNet {
    pub fn new_with_activity_key(activity_key: ActivityKey) -> Self {
        Self {
            activity_key,
            initial_marking: Some(Marking::new(0)),
            labels: vec![],
            place2output_transitions: vec![],
            transition2input_places: vec![],
            transition2output_places: vec![],
            transition2input_places_cardinality: vec![],
            transition2output_places_cardinality: vec![],
        }
    }

    pub fn new_empty_language() -> Self {
        Self {
            activity_key: ActivityKey::default(),
            initial_marking: None,
            labels: vec![None],
            place2output_transitions: vec![],
            transition2input_places: vec![vec![]],
            transition2output_places: vec![vec![]],
            transition2input_places_cardinality: vec![vec![]],
            transition2output_places_cardinality: vec![vec![]],
        }
    }

    pub fn get_number_of_places(&self) -> usize {
        self.place2output_transitions.len()
    }

    pub fn get_number_of_transitions(&self) -> usize {
        self.transition2input_places.len()
    }

    pub fn get_initial_marking(&self) -> &Option<Marking> {
        &self.initial_marking
    }

    pub fn is_transition_silent(&self, transition: TransitionIndex) -> bool {
        self.labels[transition].is_none()
    }

    pub fn transition_to_activity(&self, transition: TransitionIndex) -> Option<Activity> {
        self.labels[transition]
    }

    /// Returns an iterator over (transition, cardinality) for each outgoing arc.
    /// Expensive method.
    pub fn get_outgoing_transitions(
        &self,
        place: usize,
    ) -> Option<impl Iterator<Item = (TransitionIndex, u64)>> {
        if place >= self.place2output_transitions.len() {
            return None;
        }

        Some(
            self.transition2input_places
                .iter()
                .zip(self.transition2input_places_cardinality.iter())
                .enumerate()
                .flat_map(move |(transition, (places, cardinalities))| {
                    places.iter().zip(cardinalities.iter()).filter_map(
                        move |(place_2, cardinality)| {
                            if *place_2 == place {
                                Some((transition, *cardinality))
                            } else {
                                None
                            }
                        },
                    )
                }),
        )
    }

    /// Returns an iterator over (place, cardinality) for each outgoing arc.
    /// Cheap method.
    pub fn get_outgoing_places(
        &self,
        transition: TransitionIndex,
    ) -> Option<impl Iterator<Item = (TransitionIndex, u64)>> {
        if transition >= self.transition2input_places.len() {
            return None;
        }

        Some(
            self.transition2output_places
                .get(transition)
                .unwrap()
                .iter()
                .copied()
                .zip(
                    self.transition2output_places_cardinality
                        .get(transition)
                        .unwrap()
                        .iter()
                        .copied(),
                ),
        )
    }

    /// Returns an iterator over (place, cardinality) for each incoming arc.
    /// Cheap method.
    pub fn get_incoming_places(
        &self,
        transition: TransitionIndex,
    ) -> Option<impl Iterator<Item = (TransitionIndex, u64)>> {
        if transition >= self.transition2input_places.len() {
            return None;
        }

        Some(
            self.transition2input_places
                .get(transition)
                .unwrap()
                .iter()
                .copied()
                .zip(
                    self.transition2input_places_cardinality
                        .get(transition)
                        .unwrap()
                        .iter()
                        .copied(),
                ),
        )
    }

    /// Returns an iterator over (transition, cardinality) for each incoming arc.
    /// Expensive method.
    pub fn get_incoming_transitions(
        &self,
        place: usize,
    ) -> Option<impl Iterator<Item = (TransitionIndex, u64)>> {
        if place >= self.place2output_transitions.len() {
            return None;
        }

        Some(
            self.transition2output_places
                .iter()
                .zip(self.transition2output_places_cardinality.iter())
                .enumerate()
                .flat_map(move |(transition, (places, cardinalities))| {
                    places.iter().zip(cardinalities.iter()).filter_map(
                        move |(place_2, cardinality)| {
                            if *place_2 == place {
                                Some((transition, *cardinality))
                            } else {
                                None
                            }
                        },
                    )
                }),
        )
    }

    pub fn add_place(&mut self) -> usize {
        let place = self.get_number_of_places();
        self.place2output_transitions.push(vec![]);
        if let Some(initial_marking) = &mut self.initial_marking {
            initial_marking.add_place();
        }
        place
    }

    pub fn get_initial_marking_mut(&mut self) -> &mut Option<Marking> {
        &mut self.initial_marking
    }

    pub fn add_transition(&mut self, label: Option<Activity>) -> TransitionIndex {
        self.labels.push(label);
        self.transition2input_places.push(vec![]);
        self.transition2input_places_cardinality.push(vec![]);
        self.transition2output_places.push(vec![]);
        self.transition2output_places_cardinality.push(vec![]);
        self.transition2input_places.len() - 1
    }

    pub fn add_transition_place_arc(
        &mut self,
        from_transition: TransitionIndex,
        to_place: usize,
        cardinality: u64,
    ) -> Result<()> {
        if from_transition >= self.transition2input_places.len() {
            return Err(anyhow!(
                "non-existing transition {} referenced, while there are {}",
                from_transition,
                self.transition2input_places.len()
            ));
        }

        if to_place >= self.get_number_of_places() {
            return Err(anyhow!(
                "non-existing place {} referenced, while there are {}",
                to_place,
                self.get_number_of_places()
            ));
        }

        if let Some(pos) = self.transition2output_places[from_transition]
            .iter()
            .position(|p| *p == to_place)
        {
            self.transition2output_places_cardinality[from_transition][pos] += cardinality;
        } else {
            self.transition2output_places[from_transition].push(to_place);
            self.transition2output_places_cardinality[from_transition].push(cardinality);
        }

        Ok(())
    }

    pub fn add_place_transition_arc(
        &mut self,
        from_place: usize,
        to_transition: TransitionIndex,
        cardinality: u64,
    ) -> Result<()> {
        if to_transition >= self.transition2input_places.len() {
            return Err(anyhow!(
                "non-existing transition {} referenced, while there are {}",
                to_transition,
                self.transition2input_places.len()
            ));
        }

        if from_place >= self.get_number_of_places() {
            return Err(anyhow!(
                "non-existing place {} referenced, while there are {}",
                from_place,
                self.get_number_of_places()
            ));
        }

        let p2t = self
            .place2output_transitions
            .get_mut(from_place)
            .and_if_not("Place not found")?;
        if !p2t.contains(&to_transition) {
            p2t.push(to_transition);
        }

        if let Some(pos) = self.transition2input_places[to_transition]
            .iter()
            .position(|p| *p == from_place)
        {
            self.transition2input_places_cardinality[to_transition][pos] += cardinality;
        } else {
            self.transition2input_places[to_transition].push(from_place);
            self.transition2input_places_cardinality[to_transition].push(cardinality);
        }
        Ok(())
    }

    /// Remove a transition and all its arcs.
    /// May shift the indices of the remaining transitions.
    pub fn remove_transition(&mut self, transition: TransitionIndex) -> Result<()> {
        if transition >= self.labels.len() {
            return Err(anyhow!(
                "Transition {} cannot be removed as it does not exist.",
                transition
            ));
        }
        self.labels.remove(transition);
        self.place2output_transitions.iter_mut().for_each(|l| {
            l.retain_mut(|x| {
                if *x == transition {
                    //remove transition
                    false
                } else if *x > transition {
                    *x -= 1;
                    true
                } else {
                    true
                }
            })
        });
        self.transition2input_places.remove(transition);
        self.transition2input_places_cardinality.remove(transition);
        self.transition2output_places.remove(transition);
        self.transition2output_places_cardinality.remove(transition);

        Ok(())
    }

    /// Remove a place and all its arcs.
    /// May shift the indices of the remaining places.
    pub fn remove_place(&mut self, place: usize) -> Result<()> {
        if place >= self.place2output_transitions.len() {
            return Err(anyhow!(
                "Cannot remove place {} as it does not exist.",
                place
            ));
        }

        if let Some(marking) = &mut self.initial_marking {
            marking.place2token.remove(place);
        }

        self.place2output_transitions.remove(place);
        {
            self.transition2input_places
                .iter_mut()
                .enumerate()
                .for_each(|(transition, l)| {
                    let mut i = 0;
                    l.retain_mut(|x| {
                        i += 1;
                        if *x == place {
                            //remove place
                            self.transition2input_places_cardinality[transition].remove(i - 1);
                            false
                        } else if *x > place {
                            *x -= 1;
                            true
                        } else {
                            true
                        }
                    })
                });
        }
        {
            self.transition2output_places
                .iter_mut()
                .enumerate()
                .for_each(|(transition, l)| {
                    let mut i = 0;
                    l.retain_mut(|x| {
                        i += 1;
                        if *x == place {
                            //remove place
                            self.transition2output_places_cardinality[transition].remove(i - 1);
                            false
                        } else if *x > place {
                            *x -= 1;
                            true
                        } else {
                            true
                        }
                    })
                });
        }

        Ok(())
    }

    pub fn incidence_vector(&self, transition: TransitionIndex) -> Vec<i128> {
        let mut vec2 = vec![0; self.get_number_of_places()];
        for (in_place_pos, in_place) in self.transition2input_places[transition].iter().enumerate()
        {
            vec2[*in_place] -=
                self.transition2input_places_cardinality[transition][in_place_pos] as i128;
        }
        for (out_place_pos, out_place) in
            self.transition2output_places[transition].iter().enumerate()
        {
            vec2[*out_place] +=
                self.transition2output_places_cardinality[transition][out_place_pos] as i128;
        }
        vec2
    }

    pub fn max_transition_input_arc_cardinality(&self) -> u64 {
        if let Some(x) = self
            .transition2input_places_cardinality
            .iter()
            .flatten()
            .max()
        {
            *x
        } else {
            0
        }
    }
}

impl TranslateActivityKey for LabelledPetriNet {
    fn translate_using_activity_key(&mut self, to_activity_key: &mut ActivityKey) {
        let translator = ActivityKeyTranslator::new(&self.activity_key, to_activity_key);
        self.labels.iter_mut().for_each(|activity| {
            if let Some(activity) = activity {
                translator.translate_activity_mut(activity)
            }
        });
        self.activity_key = to_activity_key.clone();
    }
}

impl Exportable for LabelledPetriNet {
    fn export_from_object(object: EbiObject, f: &mut dyn std::io::Write) -> Result<()> {
        match object {
            EbiObject::DeterministicFiniteAutomaton(dfa) => {
                <DeterministicFiniteAutomaton as Into<LabelledPetriNet>>::into(dfa).export(f)
            }
            EbiObject::NondeterministicFiniteAutomaton(dfa) => {
                <NondeterministicFiniteAutomaton as Into<LabelledPetriNet>>::into(dfa).export(f)
            }
            EbiObject::DirectlyFollowsGraph(dfm) => {
                <DirectlyFollowsGraph as Into<LabelledPetriNet>>::into(dfm).export(f)
            }
            EbiObject::DirectlyFollowsModel(dfm) => {
                <DirectlyFollowsModel as Into<LabelledPetriNet>>::into(dfm).export(f)
            }
            EbiObject::StochasticDirectlyFollowsModel(dfm) => {
                <StochasticDirectlyFollowsModel as Into<LabelledPetriNet>>::into(dfm).export(f)
            }
            EbiObject::LabelledPetriNet(lpn) => lpn.export(f),
            EbiObject::ProcessTree(tree) => {
                <ProcessTree as Into<LabelledPetriNet>>::into(tree).export(f)
            }
            EbiObject::StochasticProcessTree(tree) => {
                <StochasticProcessTree as Into<LabelledPetriNet>>::into(tree).export(f)
            }
            EbiObject::PartiallyOrderedWorkflowLanguage(powl) => {
                <PartiallyOrderedWorkflowLanguage as Into<LabelledPetriNet>>::into(powl).export(f)
            }
            EbiObject::StochasticDeterministicFiniteAutomaton(sdfa) => {
                <StochasticDeterministicFiniteAutomaton as Into<LabelledPetriNet>>::into(sdfa)
                    .export(f)
            }
            EbiObject::StochasticNondeterministicFiniteAutomaton(sdfa) => {
                <StochasticNondeterministicFiniteAutomaton as Into<LabelledPetriNet>>::into(sdfa)
                    .export(f)
            }
            EbiObject::StochasticLabelledPetriNet(slpn) => {
                <StochasticLabelledPetriNet as Into<LabelledPetriNet>>::into(slpn).export(f)
            }

            EbiObject::BusinessProcessModelAndNotation(_) => {
                Err(anyhow!("cannot export BPMN as LPN."))
            }
            EbiObject::StochasticBusinessProcessModelAndNotation(_) => {
                Err(anyhow!("cannot export SBPMN as LPN."))
            }
            EbiObject::EventLog(_) => Err(anyhow!("Cannot export event log as LPN.")),
            EbiObject::EventLogCsv(_) => Err(anyhow!("Cannot export event log as LPN.")),
            EbiObject::EventLogEventAttributes(_) => {
                Err(anyhow!("Cannot export event log as LPN."))
            }
            EbiObject::EventLogOcel(_) => Err(anyhow!("Cannot export event log as LPN.")),
            EbiObject::EventLogPython(_) => Err(anyhow!("Cannot export event log as LPN.")),
            EbiObject::EventLogTraceAttributes(_) => {
                Err(anyhow!("Cannot export event log as LPN."))
            }
            EbiObject::EventLogXes(_) => Err(anyhow!("Cannot export event log as LPN.")),
            EbiObject::Executions(_) => Err(anyhow!("Cannot export executions as LPN.")),
            EbiObject::FiniteLanguage(_) => Err(anyhow!("Cannot export finite language as LPN.")),
            EbiObject::FiniteStochasticLanguage(_) => {
                Err(anyhow!("Cannot export finite stochastic language as LPN."))
            }
            EbiObject::FiniteStochasticPartiallyOrderedLanguage(_) => Err(anyhow!(
                "Cannot export finite stochastic partially ordered language as LPN."
            )),
            EbiObject::LanguageOfAlignments(_) => {
                Err(anyhow!("Cannot export language of alignments as LPN."))
            }
            EbiObject::LogOfAlignments(_) => {
                Err(anyhow!("Cannot export log of alignments as LPN."))
            }
            EbiObject::StochasticLanguageOfAlignments(_) => Err(anyhow!(
                "Cannot export stochastic language of alignments as LPN."
            )),
            EbiObject::ScalableVectorGraphics(_) => {
                Err(anyhow!("Cannot export scalable vector graphics as LPN."))
            }
            EbiObject::PortableDocumentFormat(_) => {
                Err(anyhow!("Cannot export portable document format as LPN."))
            }
            EbiObject::PortableNetworkGraphics(_) => {
                Err(anyhow!("Cannot export portable network graphics as LPN."))
            }
        }
    }

    fn export(&self, f: &mut dyn std::io::Write) -> Result<()> {
        Ok(write!(f, "{}", self)?)
    }
}

impl Infoable for LabelledPetriNet {
    fn info(&self, f: &mut impl std::io::Write) -> Result<()> {
        writeln!(f, "Number of places\t\t{}", self.get_number_of_places())?;
        writeln!(
            f,
            "Number of transitions\t\t{}",
            self.transition2input_places.len()
        )?;
        writeln!(f, "Number of activities\t\t{}", self.activity_key().len())?;
        writeln!(
            f,
            "Number of silent transitions\t{}",
            (0..self.transition2input_places.len())
                .into_iter()
                .filter(|transition| self.is_transition_silent(*transition))
                .count()
        )?;

        writeln!(f)?;
        self.activity_key().info(f)?;

        Ok(writeln!(f)?)
    }
}

impl fmt::Display for LabelledPetriNet {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        writeln!(f, "{}", HEADER)?;
        writeln!(f, "# number of places\n{}", self.get_number_of_places())?;

        if let Some(initial_marking) = &self.initial_marking {
            writeln!(f, "# initial marking")?;
            for place in initial_marking.get_place2token() {
                writeln!(f, "{}", place)?;
            }

            writeln!(
                f,
                "# number of transitions\n{}",
                self.transition2input_places.len()
            )?;

            for transition in 0..self.transition2input_places.len() {
                writeln!(f, "# transition {}", transition)?;

                if let Some(activity) = self.transition_to_activity(transition) {
                    writeln!(
                        f,
                        "label {}",
                        self.activity_key.activity_to_label(&activity)
                    )?;
                } else {
                    writeln!(f, "silent")?;
                }

                let number_of_input_places = self.transition2input_places[transition]
                    .iter()
                    .enumerate()
                    .map(|(pos, _)| self.transition2input_places_cardinality[transition][pos])
                    .sum::<u64>();
                writeln!(f, "# number of input places\n{}", number_of_input_places)?;
                for (pos, place) in self.transition2input_places[transition].iter().enumerate() {
                    for _ in 0..self.transition2input_places_cardinality[transition][pos] {
                        writeln!(f, "{}", place)?;
                    }
                }

                let number_of_output_places = self.transition2output_places[transition]
                    .iter()
                    .enumerate()
                    .map(|(pos, _)| self.transition2output_places_cardinality[transition][pos])
                    .sum::<u64>();
                writeln!(f, "# number of output places\n{}", number_of_output_places)?;
                for (pos, place) in self.transition2output_places[transition].iter().enumerate() {
                    for _ in 0..self.transition2output_places_cardinality[transition][pos] {
                        writeln!(f, "{}", place)?;
                    }
                }
            }
        } else {
            writeln!(f, "empty language")?;
        }

        write!(f, "")
    }
}

impl Importable for LabelledPetriNet {
    const FILE_FORMAT_SPECIFICATION_LATEX: &str = "A labelled Petri net is a line-based structure. Lines starting with a \\# are ignored.
    This first line is exactly `labelled Petri net'.
    If the second is line is exactly `empty language', then the model is considered to have an empty language and parsing stops.
    Otherwise, the second line is the number of places in the net.
    The lines thereafter contain the initial marking: each place has its own line with the number of tokens on that place in the initial marking.
    The next line is the number of transitions in the net.
    Then, for each transition, the following lines are next: 
    (i) the word `silent' or the word `label ' directly followed by the activity label, or a line with `multiline label' followed by the label, terminated with a line `multiline\\$' (a `\\$' at each line end can be escaped with `\\$\\$');
    (ii) the number of input places, followed by a line for each input place with the index of the place;
    (iii) the number of output places, followed by a line for each output place with the index of the place.
    
    For instance:
    \\lstinputlisting[language=ebilines, style=boxed]{../testfiles/aa-ab-ba.lpn}";

    const IMPORTER_PARAMETERS: &[ImporterParameter] = &[];

    fn import_as_object(
        reader: &mut dyn BufRead,
        parameter_values: &ImporterParameterValues,
    ) -> Result<EbiObject> {
        Ok(EbiObject::LabelledPetriNet(Self::import(
            reader,
            parameter_values,
        )?))
    }

    fn import(reader: &mut dyn BufRead, _: &ImporterParameterValues) -> Result<Self> {
        let mut lreader = LineReader::new(reader);

        let head = lreader
            .next_line_string()
            .with_context(|| format!("failed to read header, which should be {}", HEADER))?;
        if head != HEADER {
            return Err(anyhow!(
                "first line should be exactly `{}`, but found `{}` on line `{}`",
                HEADER,
                lreader.get_last_line(),
                lreader.get_last_line_number()
            ));
        }

        let mut activity_key = ActivityKey::default();

        let number_of_places_line = lreader
            .next_line_string()
            .with_context(|| "Attempting to read `empty language' or a number of places.")?;
        let number_of_places = if number_of_places_line.trim() == "empty language" {
            return Ok(Self::new_empty_language());
        } else {
            number_of_places_line
                .parse::<usize>()
                .with_context(|| anyhow!("Failed to read number of places."))?
        };
        let mut place2input_transitions = vec![vec![]; number_of_places];
        let mut place2output_transitions = vec![vec![]; number_of_places];

        //read initial marking
        let mut initial_marking = vec![0u64; number_of_places];
        for place in 0..number_of_places {
            initial_marking[place] = lreader
                .next_line_natural()
                .with_context(|| format!("failed to read initial marking of place {}", place))?;
        }

        //read transitions
        let number_of_transitions = lreader
            .next_line_index()
            .context("failed to read number of transitions")?;

        let mut labels = Vec::with_capacity(number_of_transitions);
        let mut transition2input_places: Vec<Vec<usize>> = vec![vec![]; number_of_transitions];
        let mut transition2output_places: Vec<Vec<usize>> = vec![vec![]; number_of_transitions];
        let mut transition2input_places_cardinality: Vec<Vec<u64>> =
            vec![vec![]; number_of_transitions];
        let mut transition2output_places_cardinality: Vec<Vec<u64>> =
            vec![vec![]; number_of_transitions];

        for transition in 0..number_of_transitions {
            //read label
            labels.push(
                lreader
                    .next_activity_or_silent(&mut activity_key)
                    .with_context(|| anyhow!("Read label of transition {}.", transition))?,
            );

            //read input places
            {
                let number_of_input_places = lreader.next_line_index().with_context(|| {
                    format!(
                        "Failed to read number of input places of transition {}.",
                        transition
                    )
                })?;
                for p in 0..number_of_input_places {
                    let place = lreader.next_line_index().with_context(|| {
                        format!(
                            "Failed to read input place number {} of transition {}.",
                            p, transition
                        )
                    })?;

                    if place >= number_of_places {
                        return Err(anyhow!(
                            "Non-existing place referenced for transition {}, input place number {}, at line {}; found `{}`.",
                            transition,
                            p,
                            lreader.get_last_line_number(),
                            lreader.get_last_line()
                        ));
                    }

                    if !place2output_transitions[place].contains(&transition) {
                        place2output_transitions[place].push(transition);
                    }

                    if let Some(pos) = transition2input_places[transition]
                        .iter()
                        .position(|p| *p == place)
                    {
                        transition2input_places_cardinality[transition][pos] += 1;
                    } else {
                        transition2input_places[transition].push(place);
                        transition2input_places_cardinality[transition].push(1);
                    }
                }
            }

            //read output places
            {
                let number_of_output_places = lreader.next_line_index().with_context(|| {
                    format!(
                        "failed to read number of output places of transition {}",
                        transition
                    )
                })?;
                for p in 0..number_of_output_places {
                    let place = lreader.next_line_index().with_context(|| {
                        format!(
                            "failed to read output place number {} of transition {}",
                            p, transition
                        )
                    })?;

                    if place >= number_of_places {
                        return Err(anyhow!(
                            "non-existing place referenced for transition {}, output place number {}, at line {}; found `{}`",
                            transition,
                            p,
                            lreader.get_last_line_number(),
                            lreader.get_last_line()
                        ));
                    }

                    if !place2input_transitions[place].contains(&transition) {
                        place2input_transitions[place].push(transition);
                    }

                    if let Some(pos) = transition2output_places[transition]
                        .iter()
                        .position(|p| *p == place)
                    {
                        transition2output_places_cardinality[transition][pos] += 1;
                    } else {
                        transition2output_places[transition].push(place);
                        transition2output_places_cardinality[transition].push(1);
                    }
                }
            }
        }

        Ok(LabelledPetriNet {
            activity_key,
            initial_marking: Some(Marking {
                place2token: initial_marking,
            }),
            labels,
            place2output_transitions,
            transition2input_places,
            transition2output_places,
            transition2input_places_cardinality,
            transition2output_places_cardinality,
        })
    }
}
from_string!(LabelledPetriNet);

impl Graphable for LabelledPetriNet {
    fn to_dot(&self) -> Result<VisualGraph> {
        let mut graph = VisualGraph::new(layout::core::base::Orientation::LeftToRight);

        if let Some(initial_marking) = &self.initial_marking {
            let mut places = vec![];
            for place in 0..self.get_number_of_places() {
                let label = if let Some(marked) = initial_marking.place2token.get(place) {
                    if marked > &0 {
                        marked.to_string()
                    } else {
                        "".to_string()
                    }
                } else {
                    "".to_string()
                };

                places.push(graphable::create_place(&mut graph, &label));
            }

            for transition in 0..self.transition2input_places.len() {
                let node = if let Some(activity) = self.transition_to_activity(transition) {
                    graphable::create_transition(
                        &mut graph,
                        self.activity_key.activity_to_label(&activity),
                        "",
                    )
                } else {
                    graphable::create_silent_transition(&mut graph, "")
                };

                for (pos, inplace) in self.transition2input_places[transition].iter().enumerate() {
                    let place_node = places.get(*inplace).unwrap();
                    if self.transition2input_places_cardinality[transition][pos] > 1 {
                        graphable::create_edge(
                            &mut graph,
                            place_node,
                            &node,
                            &format!(
                                "{}",
                                self.transition2input_places_cardinality[transition][pos]
                            ),
                        );
                    } else {
                        graphable::create_edge(&mut graph, place_node, &node, "");
                    }
                }

                for (pos, outplace) in self.transition2output_places[transition].iter().enumerate()
                {
                    let place_node = places.get(*outplace).unwrap();
                    if self.transition2output_places_cardinality[transition][pos] > 1 {
                        graphable::create_edge(
                            &mut graph,
                            &node,
                            place_node,
                            &format!(
                                "{}",
                                self.transition2output_places_cardinality[transition][pos]
                            ),
                        );
                    } else {
                        graphable::create_edge(&mut graph, &node, place_node, "");
                    }
                }
            }
        } else {
            //empty initial marking
            graphable::create_transition(&mut graph, "empty language", "");
        }

        Ok(graph)
    }
}

pub mod semantics {
    use crate::{LPNMarking, LabelledPetriNet, TransitionIndex};

    pub(crate) mod marking {
        use bitvec::vec::BitVec;
        use ebi_bpmn::ebi_arithmetic::anyhow::{Result, anyhow};
        use std::{
            cmp::Ordering,
            fmt::{Debug, Display, Formatter},
            hash::Hasher,
            ops::MulAssign,
        };

        #[derive(Clone)]
        pub struct LPNMarking {
            pub marking: Marking,
            pub enabled_transitions: BitVec,
            pub number_of_enabled_transitions: usize,
        }

        impl LPNMarking {
            /**
             * Returns whether all places are at least equal, and at least one has a larger number of tokens.
             */
            pub fn is_larger_than(&self, other: &Self) -> bool {
                self.marking.is_larger_than(&other.marking)
            }

            pub fn is_larger_than_or_equal_to(&self, other: &Self) -> bool {
                self.marking.is_larger_than_or_equal_to(&other.marking)
            }

            pub fn is_final(&self) -> bool {
                self.number_of_enabled_transitions == 0
            }

            pub fn enabled_transitions(&self) -> &BitVec {
                &self.enabled_transitions
            }
        }

        impl Eq for LPNMarking {}

        impl std::hash::Hash for LPNMarking {
            fn hash<H: Hasher>(&self, state: &mut H) {
                self.marking.hash(state);
            }
        }

        impl PartialEq for LPNMarking {
            fn eq(&self, other: &Self) -> bool {
                self.marking == other.marking
            }
        }

        impl Display for LPNMarking {
            fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
                write!(f, "{}", self.marking)
            }
        }

        impl Debug for LPNMarking {
            fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
                write!(f, "{:?}", self.marking)
            }
        }

        /// A marking denotes a state of a Petri net.
        ///
        /// An [LPNMarking] can be used to traverse the markings of a Petri net.
        #[derive(Clone, PartialEq, Eq, Hash)]
        pub struct Marking {
            pub place2token: Vec<u64>, //for each place: number of tokens in that place
        }

        impl Marking {
            pub fn new(size: usize) -> Self {
                Marking {
                    place2token: vec![0; size],
                }
            }

            pub fn get(&self, place: usize) -> u64 {
                match self.place2token.get(place) {
                    Some(x) => *x,
                    None => 0,
                }
            }

            pub fn get_place2token(&self) -> &Vec<u64> {
                &self.place2token
            }

            pub fn from_vec(place2token: Vec<u64>) -> Self {
                Marking { place2token }
            }

            pub fn increase(&mut self, place: usize, amount: u64) -> Result<()> {
                if self.place2token[place] == u64::MAX - amount {
                    return Err(anyhow!(
                        "tried to put too many places in a marking for place {}",
                        place
                    ));
                }

                self.place2token[place] += amount;
                Ok(())
            }

            pub fn decrease(&mut self, place: usize, amount: u64) -> Result<()> {
                if self.place2token[place] < amount {
                    return Err(anyhow!(
                        "tried to obtain a negative number of places in a marking for place {}",
                        place
                    ));
                }
                self.place2token[place] -= amount;
                Ok(())
            }

            pub fn add_place(&mut self) {
                self.place2token.push(0);
            }

            /**
             * Returns whether all places are at least equal, and at least one has a larger number of tokens.
             */
            pub fn is_larger_than(&self, other: &Self) -> bool {
                let mut at_least_one_larger = false;
                for (me, you) in self.place2token.iter().zip(other.place2token.iter()) {
                    match me.partial_cmp(you) {
                        Some(Ordering::Equal) => {}
                        Some(Ordering::Greater) => {
                            return false;
                        }
                        Some(Ordering::Less) => at_least_one_larger = true,
                        None => return false,
                    }
                }

                at_least_one_larger
            }

            /**
             * Returns whether all places are at least equal.
             */
            pub fn is_larger_than_or_equal_to(&self, other: &Self) -> bool {
                for (me, you) in self.place2token.iter().zip(other.place2token.iter()) {
                    match me.partial_cmp(you) {
                        Some(Ordering::Equal) => {}
                        Some(Ordering::Greater) => {
                            return false;
                        }
                        Some(Ordering::Less) => {}
                        None => return false,
                    }
                }
                true
            }
        }

        impl From<Vec<u64>> for Marking {
            fn from(value: Vec<u64>) -> Self {
                Self { place2token: value }
            }
        }

        impl Display for Marking {
            fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
                write!(f, "{{")?;
                let mut first = true;
                for (place, multiplicity) in self.place2token.iter().enumerate() {
                    if *multiplicity > 0 {
                        if !first {
                            write!(f, ", ")?;
                        }
                        first = false;
                        write!(f, "{}:{}", place, multiplicity)?;
                    }
                }
                write!(f, "}}")
            }
        }

        impl Debug for Marking {
            fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
                write!(f, "{{")?;
                let mut first = true;
                for (place, multiplicity) in self.place2token.iter().enumerate() {
                    if *multiplicity > 0 {
                        if !first {
                            write!(f, ", ")?;
                        }
                        first = false;
                        write!(f, "{}:{}", place, multiplicity)?;
                    }
                }
                write!(f, "}}")
            }
        }

        impl MulAssign<u64> for Marking {
            fn mul_assign(&mut self, rhs: u64) {
                self.place2token.iter_mut().for_each(|x| *x *= rhs);
            }
        }
    }

    macro_rules! semantics_for_lpn {
        ($t:ty) => {
            impl $t {
                pub fn get_initial_lpn_marking(&self) -> Option<$crate::LPNMarking> {
                    let mut result = $crate::LPNMarking {
                        marking: self.initial_marking.as_ref()?.clone(),
                        enabled_transitions: bitvec::bitvec![0; self.get_number_of_transitions()],
                        number_of_enabled_transitions: 0,
                    };
                    self.compute_enabled_transitions(&mut result);

                    Some(result)
                }

                pub fn get_enabled_transitions(&self, marking: &$crate::LPNMarking) -> Vec<$crate::TransitionIndex> {
                    let mut result = Vec::new();
                    result.reserve_exact(marking.number_of_enabled_transitions);
                    for index in marking.enabled_transitions.iter_ones() {
                        result.push(index);
                    }
                    result
                }

                pub fn execute_transition(
                    &self,
                    marking: &mut $crate::LPNMarking,
                    transition: $crate::TransitionIndex,
                ) -> $crate::anyhow::Result<()> {
                    for (place_pos, place) in self.transition2input_places[transition].iter().enumerate() {
                        let arc_weight = self.transition2input_places_cardinality[transition][place_pos];
                        $crate::anyhow::Context::with_context(marking
                            .marking
                            .decrease(*place, arc_weight)
                            , || format!("Transition {} is not enabled.", transition))?;

                        //update the enabled transitions; some transitions might be disabled by this execution
                        for transition_t in &self.place2output_transitions[*place] {
                            self.compute_enabled_transition(marking, *transition_t);
                        }
                    }

                    for (place_pos, place) in self.transition2output_places[transition].iter().enumerate() {
                        let arc_weight = self.transition2output_places_cardinality[transition][place_pos];
                        $crate::anyhow::Context::with_context(marking
                            .marking
                            .increase(*place, arc_weight)
                            , || format!("Could not fire transition {}.", transition))?;

                        //update the enabled transitions; some transitions might be enabled by this execution
                        for transition_t in &self.place2output_transitions[*place] {
                            self.compute_enabled_transition(marking, *transition_t);
                        }
                    }

                    Ok(())
                }

                /// Compute the enabled transitions cache of an [crate::LPNMarking].
                pub fn compute_enabled_transitions(&self, marking: &mut $crate::LPNMarking) {
                    marking.number_of_enabled_transitions = 0;
                    marking.enabled_transitions.fill(false);
                    for transition in 0..self.get_number_of_transitions() {
                        self.compute_enabled_transition(marking, transition);
                    }
                }
            }
        };
    }
    pub(crate) use semantics_for_lpn;

    semantics_for_lpn!(LabelledPetriNet);

    impl LabelledPetriNet {
        fn compute_enabled_transition(
            &self,
            marking: &mut LPNMarking,
            transition: TransitionIndex,
        ) -> bool {
            for (in_place_pos, in_place) in
                self.transition2input_places[transition].iter().enumerate()
            {
                if marking.marking.place2token[*in_place]
                    < self.transition2input_places_cardinality[transition][in_place_pos]
                {
                    if marking.enabled_transitions[transition] {
                        marking.enabled_transitions.set(transition, false);
                        marking.number_of_enabled_transitions -= 1;
                    }
                    return false;
                }
            }

            if !marking.enabled_transitions[transition] {
                marking.enabled_transitions.set(transition, true);
                marking.number_of_enabled_transitions += 1;
            }

            true
        }
    }
}

#[cfg(any(test, doctest, feature = "testactivities"))]
impl TestActivityKey for LabelledPetriNet {
    fn test_activity_key(&self) {
        self.labels.iter().for_each(|activity| {
            if let Some(a) = activity {
                self.activity_key().assert_activity_is_of_key(a);
            }
        });
    }
}

#[cfg(test)]
mod test {
    use crate::{LabelledPetriNet, ProcessTreeMarkupLanguage};
    use ebi_activity_key::{HasActivityKey, TestActivityKey, TranslateActivityKey};
    use std::fs;

    #[test]
    fn translate() {
        let fin = fs::read_to_string("testfiles/aa-ab-ba.lpn").unwrap();
        let mut model1 = fin.parse::<LabelledPetriNet>().unwrap();

        let fin2 = fs::read_to_string("testfiles/aa-ab-ba.ptml").unwrap();
        let mut model2 = fin2.parse::<ProcessTreeMarkupLanguage>().unwrap();

        model1.translate_using_activity_key(model2.activity_key_mut());

        model2.test_activity_key();
        model1.test_activity_key();
    }
}
