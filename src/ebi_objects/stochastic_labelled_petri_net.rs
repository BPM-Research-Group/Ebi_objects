use super::labelled_petri_net::LabelledPetriNet;
use crate::{
    Activity, ActivityKey, ActivityKeyTranslator, EbiObject, Exportable, Graphable, HasActivityKey,
    Importable, Infoable, TranslateActivityKey,
    ebi_objects::labelled_petri_net::{TransitionIndex, semantics::marking::Marking},
    line_reader::LineReader,
    traits::{
        graphable,
        importable::{ImporterParameter, ImporterParameterValues, from_string},
    },
};
#[cfg(any(test, doctest, feature = "testactivities"))]
use ebi_activity_key::TestActivityKey;
use ebi_bpmn::ebi_arithmetic::anyhow::{Context, Result, anyhow};
use ebi_bpmn::{ebi_arithmetic::Fraction, if_not::IfNot};
use ebi_derive::ActivityKey;
use layout::topo::layout::VisualGraph;
use std::{fmt, io::BufRead};

pub const HEADER: &str = "stochastic labelled Petri net";

#[derive(Clone, Debug, ActivityKey)]
pub struct StochasticLabelledPetriNet {
    pub activity_key: ActivityKey,
    pub initial_marking: Option<Marking>,
    pub labels: Vec<Option<Activity>>,
    pub place2output_transitions: Vec<Vec<usize>>,
    pub transition2input_places: Vec<Vec<usize>>,
    pub transition2output_places: Vec<Vec<usize>>,
    pub transition2input_places_cardinality: Vec<Vec<u64>>,
    pub transition2output_places_cardinality: Vec<Vec<u64>>, //fields are the same as in LabelledPetriNet
    pub weights: Vec<Fraction>,
}

impl Default for StochasticLabelledPetriNet {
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
            weights: vec![],
        }
    }
}

impl StochasticLabelledPetriNet {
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
            weights: vec![],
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

    pub fn add_transition(&mut self, label: Option<Activity>, weight: Fraction) -> TransitionIndex {
        self.labels.push(label);
        self.transition2input_places.push(vec![]);
        self.transition2input_places_cardinality.push(vec![]);
        self.transition2output_places.push(vec![]);
        self.transition2output_places_cardinality.push(vec![]);
        self.weights.push(weight);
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
            self.transition2output_places_cardinality[from_transition].push(1);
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
        } else if from_place >= self.get_number_of_places() {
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
            self.transition2input_places_cardinality[to_transition].push(1);
        }
        Ok(())
    }
}

impl TranslateActivityKey for StochasticLabelledPetriNet {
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

impl Exportable for StochasticLabelledPetriNet {
    fn export_from_object(object: EbiObject, f: &mut dyn std::io::Write) -> Result<()> {
        match object {
            EbiObject::StochasticLabelledPetriNet(log) => log.export(f),
            EbiObject::StochasticDirectlyFollowsModel(log) => {
                Into::<StochasticLabelledPetriNet>::into(log).export(f)
            }
            EbiObject::StochasticNondeterministicFiniteAutomaton(snfa) => {
                Into::<StochasticLabelledPetriNet>::into(snfa).export(f)
            }
            EbiObject::StochasticDeterministicFiniteAutomaton(sdfa) => {
                Into::<StochasticLabelledPetriNet>::into(sdfa).export(f)
            }
            EbiObject::DirectlyFollowsGraph(log) => {
                Into::<StochasticLabelledPetriNet>::into(log).export(f)
            }
            _ => Err(anyhow!(
                "cannot export {} {} as an SLPN",
                object.get_type().get_article(),
                object.get_type()
            )),
        }
    }

    fn export(&self, f: &mut dyn std::io::Write) -> Result<()> {
        Ok(write!(f, "{}", self)?)
    }
}

impl Infoable for StochasticLabelledPetriNet {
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

impl fmt::Display for StochasticLabelledPetriNet {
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

                writeln!(f, "# weight\n{}", self.weights[transition])?;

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

impl Importable for StochasticLabelledPetriNet {
    const FILE_FORMAT_SPECIFICATION_LATEX: &str = "A stochastic labelled Petri net is a line-based structure. Lines starting with a \\# are ignored.
    This first line is exactly `stochastic labelled Petri net'.
    If the second is line is exactly `empty language', then the model is considered to have an empty language and parsing stops.
    Otherwise, the second line is the number of places in the net.
    The lines thereafter contain the initial marking: each place has its own line with the number of tokens on that place in the initial marking.
    The next line is the number of transitions in the net.
    Then, for each transition, the following lines are next: 
    (i) the word `silent' or the word `label ' directly followed by the activity label, or a line with `multiline label' followed by the label, terminated with a line `multiline\\$' (a `\\$' at each line end can be escaped with `\\$\\$');
    (ii) the weight of the transition, which may be any fraction or decimal number, even 0 or negative;
    (iii) the number of input places, followed by a line for each input place with the index of the place;
    (iiii) the number of output places, followed by a line for each output place with the index of the place.
    
    For instance:
    \\lstinputlisting[language=ebilines, style=boxed]{../testfiles/aa-ab-ba_ali.slpn}";

    const IMPORTER_PARAMETERS: &[ImporterParameter] = &[];

    fn import_as_object(
        reader: &mut dyn BufRead,
        parameter_values: &ImporterParameterValues,
    ) -> Result<EbiObject> {
        Ok(EbiObject::StochasticLabelledPetriNet(Self::import(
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

        let mut weights = Vec::with_capacity(number_of_transitions);
        let mut labels = Vec::with_capacity(number_of_transitions);
        let mut transition2input_places: Vec<Vec<usize>> = vec![vec![]; number_of_transitions];
        let mut transition2output_places: Vec<Vec<usize>> = vec![vec![]; number_of_transitions];
        let mut transition2input_places_cardinality: Vec<Vec<u64>> =
            vec![vec![]; number_of_transitions];
        let mut transition2output_places_cardinality: Vec<Vec<u64>> =
            vec![vec![]; number_of_transitions];

        for transition in 0..number_of_transitions {
            labels.push(
                lreader
                    .next_activity_or_silent(&mut activity_key)
                    .with_context(|| anyhow!("Reading label of transition {}.", transition))?,
            );

            //read weight
            {
                let weight = lreader.next_line_weight().with_context(|| {
                    format!("failed to read weight of transition {}", transition)
                })?;
                weights.push(weight);
            }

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

        Ok(StochasticLabelledPetriNet {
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
            weights,
        })
    }
}
from_string!(StochasticLabelledPetriNet);

impl From<(LabelledPetriNet, Vec<Fraction>)> for StochasticLabelledPetriNet {
    fn from(value: (LabelledPetriNet, Vec<Fraction>)) -> Self {
        Self {
            activity_key: value.0.activity_key,
            initial_marking: value.0.initial_marking,
            labels: value.0.labels,
            place2output_transitions: value.0.place2output_transitions,
            transition2input_places: value.0.transition2input_places,
            transition2output_places: value.0.transition2output_places,
            transition2input_places_cardinality: value.0.transition2input_places_cardinality,
            transition2output_places_cardinality: value.0.transition2output_places_cardinality,
            weights: value.1,
        }
    }
}

impl Graphable for StochasticLabelledPetriNet {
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
                        &self.weights[transition].to_string(),
                    )
                } else {
                    graphable::create_silent_transition(
                        &mut graph,
                        &self.weights[transition].to_string(),
                    )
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

mod edit {
    use crate::StochasticLabelledPetriNet;
    use anyhow::{Result, anyhow};
    use ebi_bpmn::ebi_arithmetic::{Fraction, Signed};
    use std::slice::IterMut;

    impl StochasticLabelledPetriNet {
        /// Applies the closure to the vec of weights of transitions.
        ///
        /// Will return an error if any weight is set to zero.
        /// If an error is returned, the tree is not updated.
        ///
        /// If the caller can guarantee that every weight remains positive, [Self::weights_mut_unchecked()] is a more efficient option.
        pub fn weights_mut(
            &mut self,
            closure: impl FnOnce(IterMut<'_, Fraction>) -> Result<()>,
        ) -> Result<()> {
            let weights = self.weights.clone();
            match (closure)(self.weights.iter_mut()) {
                Ok(_) => {}
                Err(err) => {
                    let _ = std::mem::replace(&mut self.weights, weights);
                    return Err(err);
                }
            };

            if self.weights.iter().any(|w| w.is_not_positive()) {
                let _ = std::mem::replace(&mut self.weights, weights);
                return Err(anyhow!(
                    "A transition's weight was set to a non-positive value."
                ));
            }

            Ok(())
        }

        /// Returns an iterable reference to the weights of transitions.
        ///
        /// It is the responsibility of the caller to ensure that all weights remain positive.
        ///
        /// See also: [Self::weights_mut()].
        pub fn weights_mut_unchecked(&mut self) -> IterMut<'_, Fraction> {
            self.weights.iter_mut()
        }
    }
}

mod semantics {
    use crate::{
        LPNMarking, StochasticLabelledPetriNet, TransitionIndex,
        ebi_objects::labelled_petri_net::semantics::semantics_for_lpn,
    };
    use ebi_bpmn::ebi_arithmetic::Signed;

    semantics_for_lpn!(StochasticLabelledPetriNet);

    impl StochasticLabelledPetriNet {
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
                    || !self.weights[transition].is_positive()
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

            self.weights[transition].is_positive()
        }
    }
}

pub mod stochastic_semantics {
    use ebi_bpmn::ebi_arithmetic::{Fraction, Zero};

    use crate::{
        LPNMarking, StochasticLabelledPetriNet,
        anyhow::{Result, anyhow},
    };

    pub fn get_transition_weight(
        slpn: &StochasticLabelledPetriNet,
        transition: usize,
    ) -> Result<&Fraction> {
        slpn.weights
            .get(transition)
            .ok_or_else(|| anyhow!("Transition {} does not exist.", transition))
    }

    pub fn get_total_weight_of_enabled_transitions(
        slpn: &StochasticLabelledPetriNet,
        state: &LPNMarking,
    ) -> Result<Fraction> {
        let mut sum = Fraction::zero();
        for index in state.enabled_transitions().iter_ones() {
            sum += &slpn.weights[index];
        }
        if sum.is_zero() {
            return Err(anyhow!("total enabled weight is 0"));
        }
        Ok(sum)
    }
}

#[cfg(any(test, doctest, feature = "testactivities"))]
impl TestActivityKey for StochasticLabelledPetriNet {
    fn test_activity_key(&self) {
        self.labels.iter().for_each(|activity| {
            if let Some(a) = activity {
                use crate::HasActivityKey;

                self.activity_key().assert_activity_is_of_key(a);
            }
        });
    }
}

#[cfg(test)]
mod tests {
    use ebi_activity_key::{HasActivityKey, TestActivityKey, TranslateActivityKey};

    use crate::{
        ProcessTreeMarkupLanguage,
        ebi_objects::stochastic_labelled_petri_net::StochasticLabelledPetriNet,
    };
    use std::fs;

    #[test]
    fn empty_slpn() {
        let fin = fs::read_to_string("testfiles/empty_net.slpn").unwrap();
        let slpn = fin.parse::<StochasticLabelledPetriNet>().unwrap();

        assert_eq!(slpn.get_number_of_places(), 0);
        assert_eq!(slpn.transition2input_places.len(), 0);
    }

    #[test]
    fn translate() {
        let fin = fs::read_to_string("testfiles/a-aa-bb.slpn").unwrap();
        let mut model1 = fin.parse::<StochasticLabelledPetriNet>().unwrap();

        let fin2 = fs::read_to_string("testfiles/aa-ab-ba.ptml").unwrap();
        let mut model2 = fin2.parse::<ProcessTreeMarkupLanguage>().unwrap();

        model1.translate_using_activity_key(model2.activity_key_mut());

        model2.test_activity_key();
        model1.test_activity_key();
    }
}
