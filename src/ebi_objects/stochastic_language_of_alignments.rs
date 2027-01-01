use super::language_of_alignments::Move;
use crate::{
    ActivityKey, ActivityKeyTranslator, EbiObject, Exportable, HasActivityKey, Importable,
    Infoable, TranslateActivityKey,
    line_reader::LineReader,
    traits::importable::{ImporterParameter, ImporterParameterValues, from_string},
};
#[cfg(any(test, doctest, feature = "testactivities"))]
use ebi_activity_key::TestActivityKey;
use ebi_bpmn::ebi_arithmetic::anyhow::{Context, Result, anyhow};
use ebi_bpmn::ebi_arithmetic::{Fraction, One, Signed};
use ebi_derive::ActivityKey;
use std::fmt::Display;

pub const HEADER: &str = "stochastic language of alignments";

#[derive(ActivityKey, Clone, Default)]
pub struct StochasticLanguageOfAlignments {
    pub activity_key: ActivityKey,
    pub alignments: Vec<Vec<Move>>,
    pub probabilities: Vec<Fraction>,
}

impl StochasticLanguageOfAlignments {
    pub fn new(activity_key: ActivityKey) -> Self {
        Self {
            activity_key,
            alignments: vec![],
            probabilities: vec![],
        }
    }

    pub fn push(&mut self, alignment: Vec<Move>, weight: Fraction) {
        self.alignments.push(alignment);
        self.probabilities.push(weight);
    }

    pub fn append(&mut self, alignments: Vec<(Vec<Move>, Fraction)>) {
        let (mut alignments, mut probabilities) = alignments.into_iter().unzip();
        self.alignments.append(&mut alignments);
        self.probabilities.append(&mut probabilities);
    }

    pub fn len(&self) -> usize {
        self.alignments.len()
    }

    pub fn is_empty(&self) -> bool {
        self.alignments.is_empty()
    }

    pub fn get(&self, index: usize) -> Option<&Vec<Move>> {
        self.alignments.get(index)
    }

    pub fn get_probability(&self, index: usize) -> Option<&Fraction> {
        self.probabilities.get(index)
    }

    pub fn iter_alignments_probabilities(&self) -> impl Iterator<Item = (&Vec<Move>, &Fraction)> {
        self.alignments.iter().zip(self.probabilities.iter())
    }

    pub fn iter_alignments(&self) -> impl Iterator<Item = &Vec<Move>> {
        self.alignments.iter()
    }
}

impl TranslateActivityKey for StochasticLanguageOfAlignments {
    fn translate_using_activity_key(&mut self, to_activity_key: &mut ActivityKey) {
        let translator = ActivityKeyTranslator::new(&self.activity_key, to_activity_key);
        self.alignments.iter_mut().for_each(|alignment| {
            alignment.iter_mut().for_each(|activity| match activity {
                Move::SynchronousMove { activity, .. }
                | Move::LogMove { activity, .. }
                | Move::ModelMove { activity, .. } => translator.translate_activity_mut(activity),
                _ => {}
            })
        });
        self.activity_key = to_activity_key.clone();
    }
}

impl Exportable for StochasticLanguageOfAlignments {
    fn export_from_object(object: EbiObject, f: &mut dyn std::io::Write) -> Result<()> {
        match object {
            EbiObject::StochasticLanguageOfAlignments(alignments) => alignments.export(f),
            EbiObject::LogOfAlignments(sali) => Into::<Self>::into(sali).export(f),
            _ => Err(anyhow!(
                "cannot export {} {} as a stochastic language of alignments",
                object.get_type().get_article(),
                object.get_type()
            )),
        }
    }

    fn export(&self, f: &mut dyn std::io::Write) -> Result<()> {
        Ok(write!(f, "{}", self)?)
    }
}

impl Display for StochasticLanguageOfAlignments {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        writeln!(f, "{}", HEADER)?;

        writeln!(f, "# number of alignments\n{}", self.alignments.len())?;

        for (i, moves) in self.alignments.iter().enumerate() {
            writeln!(f, "# alignment {}", i)?;
            writeln!(f, "# probability\n{}", self.probabilities[i])?;
            writeln!(f, "# number of moves\n{}", moves.len())?;

            for (j, movee) in moves.iter().enumerate() {
                writeln!(f, "# move {}", j)?;

                match movee {
                    Move::LogMove { activity } => {
                        writeln!(f, "log move")?;
                        writeln!(f, "label {}", self.activity_key.activity_to_label(activity))?;
                    }
                    Move::ModelMove {
                        activity,
                        transition,
                    } => {
                        writeln!(f, "model move")?;
                        writeln!(f, "label {}", self.activity_key.activity_to_label(activity))?;
                        writeln!(f, "{}", transition)?;
                    }
                    Move::SynchronousMove {
                        activity,
                        transition,
                    } => {
                        writeln!(f, "synchronous move")?;
                        writeln!(f, "label {}", self.activity_key.activity_to_label(activity))?;
                        writeln!(f, "# transition\n{}", transition)?;
                    }
                    Move::SilentMove { transition } => {
                        writeln!(f, "silent move")?;
                        writeln!(f, "# transition\n{}", transition)?;
                    }
                };
            }
        }

        write!(f, "")
    }
}

impl Importable for StochasticLanguageOfAlignments {
    const FILE_FORMAT_SPECIFICATION_LATEX: &str = "A stochastic language of alignments is a line-based structure. Lines starting with a \\# are ignored.
    This first line is exactly `stochastic language of alignments'.
    The second line is the number of alignments in the language.
    For each alignment, the first line contains the probability of the alignment in the language, which is either a positive fraction or a decimal value.
    The second line contains the number of moves in the alignment.
    Then, each move is given as either 
    \\begin{itemize}
        \\item `synchronous move', followed by a line with the word `label' followed by a space and the activity label, which is followed with a line with the index of the involved transition.
        \\item `silent move', followed by a line with the index of the silent transition.
        \\item `log move', followed by a line with the word `label', then a space, and then the activity label.
        \\item `model move', followed by a line with the word `label' followed by a space and the activity label, which is followed with a line with the index of the involved ransition.
    \\end{itemize}
    
    For instance:
    \\lstinputlisting[language=ebilines, style=boxed]{../testfiles/aa-ab-ba.sali}";

    const IMPORTER_PARAMETERS: &[ImporterParameter] = &[];

    fn import_as_object(
        reader: &mut dyn std::io::BufRead,
        parameter_values: &ImporterParameterValues,
    ) -> Result<EbiObject> {
        Ok(EbiObject::StochasticLanguageOfAlignments(Self::import(
            reader,
            parameter_values,
        )?))
    }

    fn import(reader: &mut dyn std::io::BufRead, _: &ImporterParameterValues) -> Result<Self>
    where
        Self: Sized,
    {
        let mut lreader = LineReader::new(reader);
        let mut activity_key = ActivityKey::default();

        let head = lreader
            .next_line_string()
            .with_context(|| format!("failed to read header, which should be {}", HEADER))?;
        if head != HEADER {
            return Err(anyhow!(
                "first line should be exactly `{}`, but found `{}`",
                HEADER,
                lreader.get_last_line()
            ));
        }

        let number_of_alignments = lreader
            .next_line_index()
            .context("failed to read number of alignments")?;

        let mut alignments = vec![];
        let mut probabilities = vec![];
        for alignment_number in 0..number_of_alignments {
            let mut moves = vec![];

            let probability = lreader.next_line_weight().with_context(|| {
                format!("failed to read weight of alignment {}", alignment_number)
            })?;
            if !probability.is_positive() {
                return Err(anyhow!(
                    "alignment {} at line {} has non-positive probability",
                    alignment_number,
                    lreader.get_last_line_number()
                ));
            } else if probability > Fraction::one() {
                return Err(anyhow!(
                    "alignment {} at line {} has a probability higher than 1",
                    alignment_number,
                    lreader.get_last_line_number()
                ));
            }
            probabilities.push(probability);

            let number_of_moves = lreader.next_line_index().with_context(|| {
                format!(
                    "failed to read number of moves in alignment {}",
                    alignment_number
                )
            })?;

            for move_number in 0..number_of_moves {
                //read type of move
                let move_type_line = lreader.next_line_string().with_context(|| {
                    format!(
                        "failed to read type of move {} of alignment {}",
                        move_number, alignment_number
                    )
                })?;
                if move_type_line.trim_start().starts_with("log move") {
                    //read a log move
                    let label_line = lreader.next_line_string().with_context(|| {
                        format!(
                            "failed to read label of log move {} of alignment {}",
                            move_number, alignment_number
                        )
                    })?;
                    if label_line.trim_start().starts_with("label ") {
                        let label = label_line[6..].to_string();
                        let activity = activity_key.label_to_activity(&label);

                        moves.push(Move::LogMove { activity });
                    } else {
                        return Err(anyhow!("Line must have a label"));
                    }
                } else if move_type_line.trim_start().starts_with("model move") {
                    //read the label
                    let label_line = lreader.next_line_string().with_context(|| {
                        format!(
                            "failed to read label of model move {} of alignment {}",
                            move_number, alignment_number
                        )
                    })?;
                    let activity = if label_line.trim_start().starts_with("label ") {
                        let label = label_line.trim_start()[6..].to_string();

                        activity_key.label_to_activity(&label)
                    } else {
                        return Err(anyhow!("Line must have a label"));
                    };

                    //read the transition
                    let transition = lreader.next_line_index().with_context(|| {
                        format!(
                            "failed to read transition of move {} in alignment {}",
                            move_number, alignment_number
                        )
                    })?;

                    moves.push(Move::ModelMove {
                        activity,
                        transition,
                    });
                } else if move_type_line.trim_start().starts_with("synchronous move") {
                    //read the label
                    let label_line = lreader.next_line_string().with_context(|| {
                        format!(
                            "failed to read label of synchronous move {} of alignment {}",
                            move_number, alignment_number
                        )
                    })?;
                    if label_line.trim_start().starts_with("label ") {
                        let label = label_line.trim_start()[6..].to_string();
                        let activity = activity_key.label_to_activity(&label);

                        //read the transition
                        let transition = lreader.next_line_index().with_context(|| {
                            format!(
                                "failed to read transition of move {} in alignment {}",
                                move_number, alignment_number
                            )
                        })?;

                        moves.push(Move::SynchronousMove {
                            activity,
                            transition,
                        });
                    } else {
                        return Err(anyhow!("Line must have a label"));
                    }
                } else if move_type_line.trim_start().starts_with("silent move") {
                    //read the transition
                    let transition = lreader.next_line_index().with_context(|| {
                        format!(
                            "failed to read transition of move {} in alignment {}",
                            move_number, alignment_number
                        )
                    })?;

                    moves.push(Move::SilentMove { transition });
                } else {
                    return Err(anyhow!(
                        "Type of log move {} of alignment {} is not recognised.",
                        move_number,
                        alignment_number
                    ));
                }
            }

            alignments.push(moves);
        }

        Ok(Self {
            activity_key,
            alignments,
            probabilities,
        })
    }
}
from_string!(StochasticLanguageOfAlignments);

impl Infoable for StochasticLanguageOfAlignments {
    fn info(&self, f: &mut impl std::io::Write) -> Result<()> {
        writeln!(f, "Number of alignments\t\t{}", self.alignments.len())?;

        writeln!(f)?;
        self.activity_key().info(f)?;

        Ok(writeln!(f)?)
    }
}

impl<'a> IntoIterator for &'a StochasticLanguageOfAlignments {
    type Item = (&'a Vec<Move>, &'a Fraction);

    type IntoIter = StochasticLanguageOfAlignmentsRefIterator<'a>;

    fn into_iter(self) -> Self::IntoIter {
        Self::IntoIter {
            moves: self.alignments.iter(),
            probabilities: self.probabilities.iter(),
        }
    }
}

pub struct StochasticLanguageOfAlignmentsRefIterator<'a> {
    moves: std::slice::Iter<'a, Vec<Move>>,
    probabilities: std::slice::Iter<'a, Fraction>,
}

impl<'a> Iterator for StochasticLanguageOfAlignmentsRefIterator<'a> {
    type Item = (&'a Vec<Move>, &'a Fraction);

    fn next(&mut self) -> Option<Self::Item> {
        Some((self.moves.next()?, self.probabilities.next()?))
    }
}

impl IntoIterator for StochasticLanguageOfAlignments {
    type Item = (Vec<Move>, Fraction);

    type IntoIter = StochasticLanguageOfAlignmentsIterator;

    fn into_iter(self) -> Self::IntoIter {
        Self::IntoIter {
            moves: self.alignments.into_iter(),
            probabilities: self.probabilities.into_iter(),
        }
    }
}

pub struct StochasticLanguageOfAlignmentsIterator {
    moves: std::vec::IntoIter<Vec<Move>>,
    probabilities: std::vec::IntoIter<Fraction>,
}

impl Iterator for StochasticLanguageOfAlignmentsIterator {
    type Item = (Vec<Move>, Fraction);

    fn next(&mut self) -> Option<Self::Item> {
        Some((self.moves.next()?, self.probabilities.next()?))
    }
}

#[cfg(any(test, doctest, feature = "testactivities"))]
impl TestActivityKey for StochasticLanguageOfAlignments {
    fn test_activity_key(&self) {
        self.alignments.iter().for_each(|alignment| {
            alignment.iter().for_each(|activity| match activity {
                Move::SynchronousMove { activity, .. }
                | Move::LogMove { activity, .. }
                | Move::ModelMove { activity, .. } => {
                    use crate::HasActivityKey;

                    self.activity_key().assert_activity_is_of_key(activity)
                }
                Move::SilentMove { .. } => {}
            })
        });
    }
}

#[cfg(test)]
mod test {
    use crate::{ProcessTreeMarkupLanguage, StochasticLanguageOfAlignments};
    use ebi_activity_key::{HasActivityKey, TestActivityKey, TranslateActivityKey};
    use std::fs;

    #[test]
    fn translate() {
        let fin = fs::read_to_string("testfiles/aa-ab-ba.sali").unwrap();
        let mut model1 = fin.parse::<StochasticLanguageOfAlignments>().unwrap();

        let fin2 = fs::read_to_string("testfiles/aa-ab-ba.ptml").unwrap();
        let mut model2 = fin2.parse::<ProcessTreeMarkupLanguage>().unwrap();

        model1.translate_using_activity_key(model2.activity_key_mut());

        model2.test_activity_key();
        model1.test_activity_key();
    }
}
