#[cfg(test)]
mod tests {
    use std::fs;

    use crate::{
        ActivityKey, HasActivityKey, TranslateActivityKey,
        ebi_objects::directly_follows_model::DirectlyFollowsModel,
    };

    #[test]
    fn activity_key_translating() {
        let fin = fs::read_to_string("testfiles/a-b_star.dfm").unwrap();
        let mut dfm = fin.parse::<DirectlyFollowsModel>().unwrap();

        let mut activity_key = ActivityKey::default();
        let x = activity_key.label_to_activity("xyz");

        dfm.translate_using_activity_key(&mut activity_key);

        assert_eq!(
            dfm.activity_key().activity_to_label(&x),
            activity_key.activity_to_label(&x)
        );
    }
}
