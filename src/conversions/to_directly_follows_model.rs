use crate::ebi_objects::{
    directly_follows_graph::DirectlyFollowsGraph, directly_follows_model::DirectlyFollowsModel,
    stochastic_directly_follows_model::StochasticDirectlyFollowsModel,
};
use ebi_bpmn::ebi_arithmetic::Signed;

impl From<DirectlyFollowsGraph> for DirectlyFollowsModel {
    fn from(value: DirectlyFollowsGraph) -> Self {
        log::info!("Convert directly follows graph into directly follows model");

        let start_nodes = value
            .activities()
            .map(|activity| match value.start_activity_weight(activity) {
                Some(weight) => weight.is_positive(),
                None => false,
            })
            .collect();

        let end_nodes = value
            .activities()
            .map(|activity| match value.end_activity_weight(activity) {
                Some(weight) => weight.is_positive(),
                None => false,
            })
            .collect();

        let (
            activity_key,
            state_2_activity,
            _activity_2_state,
            empty_traces_weight,
            sources,
            targets,
            weights,
            _start_states,
            _end_states,
        ) = value.take();

        // filter zero-edges
        let (sources, targets) = sources
            .into_iter()
            .zip(targets.into_iter().zip(weights))
            .filter_map(|(s, (t, w))| if w.is_positive() { Some((s, t)) } else { None })
            .collect();

        Self {
            activity_key,
            empty_traces: empty_traces_weight.is_positive(),
            node_2_activity: state_2_activity,
            sources,
            targets,
            start_nodes,
            end_nodes,
        }
    }
}

impl From<StochasticDirectlyFollowsModel> for DirectlyFollowsModel {
    fn from(value: StochasticDirectlyFollowsModel) -> Self {
        Self {
            activity_key: value.activity_key,
            node_2_activity: value.node_2_activity,
            empty_traces: value.empty_traces_weight.is_positive(),
            sources: value.sources,
            targets: value.targets,
            start_nodes: value
                .start_node_weights
                .into_iter()
                .map(|w| w.is_positive())
                .collect(),
            end_nodes: value
                .end_node_weights
                .into_iter()
                .map(|w| w.is_positive())
                .collect(),
        }
    }
}
