//! Model builder for SCAN's XML specification format.

mod expression;

use self::expression::{expression, infer_type};
use crate::{
    ScxmlScan,
    parser::{
        Executable, If, OmgBaseType, OmgType, OmgTypeDef, OmgTypes, Param, Parser, Scxml, Send,
        State, Target,
    },
};
use anyhow::{Context, anyhow, bail};
use boa_interner::Interner;
use log::{info, trace, warn};
use scan_core::{channel_system::*, *};
use scan_ctl::CtlpOracle;
use scan_pmtl::PmtlOracle;
use std::collections::{BTreeMap, BTreeSet};

// TODO:
//
// -[ ] WARN FIXME System is fragile if name/id/path do not coincide

#[derive(Debug, Clone)]
pub struct ScxmlModel {
    // u16 here represents PgId
    // TODO: turn into indexed Vec<String>
    pub fsm_names: BTreeMap<u16, String>,
    // usize here represents event index
    pub parameters: BTreeMap<Channel, (PgId, PgId, usize)>,
    pub int_queues: BTreeSet<Channel>,
    pub ext_queues: BTreeMap<Channel, PgId>,
    pub events: Vec<(String, Option<OmgTypeDef>)>,
    pub port_vars: Vec<(String, OmgType, Vec<Expression<Atom>>)>,
    pub ports: Vec<Channel>,
    pub assumes: Vec<String>,
    pub guarantees: Vec<String>,
    pub omg_types: OmgTypes,
}

#[derive(Debug, Clone)]
struct FsmBuilder {
    pg_id: PgId,
    ext_queue: Channel,
}

#[derive(Debug, Clone)]
struct EventBuilder {
    // Associates parameter's name with its type's name.
    name: String,
    params: BTreeMap<String, Option<OmgType>>,
    senders: BTreeSet<PgId>,
    receivers: BTreeSet<PgId>,
}

/// Builder turning a [`Parser`] into a [`ChannelSystem`].
#[derive(Default)]
pub struct ModelBuilder {
    cs: ChannelSystemBuilder,
    // Associates a struct's id and field id with the index it is assigned in the struct's representation as a product.
    // NOTE: This is decided arbitrarily and not imposed by the OMG type definition.
    // QUESTION: Is there a better way?
    // structs: BTreeMap<(String, String), usize>,
    // Each State Chart has an associated Program Graph,
    // and an arbitrary, progressive index
    fsm_names: BTreeMap<u16, String>,
    fsm_builders: BTreeMap<String, FsmBuilder>,
    // Each event is associated to a unique global index and parameter(s).
    // WARN FIXME TODO: name clashes
    events: Vec<EventBuilder>,
    event_indexes: BTreeMap<String, usize>,
    parameter_channels: BTreeMap<(PgId, PgId, usize), Channel>,
    predicates: Vec<BooleanExpr<Atom>>,
    // port vars are (in general) expressions over atoms on the same channel
    port_vars: BTreeMap<String, (OmgType, Vec<Expression<Atom>>)>,
    // ports are defined by a channel and a vec of init values.
    ports: Vec<(Channel, Vec<Val>)>,
    // extra data
    int_queues: BTreeSet<Channel>,
}

impl ModelBuilder {
    /// Turns the [`Parser`] into a [`ChannelSystem`].
    ///
    /// Can fail if the model specification contains semantic errors
    /// (particularly type mismatches)
    /// or references to non-existing items.
    pub fn build(
        mut parser: Parser,
        properties: &[String],
        assumes: &[String],
        all_properties: bool,
    ) -> anyhow::Result<(ScxmlScan, ScxmlModel)> {
        // ) -> anyhow::Result<(TransitionSystem, PmtlOracle, ScxmlModel)> {
        let mut model_builder = ModelBuilder::default();
        model_builder
            .prebuild_processes(&mut parser)
            .context("failed prebuilding processes")?;

        info!(target: "build", "Visit process list");
        // Make sure missing FSM are added as one-state FSMs.
        for id in model_builder.fsm_builders.keys() {
            if !parser.processes.contains_key(id) {
                parser.processes.insert(
                    id.clone(),
                    Scxml {
                        name: id.clone(),
                        initial: String::from("init"),
                        datamodel: Vec::new(),
                        states: BTreeMap::from([(
                            String::from("init"),
                            State {
                                id: String::from("init"),
                                transitions: Vec::new(),
                                on_entry: Vec::new(),
                                on_exit: Vec::new(),
                            },
                        )]),
                    },
                );
            }
        }
        for (id, fsm) in parser.processes.iter() {
            model_builder
                .build_fsm(fsm, &mut parser.interner, &mut parser.types)
                .with_context(|| format!("failed building FSM '{id}'"))?;
        }

        model_builder
            .build_ports(&mut parser)
            .context("failed building ports")?;
        model_builder
            .build_predicates(&mut parser)
            .context("failed building properties")?;

        model_builder.build_model(parser, properties, assumes, all_properties)
    }

    fn event_index(&mut self, id: &str) -> usize {
        self.event_indexes.get(id).cloned().unwrap_or_else(|| {
            let index = self.events.len();
            self.events.push(EventBuilder {
                name: id.to_string(),
                params: BTreeMap::new(),
                senders: BTreeSet::new(),
                receivers: BTreeSet::new(),
            });
            self.event_indexes.insert(id.to_owned(), index);
            index
        })
    }

    fn add_fsm_builder(&mut self, id: &str) -> anyhow::Result<&FsmBuilder> {
        if self.fsm_builders.contains_key(id) {
            bail!("FSM {id} already exists");
        } else {
            let pg_id = self.cs.new_program_graph();
            let ext_queue = self
                .cs
                .new_channel(vec![Type::Natural, Type::Natural], None);
            let fsm = FsmBuilder { pg_id, ext_queue };
            self.fsm_builders.insert(id.to_string(), fsm);
            self.fsm_names.insert(pg_id.into(), id.to_string());
        }
        Ok(self.fsm_builders.get(id).expect("just inserted"))
    }

    fn prebuild_processes(&mut self, parser: &mut Parser) -> anyhow::Result<()> {
        for id in parser.processes.keys() {
            let _ = self.add_fsm_builder(id).expect("add FSM builder");
        }
        for (id, fsm) in parser.processes.iter_mut() {
            let pg_id = self.fsm_builders.get(id).expect("just inserted").pg_id;
            self.prebuild_fsm(pg_id, fsm, &parser.interner, &parser.types)
                .with_context(|| format!("failed pre-processing of fsm {id}",))?;
        }
        for eb in &self.events {
            for (param, t) in &eb.params {
                if t.is_none() {
                    bail!("param {param} of event {} needs type annotation", eb.name);
                }
            }
        }
        Ok(())
    }

    fn prebuild_fsm(
        &mut self,
        pg_id: PgId,
        fmt: &mut Scxml,
        interner: &Interner,
        omg_types: &OmgTypes,
    ) -> anyhow::Result<()> {
        let mut vars: BTreeMap<String, OmgType> = BTreeMap::new();
        for data in &fmt.datamodel {
            if let Some(r#type) = &data.omg_type
                // need to know len of arrays
                && !matches!(r#type, OmgType::Array(_, None))
            {
                vars.insert(data.id.to_owned(), r#type.clone());
            } else if let Some(expr) = data.expression.as_ref() {
                let r#type = infer_type(expr, &vars, interner, data.omg_type.as_ref(), omg_types)?;
                vars.insert(data.id.to_owned(), r#type);
            }
        }
        for state in fmt.states.values_mut() {
            for exec in state.on_entry.iter_mut() {
                self.prebuild_exec(pg_id, exec, &vars, interner, omg_types)
                    .with_context(|| {
                        format!(
                            "failed pre-processing of executable on entry of state {}",
                            state.id
                        )
                    })?;
            }
            for (index, transition) in state.transitions.iter_mut().enumerate() {
                if let Some(ref event) = transition.event {
                    // Event may or may not have been processed before
                    let event_index = self.event_index(event);
                    let builder = self.events.get_mut(event_index).expect("index must exist");
                    builder.receivers.insert(pg_id);
                }
                for exec in transition.effects.iter_mut() {
                    self.prebuild_exec(pg_id, exec, &vars, interner, omg_types).with_context(|| {
                        format!("failed pre-processing of executable in transition {index} of state {}", state.id)
                    })?;
                }
            }
            for exec in state.on_exit.iter_mut() {
                self.prebuild_exec(pg_id, exec, &vars, interner, omg_types)
                    .with_context(|| {
                        format!(
                            "failed pre-processing of executable on exit of state {}",
                            state.id
                        )
                    })?;
            }
        }
        Ok(())
    }

    fn prebuild_exec(
        &mut self,
        pg_id: PgId,
        executable: &mut Executable,
        vars: &BTreeMap<String, OmgType>,
        interner: &Interner,
        omg_types: &OmgTypes,
    ) -> anyhow::Result<()> {
        match executable {
            Executable::Assign {
                location: _,
                expr: _,
            } => Ok(()),
            Executable::Raise { event } => {
                // Treat raised events as sent and received by the FSM itself.
                // Raised events cannot have params.
                let event_index = self.event_index(event);
                let builder = self.events.get_mut(event_index).expect("index must exist");
                builder.senders.insert(pg_id);
                builder.receivers.insert(pg_id);
                Ok(())
            }
            Executable::Send(Send {
                event,
                target,
                delay: _,
                params,
            }) => {
                let event_index = self.event_index(event);
                // add FSM to event's senders
                self.events
                    .get_mut(event_index)
                    .expect("index must exist")
                    .senders
                    .insert(pg_id);
                // If target is given by Id, add it to event's receivers
                // This is not possible with dynamic targets
                if let Some(Target::Id(target)) = target {
                    let target_id = if let Some(fsm) = self.fsm_builders.get(target) {
                        fsm.pg_id
                    } else {
                        // WARN: If target FSM does not exist, we create a new one (which will only receive events)
                        // as this might be the intended behavior for the model specification,
                        // but we also raise a warning because the missing FSM might also be due to a mispelling of the target.
                        let fsm_name = self
                            .fsm_names
                            .get(&pg_id.into())
                            .ok_or_else(|| anyhow!("FSM {pg_id:?} not found"))?;
                        warn!(
                            "target FSM '{target}' for sent event '{event}' in FSM '{fsm_name}' does not exist; creating a new one",
                        );
                        self.add_fsm_builder(target)
                            .expect("add new fsm builder")
                            .pg_id
                    };
                    self.events
                        .get_mut(event_index)
                        .expect("index must exist")
                        .receivers
                        .insert(target_id);
                }
                for param in params {
                    // Update OMG_type value so that it contains its type for sure
                    let builder = self.events.get(event_index).expect("index must exist");
                    if let Some(Some(t)) = builder.params.get(&param.name)
                        // need to know len of arrays
                        && !matches!(t, OmgType::Array(_, None))
                    {
                        if let Some(omg) = param.omg_type.as_ref() {
                            if t != omg {
                                bail!(
                                    "type parameter mismatch: {t:?} != {omg:?} for parameter {}",
                                    param.name
                                );
                            }
                        } else {
                            let _ = param.omg_type.insert(t.clone());
                        }
                    } else if let Some(t) = param.omg_type.as_ref()
                        // need to know len of arrays
                        && !matches!(t, OmgType::Array(_, None))
                    {
                        let builder = self.events.get_mut(event_index).expect("index must exist");
                        builder.params.insert(param.name.clone(), Some(t.clone()));
                    } else if let Ok(t) = infer_type(
                        &param.expr,
                        vars,
                        interner,
                        param.omg_type.as_ref(),
                        omg_types,
                    ) {
                        let _ = param.omg_type.insert(t.clone());
                        let builder = self.events.get_mut(event_index).expect("index must exist");
                        builder.params.insert(param.name.clone(), Some(t));
                    } else {
                        // Mark with None parameters without known type
                        let builder = self.events.get_mut(event_index).expect("index must exist");
                        builder.params.insert(param.name.clone(), None);
                    }
                }
                Ok(())
            }
            Executable::If(If {
                r#elif: elifs,
                r#else,
                ..
            }) => {
                // preprocess all executables
                for (_, executables) in elifs {
                    for executable in executables {
                        self.prebuild_exec(pg_id, executable, vars, interner, omg_types)
                            .context("failed pre-processing executable content in <if> element")?;
                    }
                }
                for executable in r#else.iter_mut().flatten() {
                    self.prebuild_exec(pg_id, executable, vars, interner, omg_types)
                        .context("failed pre-processing executable content in <else> element")?;
                }
                Ok(())
            }
        }
    }

    fn build_fsm(
        &mut self,
        scxml: &Scxml,
        interner: &mut Interner,
        omg_types: &mut OmgTypes,
    ) -> anyhow::Result<()> {
        trace!(target: "build", "build FSM {}", scxml.name);
        // Initialize FSM.
        let pg_builder = self
            .fsm_builders
            .get(&scxml.name)
            .unwrap_or_else(|| panic!("builder for {} must already exist", scxml.name));
        let pg_id = pg_builder.pg_id;
        let ext_queue = pg_builder.ext_queue;
        // Initialize variables from datamodel
        // NOTE vars cannot be initialized using previously defined vars because datamodel is an BTreeMap
        let mut vars: BTreeMap<String, (OmgType, Vec<(Var, Type)>)> = BTreeMap::new();
        for data in scxml.datamodel.iter() {
            let mut omg_type = data
                .omg_type
                .clone()
                .ok_or_else(|| anyhow!("data {} has unknown type", data.id))?;
            // Need to know len of array
            if matches!(omg_type, OmgType::Array(_, None)) {
                omg_type = data
                    .expression
                    .as_ref()
                    .ok_or_else(|| anyhow!("expression for data '{}' required", data.id))
                    .and_then(|expr| {
                        infer_type(expr, &BTreeMap::new(), interner, Some(&omg_type), omg_types)
                    })?;
            }
            let vars_types = if let Some(expr) = data.expression.as_ref() {
                expression(expr, interner, &vars, Some(&omg_type), omg_types)?
                    .iter()
                    .map(|expr| {
                        expr.eval_constant().map_err(CsError::Type).and_then(|val| {
                            self.cs.new_var(pg_id, val).map(|var| (var, expr.r#type()))
                        })
                    })
                    .collect::<Result<Vec<(Var, Type)>, _>>()?
            } else {
                omg_type
                    .to_scan_types(omg_types).with_context(|| format!("failed converting type {omg_type:?} of location {} to Scan native types", data.id))?
                    .into_iter()
                    .map(|t| {
                        (
                            self.cs
                                .new_var(pg_id, t.default_value())
                                .expect("new var"),
                            t,
                        )
                    })
                    .collect::<Vec<(Var, Type)>>()
            };
            vars.insert(data.id.to_owned(), (omg_type.clone(), vars_types));
        }
        // Initial location of Program Graph.
        let initial_loc = self
            .cs
            .new_initial_location(pg_id)
            .expect("program graph must exist");
        // Transition initializing datamodel variables.
        // After initializing datamodel, transition to location representing point-of-entry of initial state of State Chart.
        // Map FSM's state ids to corresponding CS's locations.
        let mut states = BTreeMap::new();
        // Conventionally, the entry-point for a state is a location associated to the id of the state.
        states.insert(scxml.initial.to_owned(), initial_loc);
        // Var representing the current event
        // (use Integer::MAX as no-event flag)
        let current_event_var = self
            .cs
            .new_var(pg_id, Val::from(Natural::MAX))
            .expect("program graph exists!");
        // Variable that will store origin of last processed event.
        // (use Integer::MAX as no-origin flag)
        let origin_var = self
            .cs
            .new_var(pg_id, Val::from(Natural::MAX))
            .expect("program graph exists!");
        // Implement internal queue
        let int_queue = self.cs.new_channel(vec![Type::Natural], None);
        // This we only need for backtracking.
        let _ = self.int_queues.insert(int_queue);
        let dequeue_int = self
            .cs
            .new_receive(pg_id, int_queue, vec![current_event_var])
            .expect("hand-coded args");
        // For events from the internal queue, origin is self
        let set_int_origin = self.cs.new_action(pg_id).expect("program graph exists!");
        self.cs
            .add_effect(
                pg_id,
                set_int_origin,
                origin_var,
                CsExpression::from(u16::from(pg_id) as Natural),
            )
            .expect("hand-coded args");
        // Implement external queue
        let dequeue_ext = self
            .cs
            .new_receive(pg_id, ext_queue, vec![current_event_var, origin_var])
            .expect("hand-coded args");

        // Create variables and channels for the storage of the parameters sent by external events.
        // Use BTreeMap to iter in fixed order
        let mut params_vars: BTreeMap<(usize, String), (OmgType, Vec<(Var, Type)>)> =
            BTreeMap::new(); // maps (event_idx, param_name) -> (omg_type, (param_vars, var_types))
        let mut params_actions: BTreeMap<(PgId, usize), Action> = BTreeMap::new(); // maps (sender_pg_id, event) -> param_action
        for (event_index, event_builder) in self
            .events
            .iter()
            .enumerate()
            // only consider events that can activate some transition and that some other process is sending.
            .filter(|(_, eb)| eb.receivers.contains(&pg_id) && !eb.senders.is_empty())
        {
            let mut param_vars_vec = Vec::new();
            let mut param_types_vec = Vec::new();
            // sorted in alphabetical order because of BTreeMap
            for (param_name, param_type) in event_builder.params.iter() {
                let param_omg_type = param_type
                    .as_ref()
                    .ok_or_else(|| anyhow!("type of param {param_name} not found"))?;
                // Variables where to store parameter.
                let param_vars_types = param_omg_type
                    .to_scan_types(omg_types).with_context(|| format!("failed converting type {param_omg_type:?} of param {param_name} to Scan native types"))?
                    .into_iter()
                    .map(|t| {
                        (
                            self.cs
                                .new_var(pg_id, t.default_value())
                                .expect("new var"),
                            t,
                        )
                    })
                    .collect::<Vec<(Var, Type)>>();
                param_vars_vec.extend(param_vars_types.iter().map(|(v, _)| *v));
                param_types_vec.extend(param_vars_types.iter().map(|(_, t)| *t));
                let old = params_vars.insert(
                    (event_index, param_name.to_owned()),
                    (param_omg_type.clone(), param_vars_types),
                );
                assert!(old.is_none());
            }
            if !param_vars_vec.is_empty() {
                for &sender_id in event_builder.senders.iter() {
                    // params_channel could have already been created by event sender
                    let params_channel = *self
                        .parameter_channels
                        .entry((sender_id, pg_id, event_index))
                        .or_insert_with(|| self.cs.new_channel(param_types_vec.clone(), None));
                    // this will fail if params_channel has already been created by event sender with inconsistent typing
                    let read = self
                        .cs
                        .new_receive(pg_id, params_channel, param_vars_vec.clone())
                        .with_context(|| {
                            format!(
                                "failed building receiver for params of event '{}'",
                                event_builder.name
                            )
                        })?;
                    let old = params_actions.insert((sender_id, event_index), read);
                    assert!(old.is_none());
                }
            }
        }
        // Make non-mut
        let params_vars = params_vars;
        let params_actions = params_actions;

        // Consider each of the FSM's states
        for (state_id, state) in scxml.states.iter() {
            trace!(target: "build", "build state {state_id}");
            // Each state is modeled by multiple locations connected by transitions
            // A starting location is used as a point-of-entry to the execution of the state.
            let start_loc = *states
                .entry(state_id.to_owned())
                .or_insert_with(|| self.cs.new_location(pg_id).expect("program graph exists!"));
            let mut onentry_loc = start_loc;
            // Execute the state's `onentry` executable content
            for executable in state.on_entry.iter() {
                // Each executable content attaches suitable transitions to the point-of-entry location
                // and returns the target of such transitions as updated point-of-entry location.
                onentry_loc = self
                    .add_executable(
                        executable,
                        pg_id,
                        int_queue,
                        onentry_loc,
                        &vars,
                        interner,
                        omg_types,
                    )
                    .with_context(|| {
                        format!(
                            "failed building executable content on entry of state {}",
                            state.id
                        )
                    })?;
            }
            // Make immutable
            let onentry_loc = onentry_loc;

            // Location where autonomous/eventless/NULL transitions activate
            let mut null_trans = onentry_loc;
            // Location where internal events are dequeued
            let int_queue_loc = self.cs.new_location(pg_id).expect("program graph exists!");
            // Location where external events are dequeued
            let ext_queue_loc = self.cs.new_location(pg_id).expect("program graph exists!");
            // Location where eventful transitions activate
            let mut eventful_trans = self.cs.new_location(pg_id).expect("program graph exists!");
            // int_origin_loc will not be needed outside of this scope
            {
                // Location where the origin of internal events is set as own.
                let int_origin_loc = self.cs.new_location(pg_id).expect("program graph exists!");
                // Transition dequeueing a new internal event and searching for first active eventful transition
                self.cs
                    .add_transition(pg_id, int_queue_loc, dequeue_int, int_origin_loc, None)
                    .expect("hand-coded args");
                // Transition dequeueing a new internal event and searching for first active eventful transition
                self.cs
                    .add_transition(pg_id, int_origin_loc, set_int_origin, eventful_trans, None)
                    .expect("hand-coded args");
            }
            // Action denoting checking if internal queue is empty;
            // if so, move to external queue.
            // Notice that one and only one of `int_dequeue` and `empty_int_queue` can be executed at a given time.
            // empty_int_queue will not be needed outside of this scope
            {
                let empty_int_queue = self
                    .cs
                    .new_probe_empty_queue(pg_id, int_queue)
                    .expect("hand-coded args");
                self.cs
                    .add_transition(pg_id, int_queue_loc, empty_int_queue, ext_queue_loc, None)
                    .expect("hand-coded args");
            }
            // Location where parameters of events are read into suitable variables.
            let ext_event_processing_param =
                self.cs.new_location(pg_id).expect("program graph exists!");
            // Dequeue a new external event and search for first active named transition.
            self.cs
                .add_transition(
                    pg_id,
                    ext_queue_loc,
                    dequeue_ext,
                    ext_event_processing_param,
                    None,
                )
                .expect("hand-coded args");
            // Keep track of all known events.
            let mut known_events = Vec::new();
            // Retrieve external event's parameters
            // We need to set up the parameter-passing channel for every possible event that could be sent,
            // and from any possible other FSM.
            for (event_index, event_builder) in self
                .events
                .iter()
                .enumerate()
                // only consider events that can activate some transition and that some other process is sending.
                .filter(|(_, eb)| eb.receivers.contains(&pg_id) && !eb.senders.is_empty())
            {
                for &sender_id in &event_builder.senders {
                    // Expression checking event and sender correspond to the given ones.
                    let is_event_sender = BooleanExpr::NatEqual(
                        NaturalExpr::from(event_index as Natural),
                        NaturalExpr::Var(current_event_var),
                    ) & BooleanExpr::NatEqual(
                        NaturalExpr::from(u16::from(sender_id) as Natural),
                        NaturalExpr::Var(origin_var),
                    );
                    // Add event (and sender) to list of known events.
                    known_events.push(is_event_sender.to_owned());
                    if let Some(&read_params) = params_actions.get(&(sender_id, event_index)) {
                        self.cs
                            .add_transition(
                                pg_id,
                                ext_event_processing_param,
                                read_params,
                                eventful_trans,
                                Some(is_event_sender),
                            )
                            .expect("hand-coded args");
                    } else {
                        self.cs
                            .add_autonomous_transition(
                                pg_id,
                                ext_event_processing_param,
                                eventful_trans,
                                Some(is_event_sender),
                            )
                            .expect("hand-coded args");
                    }
                }
            }
            // Proceed if event is unknown (without retrieving parameters).
            let unknown_event = (!known_events.is_empty())
                .then(|| !(BooleanExpr::Or(known_events.into_boxed_slice())));
            self.cs
                .add_autonomous_transition(
                    pg_id,
                    ext_event_processing_param,
                    eventful_trans,
                    unknown_event,
                )
                .expect("has to work");

            // Consider each of the state's transitions.
            for (transition_index, transition) in state.transitions.iter().enumerate() {
                // Skip if event is never sent/raised
                if let Some(ref event_name) = transition.event {
                    let event_index = *self
                        .event_indexes
                        .get(event_name)
                        .expect("event must be registered");
                    if self.events[event_index].senders.is_empty() {
                        warn!(
                            "event '{event_name}' in FSM '{}' is never sent, skipping",
                            self.fsm_names.get(&pg_id.into()).expect("PG name")
                        );
                        continue;
                    }
                }
                trace!(
                    target: "build",
                    "build {} transition to {}",
                    transition
                        .event.as_deref()
                        .unwrap_or("eventless"),
                    transition.target
                );
                // Get or create the location corresponding to the target state.
                let target_loc = *states
                    .entry(transition.target.to_owned())
                    .or_insert_with(|| self.cs.new_location(pg_id).expect("pg_id should exist"));

                // Set up origin and parameters for conditional/executable content.
                if let Some(ref event_name) = transition.event {
                    let event_index = *self
                        .event_indexes
                        .get(event_name)
                        .expect("event must be registered");
                    omg_types.type_defs.extend([
                        (
                            String::from("_EventDataType"),
                            OmgTypeDef::Structure(BTreeMap::from_iter(
                                params_vars
                                    .iter()
                                    .filter(|((ev_ix, _), _)| *ev_ix == event_index)
                                    .map(|((_, param_name), (t, _))| {
                                        (param_name.to_owned(), t.clone())
                                    }),
                            )),
                        ),
                        (
                            String::from("_EventType"),
                            OmgTypeDef::Structure(BTreeMap::from_iter([
                                (String::from("origin"), OmgType::Base(OmgBaseType::Uri)),
                                (
                                    String::from("data"),
                                    OmgType::Custom(String::from("_EventDataType")),
                                ),
                            ])),
                        ),
                    ]);
                    let mut event_vars = self.events[event_index]
                        .params
                        .keys()
                        .flat_map(|param_name| {
                            &params_vars
                                .get(&(event_index, param_name.clone()))
                                .expect("param")
                                .1
                        })
                        .cloned()
                        .collect::<Vec<_>>();
                    event_vars.push((origin_var, Type::Natural));
                    vars.insert(
                        String::from("_event"),
                        (OmgType::Custom(String::from("_EventType")), event_vars),
                    );
                }
                // Condition activating the transition.
                // It has to be parsed/built as a Boolean expression.
                // Could fail if `expr` is invalid.
                let cond: Option<Vec<CsExpression>> = transition
                    .cond
                    .as_ref()
                    .map(|cond| {
                        expression(
                            cond,
                            interner,
                            &vars,
                            Some(&OmgBaseType::Boolean.into()),
                            omg_types,
                        ).with_context(|| format!("failed building conditional expression for transition #{transition_index} in state {}", state.id))
                    })
                    .transpose()?;
                if cond.as_ref().is_some_and(|cond| cond.len() != 1) {
                    bail!("condition is not a boolean expression");
                }
                let cond = cond.map(|cond| cond.first().expect("length 1").clone());
                let cond = cond
                    .map(|cond| {
                        if let Expression::Boolean(bool_expr) = cond {
                            Ok(bool_expr)
                        } else {
                            bail!("condition is not a boolean expression")
                        }
                    })
                    .transpose()?;

                // Location corresponding to checking if the transition is active.
                // Has to be defined depending on the type of transition.
                let check_trans_loc;
                // Location corresponding to verifying the transition is not active and moving to next one.
                let next_trans_loc = self.cs.new_location(pg_id).expect("{pg_id:?} exists");

                // Guard for transition.
                // Has to be defined depending on the type of transition, etc...
                let guard;
                // Proceed depending on whether the transition is eventless or activated by event.
                if let Some(event_name) = transition.event.as_ref() {
                    let event_index = *self
                        .event_indexes
                        .get(event_name)
                        .expect("event must be registered");
                    // Check if the current event (internal or external) corresponds to the event activating the transition.
                    let event_match = BooleanExpr::NatEqual(
                        NaturalExpr::Var(current_event_var),
                        NaturalExpr::from(event_index as Natural),
                    );
                    // TODO FIXME: optimize And/Or expressions
                    guard = Some(cond.map_or(event_match.clone(), |cond| event_match & cond));
                    // Check this transition after the other eventful transitions.
                    check_trans_loc = eventful_trans;
                    // Move location of next eventful transitions to a new location.
                    eventful_trans = next_trans_loc;
                } else {
                    // NULL (autonomous/eventless) transition
                    // No event needs to happen in order to trigger this transition.
                    guard = cond;
                    // Check this transition after the other eventless transitions.
                    check_trans_loc = null_trans;
                    // Move location of next eventless transitions to a new location.
                    null_trans = next_trans_loc;
                }

                // If transition is active, execute the relevant executable content and then the transition to the target.
                // Could fail if 'cond' expression was not acceptable as guard.
                let mut exec_trans_loc = self.cs.new_location(pg_id)?;
                self.cs.add_autonomous_transition(
                    pg_id,
                    check_trans_loc,
                    exec_trans_loc,
                    guard.to_owned(),
                )?;
                // First execute the executable content of the state's `on_exit` tag,
                // then that of the `transition` tag, following the specs.
                for exec in state.on_exit.iter() {
                    exec_trans_loc = self
                        .add_executable(
                            exec,
                            pg_id,
                            int_queue,
                            exec_trans_loc,
                            &vars,
                            interner,
                            omg_types,
                        )
                        .with_context(|| {
                            format!(
                                "failed building executable content on exit of state {}",
                                state.id
                            )
                        })?;
                }
                for exec in transition.effects.iter() {
                    exec_trans_loc = self
                        .add_executable(
                            exec,
                            pg_id,
                            int_queue,
                            exec_trans_loc,
                            &vars,
                            interner,
                            omg_types,
                        )
                        .with_context(|| {
                            format!(
                                "failed building executable content of transition #{transition_index} of state {}",
                                state.id
                            )
                        })?;
                }
                // Transitioning to the target state/location.
                // At this point, the transition cannot be stopped so there can be no guard.
                self.cs
                    .add_autonomous_transition(pg_id, exec_trans_loc, target_loc, None)
                    .expect("has to work");
                // If the current transition is not active, move on to check the next one.
                // NOTE: an autonomous transition without cond is always active so there is no point processing further transitions.
                // This happens in State Charts already, so we model it faithfully without optimizations.
                if let Some(guard) = guard {
                    self.cs
                        .add_autonomous_transition(
                            pg_id,
                            check_trans_loc,
                            next_trans_loc,
                            Some(!guard),
                        )
                        .expect("cannot fail because guard was already checked");
                }
            }

            // Connect NULL events with named events
            // by transitioning from last "NULL" location to dequeuing event location.
            self.cs
                .add_autonomous_transition(pg_id, null_trans, int_queue_loc, None)?;
            // Return to dequeue a new (internal or external) event.
            self.cs
                .add_autonomous_transition(pg_id, eventful_trans, int_queue_loc, None)?;
        }
        Ok(())
    }

    // WARN: vars and params have the same type so they could be easily swapped by mistake when calling the function.
    fn add_executable(
        &mut self,
        executable: &Executable,
        pg_id: PgId,
        int_queue: Channel,
        loc: Location,
        vars: &BTreeMap<String, (OmgType, Vec<(Var, Type)>)>,
        interner: &Interner,
        omg_types: &mut OmgTypes,
    ) -> Result<Location, anyhow::Error> {
        match executable {
            Executable::Raise { event } => {
                // Create event, if it does not exist already.
                let event_idx = self.event_index(event);
                let raise = self.cs.new_send(
                    pg_id,
                    int_queue,
                    vec![CsExpression::from(event_idx as Natural)],
                )?;
                let next_loc = self.cs.new_location(pg_id)?;
                // queue the internal event
                self.cs.add_transition(pg_id, loc, raise, next_loc, None)?;
                Ok(next_loc)
            }
            Executable::Send(Send {
                event,
                target,
                delay,
                params: send_params,
            }) => {
                // params have to be ordered by name!
                let mut send_params = send_params.clone();
                send_params.sort_unstable_by_key(|p| p.name.clone());

                let event_idx = *self
                    .event_indexes
                    .get(event)
                    .ok_or(anyhow!("event not found"))?;
                let mut loc = loc;
                if let Some(delay) = delay {
                    // WARN NOTE FIXME: here we could reuse some other clock instead of creating a new one every time.
                    let clock = self.cs.new_clock(pg_id).expect("new clock");
                    let reset = self.cs.new_action(pg_id).expect("action");
                    self.cs.add_reset(pg_id, reset, clock).expect("add reset");
                    let next_loc = self
                        .cs
                        .new_timed_location(pg_id, &[(clock, TimeRange::new(0..*delay + 1))])
                        .expect("PG exists");
                    self.cs
                        .add_transition(pg_id, loc, reset, next_loc, None)
                        .expect("params are right");
                    loc = next_loc;
                    let next_loc = self.cs.new_location(pg_id).expect("PG exists");
                    self.cs
                        .add_autonomous_timed_transition(
                            pg_id,
                            loc,
                            next_loc,
                            None,
                            &[(clock, TimeRange::new(*delay..))],
                        )
                        .expect("autonomous timed transition");
                    loc = next_loc;
                }
                if let Some(target) = target {
                    let done_loc = self.cs.new_location(pg_id)?;
                    let targets;
                    let target_expr;
                    match target {
                        Target::Id(target) => {
                            let target_builder = self
                                .fsm_builders
                                .get(target)
                                .ok_or(anyhow!(format!("target {target} not found")))?;
                            targets = vec![target_builder.pg_id];
                            target_expr =
                                Some(NaturalExpr::from(u16::from(target_builder.pg_id) as Natural));
                        }
                        Target::Expr(targetexpr) => {
                            let target_exprs = expression(
                                targetexpr,
                                interner,
                                vars,
                                Some(&OmgBaseType::Uri.into()),
                                omg_types,
                            ).with_context(|| format!("failed building target expression of <send event=\"{event}\"> element"))?;
                            if target_exprs.len() != 1 {
                                bail!("epression is not a target");
                            }
                            target_expr = if let Some(Expression::Natural(nat_expr)) =
                                target_exprs.first().cloned()
                            {
                                Some(nat_expr)
                            } else {
                                bail!("targetexpr not a target expression")
                            };
                            targets = self.events[event_idx].receivers.iter().cloned().collect();
                        }
                    }
                    for target_id in targets {
                        let target_name = self.fsm_names.get(&target_id.into()).unwrap();
                        let target_builder =
                            self.fsm_builders.get(target_name).expect("it must exist");
                        let target_ext_queue = target_builder.ext_queue;
                        let send_event = self
                            .cs
                            .new_send(
                                pg_id,
                                target_ext_queue,
                                vec![
                                    CsExpression::from(event_idx as Natural),
                                    CsExpression::from(u16::from(pg_id) as Natural),
                                ],
                            )
                            .expect("params are hard-coded");

                        // Send event and event origin before moving on to next location.
                        let mut next_loc = self.cs.new_location(pg_id).expect("PG exists");
                        self.cs
                            .add_transition(
                                pg_id,
                                loc,
                                send_event,
                                next_loc,
                                target_expr.as_ref().map(|target_expr| {
                                    BooleanExpr::NatEqual(
                                        NaturalExpr::from(u16::from(target_id) as Natural),
                                        target_expr.to_owned(),
                                    )
                                }),
                            )
                            .expect("params are right");

                        // Pass parameters. This could fail due to param content.
                        if !send_params.is_empty() {
                            // Updates next location.
                            next_loc = self
                                .send_params(
                                    pg_id,
                                    target_id,
                                    &send_params,
                                    event_idx,
                                    next_loc,
                                    vars,
                                    interner,
                                    omg_types,
                                )
                                .with_context(|| {
                                    format!("failed sending params for event '{event}'")
                                })?;
                        }
                        // Once sending event and args done, get to exit-point
                        self.cs
                            .add_autonomous_transition(pg_id, next_loc, done_loc, None)
                            .expect("hand-made args");
                    }
                    // Return exit point
                    Ok(done_loc)
                } else {
                    // WARN: This behavior is non-compliant with the SCXML specification
                    // An event sent without specifying the target is sent to all FSMs that can process it
                    let targets = self.events[event_idx]
                        .receivers
                        .iter()
                        .cloned()
                        .collect::<Vec<_>>();
                    let mut next_loc = loc;
                    for target in targets {
                        let target_name = self.fsm_names.get(&target.into()).cloned();
                        next_loc = self.add_executable(
                            &Executable::Send(Send {
                                event: event.to_owned(),
                                target: target_name.map(Target::Id),
                                delay: *delay,
                                params: send_params.to_owned(),
                            }),
                            pg_id,
                            int_queue,
                            next_loc,
                            vars,
                            interner,
                            omg_types,
                        )?;
                    }
                    Ok(next_loc)
                }
            }
            Executable::Assign { location, expr } => {
                // Add a transition that perform the assignment via the effect of the `assign` action.
                let (omg_type, scan_vars) =
                    vars.get(location).ok_or(anyhow!("undefined variable"))?;
                let expr = expression(expr, interner, vars, Some(omg_type), omg_types)
                    .with_context(|| {
                        format!(
                            "failed building expression in <assign> element for location {location}"
                        )
                    })?;
                let assign = self.cs.new_action(pg_id).expect("PG exists");
                scan_vars
                    .iter()
                    .zip(expr)
                    .try_for_each(|((var, scan_type), expr)| {
                        if expr.r#type() == *scan_type {
                            self.cs.add_effect(pg_id, assign, *var, expr)
                        } else {
                            Err(CsError::Type(TypeError::TypeMismatch))
                        }
                    })
                    .with_context(|| {
                        format!("failed building assignments for location '{location}'")
                    })?;
                let next_loc = self.cs.new_location(pg_id).unwrap();
                self.cs.add_transition(pg_id, loc, assign, next_loc, None)?;
                Ok(next_loc)
            }
            Executable::If(If { r#elif, r#else, .. }) => {
                // We go to this location after the if/elif/else block
                let end_loc = self.cs.new_location(pg_id).unwrap();
                let mut curr_loc = loc;
                for (cond, execs) in r#elif {
                    let mut next_loc = self.cs.new_location(pg_id).unwrap();
                    let cond = expression(
                        cond,
                        interner,
                        vars,
                        Some(&OmgBaseType::Boolean.into()),
                        omg_types,
                    )
                    .context("failed building condition expression in <if> element")?;
                    if cond.len() != 1 {
                        bail!("<cond> is not a boolean expression");
                    }
                    let cond = if let Expression::Boolean(bool_expr) =
                        cond.first().expect("len equals 1").clone()
                    {
                        bool_expr
                    } else {
                        bail!("targetexpr not a target expression")
                    };
                    self.cs.add_autonomous_transition(
                        pg_id,
                        curr_loc,
                        next_loc,
                        Some(cond.to_owned()),
                    )?;
                    for exec in execs {
                        next_loc = self
                            .add_executable(
                                exec, pg_id, int_queue, next_loc, vars, interner, omg_types,
                            )
                            .context("failed building executable content in <if> element")?;
                    }
                    // end of `if` branch, go to end_loc
                    self.cs
                        .add_autonomous_transition(pg_id, next_loc, end_loc, None)?;
                    // `elif/else` branch
                    let old_loc = curr_loc;
                    curr_loc = self.cs.new_location(pg_id).unwrap();
                    self.cs
                        .add_autonomous_transition(pg_id, old_loc, curr_loc, Some(!cond))
                        .unwrap();
                }
                // Add executables for `else` (if any)
                for executable in r#else.iter().flatten() {
                    curr_loc = self
                        .add_executable(
                            executable, pg_id, int_queue, curr_loc, vars, interner, omg_types,
                        )
                        .context("failed building executable content in <else> element")?;
                }
                self.cs
                    .add_autonomous_transition(pg_id, curr_loc, end_loc, None)?;
                Ok(end_loc)
            }
        }
    }

    // WARN: vars and params have the same type so they could be easily swapped by mistake when calling the function.
    fn send_params(
        &mut self,
        pg_id: PgId,
        target_id: PgId,
        params: &[Param],
        event_idx: usize,
        param_loc: Location,
        vars: &BTreeMap<String, (OmgType, Vec<(Var, Type)>)>,
        interner: &Interner,
        omg_types: &mut OmgTypes,
    ) -> Result<Location, anyhow::Error> {
        // assert!(!params.is_empty());
        let mut exprs = Vec::new();
        for (p, param_type) in self.events[event_idx].params.clone().iter() {
            // Check that param is not missing
            if let Some(param) = params.iter().find(|param| param.name == *p) {
                assert_eq!(&param.omg_type, param_type);
                let param_type = param_type
                    .as_ref()
                    .ok_or_else(|| anyhow!("unknown type for param {p}"))?;
                // Build expression from ECMAScript expression.
                let expr = expression(&param.expr, interner, vars, Some(param_type), omg_types)
                    .with_context(|| {
                        format!(
                            "failed building expr for param '{}' of type {param_type:?}",
                            param.name
                        )
                    })?;
                exprs.extend_from_slice(&expr);
            } else {
                warn!("missing param {p}, sending default value");
                // bail!("missing param {p}");
                let expr = param_type
                    .as_ref()
                    .ok_or_else(|| anyhow!("unknown type for param {p}"))?
                    .to_scan_types(omg_types)
                    .with_context(|| format!("failed converting param '{p}' type to Scan types"))?;
                exprs.extend(
                    expr.iter()
                        .map(|scan_type| Expression::from(scan_type.default_value())),
                );
            }
        }
        // Retrieve or create channel for parameter passing.
        let scan_types = exprs.iter().map(|expr| expr.r#type()).collect::<Vec<_>>();
        let param_chn = *self
            .parameter_channels
            .entry((pg_id, target_id, event_idx))
            .or_insert_with(|| self.cs.new_channel(scan_types, None));
        // Can return error if expr is badly typed
        let pass_param = self.cs.new_send(pg_id, param_chn, exprs)?;
        let next_loc = self.cs.new_location(pg_id).expect("PG exists");
        self.cs
            .add_transition(pg_id, param_loc, pass_param, next_loc, None)
            .expect("hand-made params are correct");
        Ok(next_loc)
    }

    fn build_ports(&mut self, parser: &mut Parser) -> anyhow::Result<()> {
        for (port_id, port) in parser.properties.ports.iter() {
            let origin_builder = self
                .fsm_builders
                .get(&port.origin)
                .ok_or_else(|| anyhow!("missing origin fsm {} for port {port_id}", port.origin))?;
            let origin = origin_builder.pg_id;
            let target_builder = self
                .fsm_builders
                .get(&port.target)
                .ok_or_else(|| anyhow!("missing target fsm {} for port {port_id}", port.target))?;
            let target = target_builder.pg_id;
            let event_id = *self
                .event_indexes
                .get(&port.event)
                .ok_or_else(|| anyhow!("missing event {} for port {port_id}", port.event))?;
            let event_builder = &self.events[event_id];
            if let Some((param, init)) = &port.param {
                let param_start_idx = event_builder
                    .params
                    .range(..param.clone())
                    .map(|(_, omg_type)| {
                        omg_type
                            .as_ref()
                            .ok_or_else(|| {
                                anyhow!("type of param {param} for port {port_id} not found")
                            })
                            .and_then(|omg_type| omg_type.size(&parser.types))
                    })
                    .sum::<anyhow::Result<usize>>()?;
                let param_type = event_builder
                    .params
                    .get(param)
                    .ok_or_else(|| {
                        anyhow!(
                            "param {param} of event {} in port {port_id} not found",
                            port.event
                        )
                    })?
                    .clone();
                let init = expression::<Var, Expression<Var>>(
                    init,
                    &parser.interner,
                    &BTreeMap::new(),
                    param_type.as_ref(),
                    &mut parser.types,
                )
                .with_context(|| {
                    format!("failed building default value expression for port {port_id}")
                })?
                .iter()
                .map(|expr| expr.eval_constant())
                .collect::<Result<Vec<_>, _>>()
                .with_context(|| format!("failed evaluating default value for port {port_id}"))?;
                let channel = self
                    .parameter_channels
                    .get(&(origin, target, event_id))
                    .expect("parameters' channel for event in port");
                self.port_vars.insert(
                    port_id.to_owned(),
                    (
                        param_type.ok_or_else(|| {
                            anyhow!("type of param {param} of event {} not found", port.event)
                        })?,
                        init.iter()
                            .enumerate()
                            .map(|(param_idx, init)| {
                                Expression::from_var(
                                    Atom::State(*channel, param_start_idx + param_idx),
                                    init.r#type(),
                                )
                            })
                            .collect(),
                    ),
                );

                let index = match self.ports.binary_search_by_key(channel, |(ch, _)| *ch) {
                    Ok(index) => index,
                    Err(index) => {
                        let default = event_builder
                            .params
                            .values()
                            .flat_map(|omg_type| {
                                omg_type
                                    .as_ref()
                                    .ok_or_else(|| {
                                        anyhow!(
                                            "type of param {param} for port {port_id} not found"
                                        )
                                    })
                                    .expect("omg type")
                                    .to_scan_types(&parser.types)
                                    .expect("omg type to scan type")
                                    .into_iter()
                                    .map(|t| t.default_value())
                            })
                            .collect::<Vec<Val>>();
                        self.ports.insert(index, (*channel, default));
                        index
                    }
                };
                init.iter().enumerate().for_each(|(param_idx, init)| {
                    self.ports[index].1[param_start_idx + param_idx] = *init
                });
            } else {
                // If the event has params,
                // we consider the receiving of a message in the dedicated param channel;
                // otherwise, we consider every event on the external queue and test for the event/origin to match.
                if let Some(&channel) = self.parameter_channels.get(&(origin, target, event_id)) {
                    self.port_vars.insert(
                        port_id.to_owned(),
                        (
                            OmgType::Base(OmgBaseType::Boolean),
                            vec![Expression::Boolean(BooleanExpr::Var(Atom::Event(channel)))],
                        ),
                    );
                } else {
                    let ext_queue = target_builder.ext_queue;
                    self.port_vars.insert(
                        port_id.to_owned(),
                        (
                            OmgType::Base(OmgBaseType::Boolean),
                            vec![Expression::Boolean(BooleanExpr::And(Box::new([
                                BooleanExpr::Var(Atom::Event(ext_queue)),
                                BooleanExpr::NatEqual(
                                    NaturalExpr::Var(Atom::State(ext_queue, 0)),
                                    NaturalExpr::Const(event_id as Natural),
                                ),
                                BooleanExpr::NatEqual(
                                    NaturalExpr::Var(Atom::State(ext_queue, 1)),
                                    NaturalExpr::Const(u16::from(origin) as Natural),
                                ),
                            ])))],
                        ),
                    );
                    // Default values represent a non-existing event/origin
                    if let Err(index) = self.ports.binary_search_by_key(&ext_queue, |(ch, _)| *ch) {
                        self.ports.insert(
                            index,
                            (
                                ext_queue,
                                vec![Val::from(Natural::MAX), Val::from(Natural::MAX)],
                            ),
                        );
                    }
                }
            }
        }
        Ok(())
    }

    fn build_predicates(&mut self, parser: &mut Parser) -> anyhow::Result<()> {
        for predicate in parser.properties.predicates.iter() {
            let predicate = expression(
                predicate,
                &parser.interner,
                &self.port_vars,
                Some(&OmgType::Base(OmgBaseType::Boolean)),
                &mut parser.types,
            )
            .with_context(|| format!("failed building predicate {predicate:?}"))?;
            if predicate.len() != 1 {
                bail!("predicate is not a boolean expression");
            } else if let Expression::Boolean(predicate) =
                predicate.first().expect("len of predicate is 1")
            {
                self.predicates.push(predicate.clone());
            } else {
                bail!("predicate is not a boolean expression");
            }
        }
        Ok(())
    }

    fn build_model(
        mut self,
        parser: Parser,
        properties: &[String],
        assumes: &[String],
        all_properties: bool,
    ) -> anyhow::Result<(ScxmlScan, ScxmlModel)> {
        let cs = self.cs.build();
        let mut model = TransitionSystem::new(cs);
        let port_vars = self
            .port_vars
            .into_iter()
            .map(|(name, (omg_type, exprs))| (name, omg_type, exprs))
            .collect::<Vec<_>>();
        self.ports.sort_unstable_by_key(|(c, _)| *c);
        for (channel, init) in &self.ports {
            model.add_port(*channel, init.clone()).expect("add port");
        }
        for pred_expr in self.predicates {
            model.add_predicate(pred_expr).expect("add predicate");
        }
        // Shrink model storage (just an optimization);
        model.shrink();

        // build properties (same logic)
        let pmtl_properties: Option<(Vec<_>, Vec<_>)> = parser
            .properties
            .guarantees
            .iter()
            .filter(|(name, _)| all_properties || properties.contains(name))
            .map(|(name, prop)| {
                if let crate::parser::Property::Pmtl(pmtl_prop) = prop {
                    Some((name.clone(), pmtl_prop.clone()))
                } else {
                    None
                }
            })
            .collect();
        let pmtl_assumes: Option<(Vec<_>, Vec<_>)> = parser
            .properties
            .guarantees
            .iter()
            .filter(|(name, _)| assumes.contains(name))
            .map(|(name, prop)| {
                if let crate::parser::Property::Pmtl(pmtl_prop) = prop {
                    Some((name.clone(), pmtl_prop.clone()))
                } else {
                    None
                }
            })
            .collect();
        let ctlp_properties: Option<(Vec<_>, Vec<_>)> = parser
            .properties
            .guarantees
            .iter()
            .filter(|(name, _)| all_properties || properties.contains(name))
            .map(|(name, prop)| {
                if let crate::parser::Property::Ctlp(ctlp_prop) = prop {
                    Some((name.clone(), ctlp_prop.clone()))
                } else {
                    None
                }
            })
            .collect();
        let ctlp_assumes: Option<(Vec<_>, Vec<_>)> = parser
            .properties
            .guarantees
            .iter()
            .filter(|(name, _)| assumes.contains(name))
            .map(|(name, prop)| {
                if let crate::parser::Property::Ctlp(ctlp_prop) = prop {
                    Some((name.clone(), ctlp_prop.clone()))
                } else {
                    None
                }
            })
            .collect();
        let assume_names;
        let guarantee_names;
        let scan = match (pmtl_assumes, pmtl_properties, ctlp_assumes, ctlp_properties) {
            (None, None, None, None) => bail!("properties not found"),
            (
                None,
                None,
                Some((ctlp_guarantee_names, ctlp_guarantees)),
                Some((ctlp_assume_names, ctlp_assumes)),
            ) => {
                let oracle = CtlpOracle::new(ctlp_assumes.as_slice(), ctlp_guarantees.as_slice());
                assume_names = ctlp_assume_names;
                guarantee_names = ctlp_guarantee_names;
                ScxmlScan::Ctlp(Scan::new(model, oracle))
            }
            (
                Some((pmtl_assume_names, pmtl_assumes)),
                Some((pmtl_guarantee_names, pmtl_guarantees)),
                None,
                None,
            ) => {
                let oracle = PmtlOracle::new(pmtl_assumes.as_slice(), pmtl_guarantees.as_slice());
                assume_names = pmtl_assume_names;
                guarantee_names = pmtl_guarantee_names;
                ScxmlScan::Pmtl(Scan::new(model, oracle))
            }
            _ => bail!("properties have different logics"),
        };

        let mut events = Vec::from_iter(self.event_indexes);
        events.sort_unstable_by_key(|(_, idx)| *idx);
        let events = events
            .into_iter()
            .enumerate()
            .map(|(enum_i, (name, idx))| {
                assert_eq!(enum_i, idx);
                let params = &self.events[idx].params;
                let params_types =
                    (!params.is_empty()).then_some(OmgTypeDef::Structure(BTreeMap::from_iter(
                        params
                            .iter()
                            .map(|(name, t)| (name.clone(), t.as_ref().unwrap().clone())),
                    )));
                (name, params_types)
            })
            .collect();

        Ok((
            scan,
            ScxmlModel {
                fsm_names: self.fsm_names,
                parameters: self
                    .parameter_channels
                    .into_iter()
                    .map(|((src, trg, event), chn)| (chn, (src, trg, event)))
                    .collect(),
                ext_queues: self
                    .fsm_builders
                    .values()
                    .map(|b| (b.ext_queue, b.pg_id))
                    .collect(),
                int_queues: self.int_queues,
                events,
                port_vars,
                assumes: assume_names,
                guarantees: guarantee_names,
                omg_types: parser.types,
                ports: self.ports.iter().map(|(c, _)| *c).collect(),
            },
        ))
    }
}
