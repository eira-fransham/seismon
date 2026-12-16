use std::{any::Any, collections::VecDeque, marker::PhantomData, ops::ControlFlow};

use bevy_ecs::{
    component::Component,
    entity::Entity,
    event::EntityEvent,
    hierarchy::ChildOf,
    message::{Message, Messages},
    observer::On,
    query::{Has, QueryState, With},
    system::{Commands, In, IntoSystem, Local, Query, SystemId, SystemParam},
    world::World,
};
use bevy_log::{error, info, warn};
use hashbrown::HashMap;

use crate::{
    CName, Cmd, CmdKind, CmdName, CmdStream, CommandImpl, ConsoleError, CvarValue, Registry,
    RunCmd, Text, Trigger, UnhandledCmd,
    registry::{ActionSystem, BuiltinSystem, EqHack, OnSetCvarSystem, UnhandledSystem},
};

pub trait FromWithWorld<Other> {
    fn from_with_world(other: Other, world: &mut World) -> Self;
}

pub trait IntoWithWorld<Other> {
    fn into_with_world(self, world: &mut World) -> Other;
}

impl<T, U> FromWithWorld<T> for U
where
    U: From<T>,
{
    fn from_with_world(other: T, _: &mut World) -> Self {
        Self::from(other)
    }
}

impl<T, U> IntoWithWorld<T> for U
where
    T: FromWithWorld<U>,
{
    fn into_with_world(self, world: &mut World) -> T {
        T::from_with_world(self, world)
    }
}

/// A command that hasn't finished yet. `system` is run with `In<(caller, context)>` on the next
/// frame, and so on until it finishes.
pub struct CommandIncomplete<T, S, O, M>
where
    T: ?Sized,
{
    pub context: Box<T>,
    pub system: S,
    pub marker: PhantomData<(O, M)>,
}

type ErasedCommandIncomplete = CommandIncomplete<
    dyn Any + Send,
    SystemId<In<(Entity, Box<dyn Any + Send>)>, ErasedBuiltinSystemReturn>,
    ErasedBuiltinSystemReturn,
    (),
>;

impl<T, S, O, M> FromWithWorld<CommandIncomplete<T, S, O, M>> for ErasedBuiltinSystemReturn
where
    T: Any + Send,
    S: IntoSystem<In<(Entity, Box<T>)>, O, M> + 'static,
    O: IntoWithWorld<Self> + 'static,
{
    fn from_with_world(other: CommandIncomplete<T, S, O, M>, world: &mut World) -> Self {
        let erased_system = |In((caller, any)): In<(Entity, Box<dyn Any + Send>)>| {
            (caller, any.downcast().expect("Invalid context passed to command continuation"))
        };
        let erased_system_id = world.register_system_cached(
            erased_system
                .pipe(other.system)
                .pipe(|In(out): In<O>, world: &mut World| out.into_with_world(world)),
        );

        Self::ContinueWith(CommandIncomplete {
            context: other.context,
            system: erased_system_id,
            marker: PhantomData,
        })
    }
}

impl<Context, Out> From<ControlFlow<Out, Box<Context>>> for ErasedBuiltinSystemReturn
where
    Context: Any + Send,
    Out: Into<ExecResult> + Send,
{
    fn from(other: ControlFlow<Out, Box<Context>>) -> Self {
        match other {
            ControlFlow::Continue(context) => Self::Continue(context),
            ControlFlow::Break(exec_result) => Self::Done(exec_result.into()),
        }
    }
}

pub enum ErasedBuiltinSystemReturn {
    Continue(Box<dyn Any + Send>),
    ContinueWith(ErasedCommandIncomplete),
    Done(ExecResult),
}

impl<T> From<T> for ErasedBuiltinSystemReturn
where
    T: Into<ExecResult>,
{
    fn from(value: T) -> Self {
        Self::Done(value.into())
    }
}

pub trait CmdExt {
    fn println<T: Into<Text>>(&self, text: T);
    fn println_alert<T: Into<Text>>(&self, text: T);
}

#[derive(Default, Debug, Copy, Clone, PartialEq, Eq)]
pub enum OutputType {
    #[default]
    Console,
    Alert,
}

/// Output produced by executing a command.
///
/// Only emitted if the `capture_out` field of [`crate::CommandsPlugin`] is set,
/// otherwise command output is logged using `info!`/`warn!`.
#[derive(Message, Clone, Debug)]
pub struct CommandOutput {
    /// The entity whose [`PendingCommands`] ran the command that produced this output.
    pub caller: Entity,
    pub output: Text,
    pub output_ty: OutputType,
}

/// Sets a cvar in the [`Registry`] used by `entity`, i.e. the one on `entity` or on its nearest
/// [`ChildOf`] ancestor with one. Triggering this on an entity without a registry logs a warning.
///
/// The event propagates up the [`ChildOf`] hierarchy until it reaches a registry, so observers
/// see `entity` as the entity it has reached, and the caller as
/// [`On::original_event_target`].
#[derive(EntityEvent, Clone, Debug)]
#[entity_event(propagate, auto_propagate)]
pub struct SetCvar {
    /// The caller, whose registry holds the cvar.
    pub entity: Entity,
    pub name: CName,
    pub value: CvarValue,
}

impl SetCvar {
    pub fn new(entity: Entity, name: impl Into<CName>, value: impl Into<CvarValue>) -> Self {
        Self { entity, name: name.into(), value: value.into() }
    }
}

/// Sets the cvar of each [`SetCvar`] in the first registry that it reaches.
pub(crate) fn set_cvar(
    mut set: On<SetCvar>,
    mut entities: Query<(Option<&mut Registry>, Has<ChildOf>)>,
) {
    let Ok((registry, has_parent)) = entities.get_mut(set.entity) else {
        return;
    };
    match registry {
        Some(mut registry) => {
            set.propagate(false);
            if let Err(e) = registry.set_cvar_raw(&set.name, set.value.clone()) {
                warn!("{e}");
            }
        }
        None if !has_parent => {
            warn!("Can't set {}: {} has no registry", set.name, set.original_event_target());
        }
        None => {}
    }
}

#[derive(Default)]
pub struct ExecResult {
    pub output: Text,
    pub output_ty: OutputType,
}

impl From<String> for ExecResult {
    fn from(value: String) -> Self {
        Self { output: value.into(), ..Default::default() }
    }
}

impl From<&'static str> for ExecResult {
    fn from(value: &'static str) -> Self {
        Self { output: value.into(), ..Default::default() }
    }
}

impl From<Text> for ExecResult {
    fn from(value: Text) -> Self {
        Self { output: value, ..Default::default() }
    }
}

impl From<()> for ExecResult {
    fn from(_: ()) -> Self {
        Default::default()
    }
}

/// Identifies a sequence in a [`PendingCommands`].
#[derive(Copy, Clone, PartialEq, Eq, Hash, Debug)]
pub(crate) struct SequenceId(u64);

/// Commands that run in order, e.g. the commands bound to a key.
#[derive(Debug)]
struct Sequence {
    id: SequenceId,
    stream: Option<CmdStream>,
    queue: VecDeque<Cmd>,
}

/// Commands queued for execution, as sequences that run alongside each other.
///
/// Each sequence runs in order, but when one pauses (e.g. for `wait`), the others carry on, like
/// in the Source engine rather than Quake's single command buffer. Each frame, the sequences run
/// oldest first.
///
/// The entity holding this is the *caller* of the commands queued on it. Commands are queued by
/// triggering [`RunCmd`] on the entity, and run against the [`Registry`] on the entity or on its
/// nearest [`ChildOf`] ancestor with one (see [`CmdRegistry`]).
#[derive(Component, Default, Debug)]
pub struct PendingCommands {
    sequences: VecDeque<Sequence>,
    next_id: u64,
    /// The sequence that is running, which [`PendingCommands::push_front`] queues in.
    current: Option<SequenceId>,
}

impl PendingCommands {
    pub fn new() -> Self {
        Self::default()
    }

    fn new_id(&mut self) -> SequenceId {
        let id = SequenceId(self.next_id);
        self.next_id += 1;
        id
    }

    /// Queues `cmds` as a new sequence.
    pub fn push_sequence(&mut self, cmds: impl IntoIterator<Item = Cmd>) {
        let id = self.new_id();
        self.sequences.push_back(Sequence { id, stream: None, queue: cmds.into_iter().collect() });
    }

    /// Queues `cmds` at the end of the sequence for `stream`, starting one if there is none.
    pub fn push_to_stream(&mut self, stream: CmdStream, cmds: impl IntoIterator<Item = Cmd>) {
        match self.sequences.iter_mut().find(|seq| seq.stream == Some(stream)) {
            Some(seq) => seq.queue.extend(cmds),
            None => {
                let id = self.new_id();
                self.sequences.push_back(Sequence {
                    id,
                    stream: Some(stream),
                    queue: cmds.into_iter().collect(),
                });
            }
        }
    }

    /// Queues `cmd` to run next in the sequence that is running, e.g. to run the commands of an
    /// alias or a config file before the rest of the sequence that ran it. If no sequence is
    /// running, it is queued as a new sequence that runs before the others.
    pub fn push_front(&mut self, cmd: Cmd) {
        let current = self.current.and_then(|id| self.sequences.iter_mut().find(|s| s.id == id));
        match current {
            Some(seq) => seq.queue.push_front(cmd),
            None => {
                let id = self.new_id();
                self.sequences.push_front(Sequence { id, stream: None, queue: [cmd].into() });
            }
        }
    }

    /// Whether no commands are queued. A sequence may still be paused, e.g. by `wait`, with
    /// nothing queued after the pause.
    pub fn is_empty(&self) -> bool {
        self.sequences.iter().all(|seq| seq.queue.is_empty())
    }

    /// Whether there are no sequences, including paused ones.
    #[cfg(test)]
    pub(crate) fn sequences_is_empty(&self) -> bool {
        self.sequences.is_empty()
    }

    /// Removes every queued command.
    pub(crate) fn drain(&mut self) -> impl Iterator<Item = Cmd> + '_ {
        self.sequences.drain(..).flat_map(|seq| seq.queue)
    }

    fn sequence_mut(&mut self, id: SequenceId) -> Option<&mut Sequence> {
        self.sequences.iter_mut().find(|seq| seq.id == id)
    }
}

/// Queues each [`RunCmd`] on its target's [`PendingCommands`].
pub(crate) fn queue_run_cmd(run: On<RunCmd>, mut pending: Query<&mut PendingCommands>) {
    let Ok(mut pending) = pending.get_mut(run.entity) else {
        warn!("Commands sent to {} with no command queue", run.entity);
        return;
    };
    let cmds = run.cmds.iter().cloned();
    match run.stream {
        Some(stream) => pending.push_to_stream(stream, cmds),
        None => pending.push_sequence(cmds),
    }
}

/// Finds the entity holding the [`Registry`] used by `caller`: `caller` itself, or its nearest
/// [`ChildOf`] ancestor with a registry.
pub fn registry_entity(world: &World, caller: Entity) -> Option<Entity> {
    let mut cur = caller;
    loop {
        if world.get::<Registry>(cur).is_some() {
            return Some(cur);
        }
        cur = world.get::<ChildOf>(cur)?.parent();
    }
}

/// Finds the [`Registry`] used by a caller (an entity with [`PendingCommands`]), i.e. the one on
/// the caller itself or on its nearest [`ChildOf`] ancestor with one.
#[derive(SystemParam)]
pub struct CmdRegistry<'w, 's> {
    registries: Query<'w, 's, &'static mut Registry>,
    parents: Query<'w, 's, &'static ChildOf>,
}

impl CmdRegistry<'_, '_> {
    /// The entity holding the registry used by `caller`.
    pub fn entity(&self, caller: Entity) -> Option<Entity> {
        let mut cur = caller;
        loop {
            if self.registries.contains(cur) {
                return Some(cur);
            }
            cur = self.parents.get(cur).ok()?.parent();
        }
    }

    pub fn get(&self, caller: Entity) -> Option<&Registry> {
        self.registries.get(self.entity(caller)?).ok()
    }

    pub fn get_mut(&mut self, caller: Entity) -> Option<bevy_ecs::world::Mut<'_, Registry>> {
        let entity = self.entity(caller)?;
        self.registries.get_mut(entity).ok()
    }
}

pub(crate) fn execute_console(
    world: &mut World,
    caller_query: &mut QueryState<Entity, With<PendingCommands>>,
    mut running: Local<Running>,
    // Only kept to reuse the allocation.
    mut callers: Local<Vec<Entity>>,
) {
    let mut outputs = Vec::<CommandOutput>::new();
    let mut unhandled =
        world.contains_resource::<Messages<UnhandledCmd>>().then_some(Vec::<UnhandledCmd>::new());

    callers.clear();
    callers.extend(caller_query.iter(world));
    running.retain(|(caller, _), _| callers.contains(caller));

    for &caller in callers.iter() {
        // Checked here, as an earlier caller's commands can queue commands for later callers.
        let idle = world.get::<PendingCommands>(caller).is_none_or(|p| p.sequences.is_empty());
        if idle {
            continue;
        }

        let Some(registry) = registry_entity(world, caller) else {
            let mut pending = world.get_mut::<PendingCommands>(caller).expect("Queried above");
            for cmd in pending.drain() {
                warn!("Can't run {cmd}: {caller} has no registry");
            }
            running.retain(|(running_caller, _), _| *running_caller != caller);
            continue;
        };

        let mut changed_cvars = Vec::new();
        execute_queue(
            world,
            caller,
            registry,
            &mut running,
            &mut changed_cvars,
            &mut outputs,
            unhandled.as_mut(),
        );

        // Don't mark the registry as changed if there's nothing to add.
        if !changed_cvars.is_empty()
            && let Some(mut registry) = world.get_mut::<Registry>(registry)
        {
            registry.changed_cvars.extend(changed_cvars);
        }
    }

    if !outputs.is_empty() {
        if let Some(mut messages) = world.get_resource_mut::<Messages<CommandOutput>>() {
            messages.write_batch(outputs);
        } else {
            for CommandOutput { output, output_ty, .. } in outputs {
                match output_ty {
                    OutputType::Console => info!("{output}"),
                    OutputType::Alert => warn!("{output}"),
                }
            }
        }
    }

    if let Some(unhandled) = unhandled {
        world.resource_mut::<Messages<UnhandledCmd>>().write_batch(unhandled);
    }
}

/// Commands that haven't finished yet, by caller and sequence.
type Running = HashMap<(Entity, SequenceId), ErasedCommandIncomplete>;

/// Runs each sequence queued on `caller` against the [`Registry`] on `registry`, oldest first,
/// until it is empty or pauses until a later frame. Sequences queued while this runs, e.g. by a
/// command, also run.
fn execute_queue(
    world: &mut World,
    caller: Entity,
    registry: Entity,
    running: &mut Running,
    changed_cvars: &mut Vec<(EqHack<OnSetCvarSystem>, CvarValue)>,
    outputs: &mut Vec<CommandOutput>,
    mut unhandled: Option<&mut Vec<UnhandledCmd>>,
) {
    let mut index = 0;
    // The caller may have been despawned by a previous command.
    while let Some(id) =
        world.get::<PendingCommands>(caller).and_then(|p| p.sequences.get(index)).map(|s| s.id)
    {
        execute_sequence(
            world,
            (caller, id),
            registry,
            running,
            changed_cvars,
            outputs,
            unhandled.as_deref_mut(),
        );

        let Some(mut pending) = world.get_mut::<PendingCommands>(caller) else {
            break;
        };
        // A command can queue a sequence in front of this one, so find it again.
        let Some(pos) = pending.sequences.iter().position(|seq| seq.id == id) else {
            continue;
        };
        if pending.sequences[pos].queue.is_empty() && !running.contains_key(&(caller, id)) {
            pending.sequences.remove(pos);
            index = pos;
        } else {
            index = pos + 1;
        }
    }
}

/// Runs the sequence `id` on `caller` until it is empty or pauses until a later frame.
fn execute_sequence(
    world: &mut World,
    key @ (caller, id): (Entity, SequenceId),
    registry: Entity,
    running: &mut Running,
    changed_cvars: &mut Vec<(EqHack<OnSetCvarSystem>, CvarValue)>,
    outputs: &mut Vec<CommandOutput>,
    mut unhandled: Option<&mut Vec<UnhandledCmd>>,
) {
    let mut alias_expansions = 0;

    let Some(mut pending) = world.get_mut::<PendingCommands>(caller) else {
        return;
    };
    pending.current = Some(id);

    loop {
        let step = if let Some(cmd) = running.remove(&key) {
            run_continuation(world, key, cmd, running)
        } else {
            // The caller may have been despawned by a previous command.
            let Some(cmd) = world
                .get_mut::<PendingCommands>(caller)
                .and_then(|mut p| p.sequence_mut(id)?.queue.pop_front())
            else {
                break;
            };

            run_command(
                world,
                key,
                registry,
                cmd,
                running,
                changed_cvars,
                unhandled.as_deref_mut(),
                &mut alias_expansions,
            )
        };

        // `Break` pauses the sequence until the next frame.
        let ControlFlow::Continue(ExecResult { output, output_ty }) = step else {
            break;
        };
        if !output.is_empty() {
            outputs.push(CommandOutput { caller, output, output_ty });
        }
    }

    if let Some(mut pending) = world.get_mut::<PendingCommands>(caller) {
        pending.current = None;
    }
}

/// Runs the next step of a command that didn't finish on an earlier frame. Breaks if it still
/// hasn't finished.
fn run_continuation(
    world: &mut World,
    key @ (caller, _): (Entity, SequenceId),
    cmd: ErasedCommandIncomplete,
    running: &mut Running,
) -> ControlFlow<(), ExecResult> {
    let Ok(result) = world.run_system_with(cmd.system, (caller, cmd.context)) else {
        error!("Failure while running command continuation");
        return ControlFlow::Continue(ExecResult::default());
    };

    match result {
        ErasedBuiltinSystemReturn::Continue(context) => {
            running.insert(
                key,
                CommandIncomplete { context, system: cmd.system, marker: PhantomData },
            );
            ControlFlow::Break(())
        }
        ErasedBuiltinSystemReturn::ContinueWith(command_incomplete) => {
            running.insert(key, command_incomplete);
            ControlFlow::Break(())
        }
        ErasedBuiltinSystemReturn::Done(result) => ControlFlow::Continue(result),
    }
}

/// Runs `cmd`, queued on `caller`, against the [`Registry`] on `registry`. Breaks if the rest of
/// the queue has to wait, e.g. for a cvar change handler or a command that runs over several
/// frames.
#[expect(clippy::too_many_arguments, reason = "The state of `execute_queue`, passed down")]
fn run_command(
    world: &mut World,
    key @ (caller, _): (Entity, SequenceId),
    registry: Entity,
    Cmd(CmdName { name, trigger }, args): Cmd,
    running: &mut Running,
    changed_cvars: &mut Vec<(EqHack<OnSetCvarSystem>, CvarValue)>,
    unhandled: Option<&mut Vec<UnhandledCmd>>,
    alias_expansions: &mut u32,
) -> ControlFlow<(), ExecResult> {
    let Some(mut registry) = world.get_mut::<Registry>(registry) else {
        warn!("Registry for {caller} was removed while running commands");
        return ControlFlow::Break(());
    };

    // `alias +foo` and `alias -foo` define the commands run by `+foo` and `-foo`. Like other
    // aliases, they hide commands and actions with the same name.
    if let Some(trigger) = trigger {
        let prefixed = format!("{trigger}{name}");
        if let Some(CommandImpl { kind: CmdKind::Alias(body), .. }) = registry.get(&*prefixed) {
            let body = body.clone();
            return ControlFlow::Continue(expand_alias(
                world,
                caller,
                &prefixed,
                &body,
                alias_expansions,
            ));
        }
    }

    let Some(CommandImpl { kind, .. }) = registry.get_mut_untracked(&name) else {
        let on_unhandled = registry.on_unhandled;
        let cmd = Cmd(CmdName { name, trigger }, args);
        return ControlFlow::Continue(run_unhandled(world, caller, on_unhandled, cmd, unhandled));
    };

    let result: ExecResult = match (trigger, kind) {
        (None, CmdKind::Cvar { .. }) => {
            return run_cvar(&mut registry, &name, &args, changed_cvars);
        }
        (Some(_), CmdKind::Cvar { .. }) => format!("{name} is a cvar").into(),
        (None, CmdKind::Alias(body)) => {
            let body = body.clone();
            expand_alias(world, caller, &name, &body, alias_expansions)
        }
        (Some(trigger), CmdKind::Alias(_)) => format!(
            "{name} is an alias, so {trigger}{name} must be defined with \"alias {trigger}{name}\""
        )
        .into(),
        (None, CmdKind::Builtin(cmd)) => {
            let cmd = *cmd;
            return run_builtin(world, key, &name, cmd, args, running);
        }
        (Some(_), CmdKind::Builtin(_)) => {
            format!("{name} is a command, and cannot be invoked with +/-").into()
        }
        (Some(trigger), CmdKind::Action { system, state }) => {
            if *state == trigger {
                return ControlFlow::Continue(ExecResult::default());
            }
            *state = trigger;
            let system = *system;
            run_action(world, caller, system, trigger, args)
        }
        (None, CmdKind::Action { .. }) => {
            format!("{name} is an action, and must be invoked with +/-").into()
        }
    };

    ControlFlow::Continue(result)
}

/// Prints or sets the cvar `name` from the console. Breaks if the cvar has a change handler,
/// so that the handler runs before the next command.
fn run_cvar(
    registry: &mut Registry,
    name: &CName,
    args: &[CName],
    changed_cvars: &mut Vec<(EqHack<OnSetCvarSystem>, CvarValue)>,
) -> ControlFlow<(), ExecResult> {
    let new_value = match args {
        [] => {
            return ControlFlow::Continue(match registry.cvar_value(name) {
                Ok(value) => format!("\"{name}\" is \"{value}\"").into(),
                Err(e) => e.to_string().into(),
            });
        }
        [new_value] => CvarValue::from(new_value.clone()),
        _ => return ControlFlow::Continue("Too many arguments, expected 1".into()),
    };

    let Some((cvar, on_set)) = registry.get_cvar_mut(name) else {
        return ControlFlow::Continue(
            ConsoleError::NoSuchCvar { name: name.clone() }.to_string().into(),
        );
    };

    // Computed cvars are set through their accessors.
    if cvar.accessors.is_some() {
        return ControlFlow::Continue(match registry.set_cvar_raw(name, new_value) {
            Ok(_) => ExecResult::default(),
            Err(e) => e.to_string().into(),
        });
    }

    if cvar.value() == &new_value {
        return ControlFlow::Continue(ExecResult::default());
    }
    cvar.value = Some(new_value.clone());
    registry.mark_cvars_changed();

    match on_set {
        Some(on_set) => {
            changed_cvars.push((EqHack(on_set), new_value));
            ControlFlow::Break(())
        }
        None => ControlFlow::Continue(ExecResult::default()),
    }
}

/// Runs the builtin command `cmd`. Breaks if it didn't finish, so that it continues on the next
/// frame before anything else queued on `caller`.
fn run_builtin(
    world: &mut World,
    key @ (caller, _): (Entity, SequenceId),
    name: &CName,
    cmd: BuiltinSystem,
    args: Box<[CName]>,
    running: &mut Running,
) -> ControlFlow<(), ExecResult> {
    let Ok(result) = world.run_system_with(cmd, (caller, args)) else {
        error!("Failure while running command \"{name}\"");
        return ControlFlow::Continue(ExecResult::default());
    };

    match result {
        ErasedBuiltinSystemReturn::Continue(_) => {
            panic!("Misconfigured command: returned `Continue` without a first continuation")
        }
        ErasedBuiltinSystemReturn::ContinueWith(command_incomplete) => {
            running.insert(key, command_incomplete);
            ControlFlow::Break(())
        }
        ErasedBuiltinSystemReturn::Done(result) => ControlFlow::Continue(result),
    }
}

/// Runs the handler of an action whose state just changed to `trigger`, if it has one.
fn run_action(
    world: &mut World,
    caller: Entity,
    system: Option<ActionSystem>,
    trigger: Trigger,
    args: Box<[CName]>,
) -> ExecResult {
    // Without a handler, the action only records whether it's pressed.
    if let Some(system) = system
        && world.run_system_with(system, (caller, (trigger, args))).is_err()
    {
        error!("Command handler was registered in the registry but not in the world");
    }

    ExecResult::default()
}

/// Passes on `cmd`, which the registry doesn't have: to `on_unhandled` if the registry has one,
/// otherwise to `unhandled` if [`UnhandledCmd`] messages are registered.
fn run_unhandled(
    world: &mut World,
    caller: Entity,
    on_unhandled: Option<UnhandledSystem>,
    cmd: Cmd,
    unhandled: Option<&mut Vec<UnhandledCmd>>,
) -> ExecResult {
    if let Some(on_unhandled) = on_unhandled {
        world.run_system_with(on_unhandled, (caller, cmd)).unwrap_or_else(|_| {
            error!("Unhandled command handler was not registered in the world");
            ExecResult::default()
        })
    } else if let Some(unhandled) = unhandled {
        unhandled.push(UnhandledCmd { caller, cmd });
        ExecResult::default()
    } else {
        format!("Unrecognized command \"{}\"", cmd.0.name).into()
    }
}

/// The most aliases that one run of [`execute_sequence`] expands, so that an alias that runs itself
/// can't hang the game. Vanilla Quake has no limit.
const MAX_ALIAS_EXPANSIONS: u32 = 4096;

/// Runs the alias `name` by queueing the commands in its `body` ahead of anything else queued on
/// `caller`, like Quake's `Cbuf_InsertText`. The body is parsed each time it runs. Arguments to
/// the alias are ignored, as in Quake.
fn expand_alias(
    world: &mut World,
    caller: Entity,
    name: &str,
    body: &str,
    expansions: &mut u32,
) -> ExecResult {
    if *expansions >= MAX_ALIAS_EXPANSIONS {
        return format!(
            "Alias \"{name}\" not run: more than {MAX_ALIAS_EXPANSIONS} aliases in one frame"
        )
        .into();
    }
    *expansions += 1;

    let cmds = match crate::parse::commands(body) {
        Ok((rest, cmds)) if rest.trim().is_empty() => cmds,
        Ok((rest, _)) => {
            return format!("Couldn't parse alias \"{name}\" at \"{rest}\"").into();
        }
        Err(e) => return format!("Couldn't parse alias \"{name}\": {e}").into(),
    };

    let Some(mut pending) = world.get_mut::<PendingCommands>(caller) else {
        return ExecResult::default();
    };
    for cmd in cmds.into_iter().rev() {
        pending.push_front(cmd);
    }

    ExecResult::default()
}

pub(crate) fn update_cvars(mut commands: Commands, mut registries: Query<(Entity, &mut Registry)>) {
    for (entity, mut registry) in &mut registries {
        if registry.changed_cvars.is_empty() {
            continue;
        }

        for (sys, val) in registry.changed_cvars.drain() {
            commands.run_system_with(sys.0, (entity, val));
        }
    }
}
