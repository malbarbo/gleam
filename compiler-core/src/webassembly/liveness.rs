// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! Clears the reference locals after their last use.
//!
//! An engine without liveness analysis (like the baseline compiler of V8)
//! keeps alive everything a local of a running function references, even when
//! the local is not used anymore. A big value that dies young then survives
//! the collections that happen while the function runs.
//!
//! The analysis walks each sequence of instructions backwards, keeping the
//! locals that are read later (live). A `local.get` of a local that is not live
//! is its last use, and is followed by a `local.set` of null. A local that is
//! read only when a branch is taken, or only in one arm of an `if`, is also
//! cleared at the start of the other path. A local is cleared only when a call
//! that can allocate happens after its last use, as the frame is short lived
//! otherwise, and a collection starts only on an allocation. A local whose
//! value is referenced by a param (like the captures of a closure), moved to
//! another local, or replaced before such a call is not cleared, as that frees
//! nothing. A local that is set and not read later has no last use, so its value
//! is dropped and not stored.

use std::collections::{HashMap, HashSet};

use itertools::Itertools;

use walrus::ir::{
    BrIf, BrOnCast, BrOnCastFail, BrOnNonNull, BrOnNull, Call, Drop, Instr, InstrLocId, InstrSeqId,
    Local, LocalSet, LocalTee, RefAsNonNull, RefNull, ReturnCall, Visitor, dfs_in_order,
};
use walrus::{
    AbstractHeapType, CompositeType, FunctionId, HeapType, LocalFunction, LocalId, ModuleLocals,
    ModuleTypes, RefType, StorageType, ValType,
};

pub(super) fn clear_dead_locals(module: &mut walrus::Module) {
    let mut widened = HashSet::new();
    let facts: HashMap<FunctionId, Facts> = module
        .funcs
        .iter_local()
        .map(|(id, function)| (id, Facts::of(function)))
        .collect();
    // A call to a function that calls nothing and has no loops is short, so
    // it is not a reason to clear a local.
    let mut harmless_callees: HashSet<FunctionId> = facts
        .iter()
        .filter(|(_, facts)| facts.is_leaf())
        .map(|(id, _)| *id)
        .collect();
    // A call to a function that does not allocate cannot start a collection,
    // so it is not a reason to clear a local either.
    harmless_callees.extend(not_allocating(&facts));
    let locals = &module.locals;
    let types = &module.types;
    for (id, function) in module.funcs.iter_local_mut() {
        let facts = facts.get(&id).expect("the facts of a local function");
        // Gleam functions have no loops, so a single backward walk is enough.
        if facts.loops {
            continue;
        }
        let mut analysis = Analysis {
            locals,
            types,
            args: function.args.iter().copied().collect(),
            pinned: pinned(function, &facts.sets, locals, types),
            harmless_callees: &harmless_callees,
            labels: HashMap::new(),
            widened: HashSet::new(),
        };
        let entry = function.entry_block();
        let _ = analysis.seq(function, entry, State::default());
        // A non-nullable local that is cleared becomes nullable, and its reads
        // are asserted to be non-null.
        if !analysis.widened.is_empty() {
            assert_non_null(function, entry, &analysis.widened);
            widened.extend(analysis.widened);
        }
    }
    for id in widened {
        let local = module.locals.get_mut(id);
        let ValType::Ref(ty) = local.ty() else {
            unreachable!()
        };
        let name = local.name.take();
        *local = Local::new(
            id,
            ValType::Ref(RefType {
                nullable: true,
                ..ty
            }),
        );
        local.name = name;
    }
}

#[expect(
    clippy::wildcard_enum_match_arm,
    reason = "only a few of the instructions matter here"
)]
fn assert_non_null(function: &mut LocalFunction, seq: InstrSeqId, widened: &HashSet<LocalId>) {
    let instrs = std::mem::take(&mut function.block_mut(seq).instrs);
    let mut result = Vec::with_capacity(instrs.len());
    for (i, (instr, loc)) in instrs.iter().enumerate() {
        match instr {
            Instr::Block(b) => assert_non_null(function, b.seq, widened),
            Instr::IfElse(i) => {
                assert_non_null(function, i.consequent, widened);
                assert_non_null(function, i.alternative, widened);
            }
            _ => {}
        }
        let get = match instr {
            Instr::LocalGet(get) => widened.contains(&get.local),
            Instr::LocalTee(tee) => widened.contains(&tee.local),
            _ => false,
        };
        result.push((instr.clone(), *loc));
        if get && !accepts_null(instrs.get(i + 1..).unwrap_or_default()) {
            result.push((Instr::RefAsNonNull(RefAsNonNull {}), InstrLocId::default()));
        }
    }
    function.block_mut(seq).instrs = result;
}

/// Whether the next value consumed by `instrs` can be null. The value of a
/// cleared local is never null where it is read, so it needs to be asserted
/// only where its type matters.
fn accepts_null(instrs: &[(Instr, InstrLocId)]) -> bool {
    match instrs {
        // Skips the clearing of the local after its last use.
        [(Instr::RefNull(_), _), (Instr::LocalSet(_), _), rest @ ..] => accepts_null(rest),
        [(instr, _), ..] => matches!(
            instr,
            Instr::StructGet(_)
                | Instr::StructGetS(_)
                | Instr::StructGetU(_)
                | Instr::ArrayGet(_)
                | Instr::ArrayGetS(_)
                | Instr::ArrayGetU(_)
                | Instr::ArrayLen(_)
                | Instr::RefCast(_)
                | Instr::RefTest(_)
        ),
        [] => false,
    }
}

/// Whether a value of the heap type is always small. Clearing a local with
/// such a value frees only the value itself, as it references nothing.
#[expect(
    clippy::wildcard_enum_match_arm,
    reason = "only a few of the instructions matter here"
)]
fn is_small(types: &ModuleTypes, heap_type: HeapType) -> bool {
    let (id, subtypes) = match heap_type {
        HeapType::Abstract(
            AbstractHeapType::Func
            | AbstractHeapType::NoFunc
            | AbstractHeapType::I31
            | AbstractHeapType::None
            | AbstractHeapType::NoExtern
            | AbstractHeapType::NoExn,
        ) => return true,
        HeapType::Concrete(id) => (id, !types.get(id).is_final),
        HeapType::Exact(id) => (id, false),
        _ => return false,
    };
    match types.get(id).kind() {
        CompositeType::Function(_) => true,
        CompositeType::Array(_) => false,
        // A subtype can have more fields.
        CompositeType::Struct(struct_) => {
            !subtypes
                && struct_
                    .fields
                    .iter()
                    .all(|field| !matches!(field.element_type, StorageType::Val(ValType::Ref(_))))
        }
    }
}

/// The params that are not cleared and the locals set at the start of the
/// function with values they reference (like the environment and the
/// captures of a closure). Clearing them frees nothing.
#[expect(
    clippy::wildcard_enum_match_arm,
    reason = "only a few of the instructions matter here"
)]
fn pinned(
    function: &LocalFunction,
    sets: &HashMap<LocalId, usize>,
    locals: &ModuleLocals,
    types: &ModuleTypes,
) -> HashSet<LocalId> {
    let mut pinned: HashSet<LocalId> = function
        .args
        .iter()
        .copied()
        .filter(|arg| {
            !sets.contains_key(arg)
                && matches!(locals.get(*arg).ty(), ValType::Ref(ty) if !ty.nullable)
        })
        .collect();
    // Whether each value on the stack is referenced by a pinned local.
    let mut stack = vec![];
    for (instr, _) in &function.block(function.entry_block()).instrs {
        match instr {
            Instr::LocalGet(get) => stack.push(pinned.contains(&get.local)),
            Instr::RefCast(_) => {}
            Instr::StructGet(get) => {
                let mutable = match types.get(get.ty).kind() {
                    CompositeType::Struct(struct_) => struct_
                        .fields
                        .get(get.field as usize)
                        .is_none_or(|field| field.mutable),
                    _ => true,
                };
                let value = stack.pop().unwrap_or_default();
                stack.push(value && !mutable);
            }
            Instr::LocalSet(set) => {
                if stack.pop().unwrap_or_default() && sets.get(&set.local) == Some(&1) {
                    let _ = pinned.insert(set.local);
                }
            }
            _ => break,
        }
    }
    pinned
}

/// What the instructions of a function do, in all of its sequences.
#[derive(Default)]
struct Facts {
    /// The known functions it calls.
    callees: Vec<FunctionId>,
    /// Whether it calls a function that is not known.
    unknown_call: bool,
    allocates: bool,
    /// Whether it has a loop, or a `try`, that the analysis does not walk.
    loops: bool,
    /// The number of `local.set` and `local.tee` of each local.
    sets: HashMap<LocalId, usize>,
}

impl Facts {
    fn of(function: &LocalFunction) -> Self {
        let mut facts = Facts::default();
        dfs_in_order(&mut facts, function, function.entry_block());
        facts
    }

    fn is_leaf(&self) -> bool {
        !self.loops && !self.unknown_call && self.callees.is_empty()
    }
}

impl<'instr> Visitor<'instr> for Facts {
    #[expect(
        clippy::wildcard_enum_match_arm,
        reason = "only a few of the instructions matter here"
    )]
    fn visit_instr(&mut self, instr: &'instr Instr, _: &'instr InstrLocId) {
        match instr {
            Instr::Call(Call { func }) | Instr::ReturnCall(ReturnCall { func }) => {
                self.callees.push(*func)
            }
            Instr::CallRef(_)
            | Instr::CallIndirect(_)
            | Instr::ReturnCallRef(_)
            | Instr::ReturnCallIndirect(_) => self.unknown_call = true,
            Instr::StructNew(_)
            | Instr::StructNewDefault(_)
            | Instr::ArrayNew(_)
            | Instr::ArrayNewDefault(_)
            | Instr::ArrayNewFixed(_)
            | Instr::ArrayNewData(_)
            | Instr::ArrayNewElem(_)
            | Instr::AnyConvertExtern(_)
            | Instr::ExternConvertAny(_)
            | Instr::MemoryGrow(_)
            | Instr::TableGrow(_) => self.allocates = true,
            Instr::Loop(_) => self.loops = true,
            // An exception can allocate.
            Instr::Try(_) | Instr::TryTable(_) => {
                self.loops = true;
                self.allocates = true;
            }
            Instr::LocalSet(LocalSet { local }) | Instr::LocalTee(LocalTee { local }) => {
                *self.sets.entry(*local).or_default() += 1
            }
            _ => {}
        }
    }
}

/// The functions that do not allocate, and call only functions that do not
/// allocate.
fn not_allocating(facts: &HashMap<FunctionId, Facts>) -> HashSet<FunctionId> {
    let mut found: HashSet<FunctionId> = facts
        .iter()
        .filter(|(_, facts)| !facts.allocates && !facts.unknown_call)
        .map(|(id, _)| *id)
        .collect();
    // Removes the functions that call one that allocates until none is left.
    loop {
        let allocating = found
            .iter()
            .filter(|id| facts[id].callees.iter().any(|call| !found.contains(call)))
            .copied()
            .collect_vec();
        if allocating.is_empty() {
            return found;
        }
        for id in allocating {
            let _ = found.remove(&id);
        }
    }
}

/// What is known about the execution after a point.
#[derive(Clone, Default)]
struct State {
    /// The locals that are read.
    live: HashSet<LocalId>,
    /// Whether a call can happen before the function returns.
    call: bool,
    /// The locals that are set before a call can happen, which replaces their
    /// values in time.
    set: HashSet<LocalId>,
}

impl State {
    fn union(mut self, other: &State) -> State {
        self.live.extend(other.live.iter().copied());
        self.call |= other.call;
        self.set.retain(|local| other.set.contains(local));
        self
    }

    fn calls(&mut self) {
        self.call = true;
        self.set.clear();
    }
}

struct Analysis<'a> {
    locals: &'a ModuleLocals,
    types: &'a ModuleTypes,
    args: HashSet<LocalId>,
    /// The locals that are not cleared.
    pinned: HashSet<LocalId>,
    /// The functions whose call is not a reason to clear a local.
    harmless_callees: &'a HashSet<FunctionId>,
    /// The state after a branch to each label.
    labels: HashMap<InstrSeqId, State>,
    /// The non-nullable locals that are cleared.
    widened: HashSet<LocalId>,
}

/// The type of `local`, when it can be cleared.
impl Analysis<'_> {
    /// The type of `local`, when it can be cleared.
    #[expect(
        clippy::wildcard_enum_match_arm,
        reason = "only a few of the instructions matter here"
    )]
    fn clearable(&self, local: LocalId) -> Option<RefType> {
        match self.locals.get(local).ty() {
            // The type of a parameter is in the signature, so only a nullable
            // one can be cleared.
            ValType::Ref(ty)
                if (ty.nullable || !self.args.contains(&local))
                    && !self.pinned.contains(&local)
                    && !is_small(self.types, ty.heap_type) =>
            {
                Some(ty)
            }
            _ => None,
        }
    }

    /// The instructions that clear the `dead` locals, when a call can happen
    /// in `state`.
    fn clear(&mut self, state: &State, mut dead: Vec<LocalId>) -> Vec<(Instr, InstrLocId)> {
        if !state.call {
            return vec![];
        }
        // Sorted to generate the same code every time.
        dead.sort();
        let mut instrs = vec![];
        for local in dead.into_iter().filter(|local| !state.set.contains(local)) {
            if let Some(ty) = self.clearable(local) {
                if !ty.nullable {
                    let _ = self.widened.insert(local);
                }
                let ty = RefType {
                    nullable: true,
                    ..ty
                };
                instrs.push((Instr::RefNull(RefNull { ty }), InstrLocId::default()));
                instrs.push((Instr::LocalSet(LocalSet { local }), InstrLocId::default()));
            }
        }
        instrs
    }

    fn label(&self, id: InstrSeqId) -> &State {
        self.labels
            .get(&id)
            .expect("branch to an enclosing sequence")
    }

    /// Walks the sequence `id` backwards from the `after` state and returns
    /// the state at its start.
    #[expect(
        clippy::wildcard_enum_match_arm,
        reason = "only a few of the instructions matter here"
    )]
    fn seq(&mut self, function: &mut LocalFunction, id: InstrSeqId, after: State) -> State {
        let _ = self.labels.insert(id, after.clone());
        let instrs = std::mem::take(&mut function.block_mut(id).instrs);
        let mut result = Vec::with_capacity(instrs.len());
        let mut state = after;
        for (instr, loc) in instrs.into_iter().rev() {
            match &instr {
                Instr::LocalGet(get) => {
                    // A value moved to another local is cleared with it.
                    let moved = matches!(
                        result.last(),
                        Some((Instr::LocalSet(_) | Instr::LocalTee(_), _))
                    );
                    if !state.live.contains(&get.local) && !moved {
                        result.extend(self.clear(&state, vec![get.local]).into_iter().rev());
                    }
                    let _ = state.live.insert(get.local);
                }
                // A value that nothing reads is not stored.
                Instr::LocalSet(LocalSet { local }) if !state.live.contains(local) => {
                    result.push((Instr::Drop(Drop {}), loc));
                    continue;
                }
                Instr::LocalTee(LocalTee { local }) if !state.live.contains(local) => continue,
                Instr::LocalSet(LocalSet { local }) | Instr::LocalTee(LocalTee { local }) => {
                    let _ = state.live.remove(local);
                    let _ = state.set.insert(*local);
                }
                Instr::Call(call) if !self.harmless_callees.contains(&call.func) => state.calls(),
                Instr::CallRef(_) | Instr::CallIndirect(_) => state.calls(),
                Instr::Return(_)
                | Instr::ReturnCall(_)
                | Instr::ReturnCallRef(_)
                | Instr::ReturnCallIndirect(_)
                | Instr::Unreachable(_)
                | Instr::Throw(_)
                | Instr::ThrowRef(_) => state = State::default(),
                Instr::Br(br) => state = self.label(br.block).clone(),
                Instr::BrIf(BrIf { block })
                | Instr::BrOnNull(BrOnNull { block })
                | Instr::BrOnNonNull(BrOnNonNull { block })
                | Instr::BrOnCast(BrOnCast { block, .. })
                | Instr::BrOnCastFail(BrOnCastFail { block, .. }) => {
                    // The locals read only after the branch is taken are dead
                    // when it is not.
                    let dead = self.label(*block).live.difference(&state.live);
                    let dead = dead.copied().collect();
                    result.extend(self.clear(&state, dead).into_iter().rev());
                    state = state.union(self.label(*block))
                }
                Instr::BrTable(br) => {
                    state = br
                        .blocks
                        .iter()
                        .fold(self.label(br.default).clone(), |s, b| {
                            s.union(self.label(*b))
                        })
                }
                Instr::Block(block) => state = self.seq(function, block.seq, state),
                Instr::IfElse(if_else) => {
                    let consequent = self.seq(function, if_else.consequent, state.clone());
                    let alternative = self.seq(function, if_else.alternative, state);
                    // The locals read only in one arm are dead in the other.
                    for (seq, arm, other) in [
                        (if_else.consequent, &consequent, &alternative),
                        (if_else.alternative, &alternative, &consequent),
                    ] {
                        let dead = other.live.difference(&arm.live).copied().collect();
                        let clear = self.clear(arm, dead);
                        let _ = function.block_mut(seq).instrs.splice(0..0, clear);
                    }
                    state = consequent.union(&alternative);
                }
                _ => {}
            }
            result.push((instr, loc));
        }
        result.reverse();
        function.block_mut(id).instrs = result;
        state
    }
}
