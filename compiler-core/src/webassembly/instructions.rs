// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The builder of the functions: `Instructions` adds to the one of walrus what
//! depends on how the values are represented and on the function that is being
//! generated.

use super::*;

pub(super) struct Function {
    fb: FunctionBuilder,
    params: Vec<LocalId>,
    /// The depth of the calls, when the function counts itself in it, see
    /// `stack`.
    stack_depth: Option<GlobalId>,
    /// The lines of the calls, when the function records them, see `lines`.
    lines: Option<Rc<lines::CallLines>>,
}

impl Function {
    pub(super) fn new(
        generator: &mut Generator<'_>,
        name: &str,
        params: &[LocalId],
        results: &[ValType],
    ) -> Function {
        let param_tys: Vec<ValType> = params
            .iter()
            .map(|&id| generator.wasm_module.locals.get(id).ty())
            .collect();
        let mut fb = FunctionBuilder::new(&mut generator.wasm_module.types, &param_tys, results);
        let _ = fb.name(name.to_string());
        Function {
            fb,
            params: params.to_vec(),
            stack_depth: None,
            lines: None,
        }
    }

    /// Makes each tail call of the function take it out of the depth of the
    /// calls `stack_depth`, see `stack`.
    pub(super) fn count_stack_depth(&mut self, stack_depth: GlobalId) {
        self.stack_depth = Some(stack_depth);
    }

    /// Makes the function record the lines of its calls, when the module
    /// records them, see `lines`. A function that the compiler writes, such
    /// as an equality, has no lines.
    pub(super) fn record_call_lines(&mut self, generator: &Generator<'_>) {
        self.lines = generator.call_lines();
    }

    pub(super) fn extend_instructions<'a>(
        &'a mut self,
        generator: &Generator<'_>,
    ) -> Instructions<'a, 'a> {
        Instructions {
            base: generator.base,
            memory: generator.linker.memory(),
            calls: Calls {
                stack_depth: self.stack_depth,
                lines: self.lines.clone(),
            },
            seq: SeqRef::Owned(self.fb.func_body()),
        }
    }

    pub(super) fn finish(self, generator: &mut Generator<'_>) -> FunctionId {
        self.fb
            .finish(self.params, &mut generator.wasm_module.funcs)
    }
}

pub(super) struct Instructions<'a, 'b> {
    pub(super) base: BaseTypes,
    /// The memory of builtins-wasm.
    pub(super) memory: MemoryId,
    calls: Calls,
    pub(super) seq: SeqRef<'a, 'b>,
}

/// What a function records of its calls.
#[derive(Clone)]
struct Calls {
    /// The depth of the calls, which a tail call decrements, see `stack`.
    stack_depth: Option<GlobalId>,
    /// The lines of the calls, when the function records them, see `lines`.
    lines: Option<Rc<lines::CallLines>>,
}

/// The wasm types of the values of the base types, fixed before the functions
/// of the module are generated.
#[derive(Clone, Copy)]
pub(super) struct BaseTypes {
    /// The machine `Int`, see `ints`.
    pub(super) int: MachineInt,
    /// The `Int` of the program.
    pub(super) program_int: ProgramInt,
    pub(super) float: WasmFloat,
    pub(super) bytes: BytesType,
    /// The bytes of bit arrays.
    pub(super) words: WordsType,
    pub(super) string: StringType,
    /// The `Cell` of the runtime, `(struct (field (mut i64)))`: an `Int`
    /// that can be changed.
    pub(super) cell: TypeId,
    /// The digits of an `Int` of any size, `(array (mut i32))`.
    pub(super) digits: TypeId,
}

/// The only field of `BaseTypes::cell`.
pub(super) const CELL_VALUE: u32 = 0;

pub(super) enum SeqRef<'a, 'b> {
    Owned(InstrSeqBuilder<'b>),
    Borrowed(&'a mut InstrSeqBuilder<'b>),
}

impl<'a, 'b> SeqRef<'a, 'b> {
    pub(super) fn as_mut(&mut self) -> &mut InstrSeqBuilder<'b> {
        match self {
            SeqRef::Owned(s) => s,
            SeqRef::Borrowed(s) => s,
        }
    }
}

macro_rules! delegate {
    ($($name:ident ( $( $arg:ident : $typ:ty ),* ) ),+ $(,)? ) => {
        $(
            pub(super) fn $name(&mut self $(, $arg: $typ )* ) -> &mut Self {
                let _ = self.seq.as_mut().$name($( $arg, )*);
                self
            }
        )+
    };
}

macro_rules! binop {
    ($name:ident, $op:ident) => {
        pub(super) fn $name(&mut self) -> &mut Self {
            let _ = self.seq.as_mut().binop(BinaryOp::$op);
            self
        }
    };
}

macro_rules! unop {
    ($name:ident, $op:ident) => {
        pub(super) fn $name(&mut self) -> &mut Self {
            let _ = self.seq.as_mut().unop(UnaryOp::$op);
            self
        }
    };
}

impl<'a, 'b> Instructions<'a, 'b> {
    pub(super) fn id(&self) -> InstrSeqId {
        match &self.seq {
            SeqRef::Owned(s) => s.id(),
            SeqRef::Borrowed(s) => s.id(),
        }
    }

    /// The same instructions, where an `Int` has the width `int`.
    pub(super) fn with_int(&mut self, int: MachineInt) -> Instructions<'_, 'b> {
        Instructions {
            base: BaseTypes { int, ..self.base },
            memory: self.memory,
            calls: self.calls.clone(),
            seq: SeqRef::Borrowed(self.seq.as_mut()),
        }
    }

    /// The same instructions, where a `Float` has the width `float`.
    pub(super) fn with_float(&mut self, float: WasmFloat) -> Instructions<'_, 'b> {
        Instructions {
            base: BaseTypes { float, ..self.base },
            memory: self.memory,
            calls: self.calls.clone(),
            seq: SeqRef::Borrowed(self.seq.as_mut()),
        }
    }

    /// A tail call, which leaves the function, so it decrements the depth of
    /// the calls first, and the function called counts itself.
    pub(super) fn return_call(&mut self, function: FunctionId) -> &mut Self {
        let _ = self.leave_stack_depth().seq.as_mut().return_call(function);
        self
    }

    pub(super) fn return_call_ref(&mut self, type_id: TypeId) -> &mut Self {
        let _ = self
            .leave_stack_depth()
            .seq
            .as_mut()
            .return_call_ref(type_id);
        self
    }

    /// Decrements the depth of the calls, when the function counts itself in
    /// it.
    pub(super) fn leave_stack_depth(&mut self) -> &mut Self {
        if let Some(depth) = self.calls.stack_depth {
            let _ = self
                .global_get(depth)
                .i32_const(1)
                .i32_sub()
                .global_set(depth);
        }
        self
    }

    pub(super) fn call(&mut self, function: FunctionId) -> &mut Self {
        let _ = self.seq.as_mut().call(function);
        self.record_call_line()
    }

    pub(super) fn call_ref(&mut self, type_id: TypeId) -> &mut Self {
        let _ = self.seq.as_mut().call_ref(type_id);
        self.record_call_line()
    }

    /// Gives the call that was just added its line, see `lines`.
    fn record_call_line(&mut self) -> &mut Self {
        if let Some(id) = self.calls.lines.as_ref().and_then(|lines| lines.call())
            && let Some(last) = self.seq.as_mut().instrs_mut().last_mut()
        {
            last.1 = id;
        }
        self
    }

    /// Calls `function`, a conversion that is not needed when there is none.
    pub(super) fn call_optional(&mut self, function: Option<FunctionId>) -> &mut Self {
        match function {
            Some(function) => self.call(function),
            None => self,
        }
    }

    /// Calls `function`, as a tail call when `tail`.
    pub(super) fn call_maybe_tail(&mut self, function: FunctionId, tail: bool) -> &mut Self {
        if tail {
            self.return_call(function)
        } else {
            self.call(function)
        }
    }

    /// Calls the function reference with type `type_id`, as a tail call
    /// when `tail`.
    pub(super) fn call_ref_maybe_tail(&mut self, type_id: TypeId, tail: bool) -> &mut Self {
        if tail {
            self.return_call_ref(type_id)
        } else {
            self.call_ref(type_id)
        }
    }

    pub(super) fn ref_cast_non_null(&mut self, ht: HeapType) -> &mut Self {
        let _ = self.seq.as_mut().ref_cast(false, ht);
        self
    }

    pub(super) fn ref_cast(&mut self, nullable: bool, ht: HeapType) -> &mut Self {
        let _ = self.seq.as_mut().ref_cast(nullable, ht);
        self
    }

    /// `[eqref] -> [eqref]`: branches to `block` with the value of the heap type
    /// `to`, if it is one.
    pub(super) fn br_on_cast(&mut self, block: InstrSeqId, to: HeapType) -> &mut Self {
        let _ = self.seq.as_mut().instr(walrus::ir::BrOnCast {
            block,
            from_nullable: false,
            from_heap_type: HeapType::Abstract(walrus::AbstractHeapType::Eq),
            to_nullable: false,
            to_heap_type: to,
        });
        self
    }

    pub(super) fn ref_test(&mut self, nullable: bool, ht: HeapType) -> &mut Self {
        let _ = self.seq.as_mut().ref_test(nullable, ht);
        self
    }

    pub(super) fn extern_convert_any(&mut self) -> &mut Self {
        let _ = self.seq.as_mut().instr(walrus::ir::ExternConvertAny {});
        self
    }

    pub(super) fn any_convert_extern(&mut self) -> &mut Self {
        let _ = self.seq.as_mut().instr(walrus::ir::AnyConvertExtern {});
        self
    }

    fn load(&mut self, kind: LoadKind, arg: MemArg) -> &mut Self {
        let _ = self.seq.as_mut().load(self.memory, kind, arg);
        self
    }

    fn store(&mut self, kind: StoreKind, arg: MemArg) -> &mut Self {
        let _ = self.seq.as_mut().store(self.memory, kind, arg);
        self
    }

    pub(super) fn i32_load(&mut self, arg: MemArg) -> &mut Self {
        self.load(LoadKind::I32 { atomic: false }, arg)
    }

    pub(super) fn i32_load8_u(&mut self, arg: MemArg) -> &mut Self {
        self.load(
            LoadKind::I32_8 {
                kind: ExtendedLoad::ZeroExtend,
            },
            arg,
        )
    }

    pub(super) fn i64_load(&mut self, arg: MemArg) -> &mut Self {
        self.load(LoadKind::I64 { atomic: false }, arg)
    }

    pub(super) fn f64_load(&mut self, arg: MemArg) -> &mut Self {
        self.load(LoadKind::F64, arg)
    }

    pub(super) fn i32_store(&mut self, arg: MemArg) -> &mut Self {
        self.store(StoreKind::I32 { atomic: false }, arg)
    }

    pub(super) fn i32_store8(&mut self, arg: MemArg) -> &mut Self {
        self.store(StoreKind::I32_8 { atomic: false }, arg)
    }

    pub(super) fn i64_store(&mut self, arg: MemArg) -> &mut Self {
        self.store(StoreKind::I64 { atomic: false }, arg)
    }

    /// Runs `then`, which leaves nothing on the stack, when the condition on
    /// it is true.
    pub(super) fn if_(&mut self, then: impl FnOnce(&mut Instructions<'_, '_>)) -> &mut Self {
        self.if_else(InstrSeqType::Simple(None), then, |_| {})
    }

    pub(super) fn if_else(
        &mut self,
        ty: impl Into<InstrSeqType>,
        then: impl FnOnce(&mut Instructions<'_, '_>),
        else_: impl FnOnce(&mut Instructions<'_, '_>),
    ) -> &mut Self {
        let _ = self.seq.as_mut().if_else(
            ty,
            |seq| sub_seq(self.base, self.memory, &self.calls, seq, then),
            |seq| sub_seq(self.base, self.memory, &self.calls, seq, else_),
        );
        self
    }

    pub(super) fn block_(
        &mut self,
        ty: impl Into<InstrSeqType>,
        make_block: impl FnOnce(&mut Instructions<'_, '_>),
    ) -> &mut Self {
        let _ = self.seq.as_mut().block(ty, |seq| {
            sub_seq(self.base, self.memory, &self.calls, seq, make_block)
        });
        self
    }

    /// A `try_table` of type `ty` with `catches` around the code of
    /// `make_body`.
    pub(super) fn try_table(
        &mut self,
        ty: impl Into<InstrSeqType>,
        catches: Vec<walrus::ir::TryTableCatch>,
        make_body: impl FnOnce(&mut Instructions<'_, '_>),
    ) -> &mut Self {
        let seq = self.seq.as_mut();
        let mut body = seq.dangling_instr_seq(ty);
        sub_seq(self.base, self.memory, &self.calls, &mut body, make_body);
        let body = body.id();
        let _ = seq.instr(walrus::ir::TryTable { seq: body, catches });
        self
    }

    pub(super) fn loop_(
        &mut self,
        ty: impl Into<InstrSeqType>,
        make_loop: impl FnOnce(&mut Instructions<'_, '_>),
    ) -> &mut Self {
        let _ = self.seq.as_mut().loop_(ty, |seq| {
            sub_seq(self.base, self.memory, &self.calls, seq, make_loop)
        });
        self
    }

    /// Runs `body` until `done` pushes true, see the function `loop_until`.
    pub(super) fn loop_until(
        &mut self,
        done: impl FnOnce(&mut Instructions<'_, '_>),
        body: impl FnOnce(&mut Instructions<'_, '_>),
    ) -> &mut Self {
        loop_until(
            self.seq.as_mut(),
            |seq| sub_seq(self.base, self.memory, &self.calls, seq, done),
            |seq| sub_seq(self.base, self.memory, &self.calls, seq, body),
        );
        self
    }

    /// Runs `body` for each number from the one in `i`, which it increments,
    /// to the one before `limit`, unsigned.
    pub(super) fn for_index(
        &mut self,
        i: LocalId,
        limit: LocalId,
        body: impl FnOnce(&mut Instructions<'_, '_>),
    ) -> &mut Self {
        self.loop_until(
            |done| {
                let _ = done.local_get(i).local_get(limit).i32_ge_u();
            },
            |loop_s| {
                body(loop_s);
                let _ = loop_s.i32_inc(i);
            },
        )
    }
}

/// Runs `body` until `done`, which runs before it each time, pushes true. Both
/// are in the sequence of the loop, so a branch to the `id` of `body` goes to
/// the next iteration.
pub(super) fn loop_until(
    seq: &mut InstrSeqBuilder<'_>,
    done: impl FnOnce(&mut InstrSeqBuilder<'_>),
    body: impl FnOnce(&mut InstrSeqBuilder<'_>),
) {
    let _ = seq.block(InstrSeqType::Simple(None), |block_s| {
        let block_id = block_s.id();
        let _ = block_s.loop_(InstrSeqType::Simple(None), |loop_s| {
            let loop_id = loop_s.id();
            done(loop_s);
            let _ = loop_s.br_if(block_id);
            body(loop_s);
            let _ = loop_s.br(loop_id);
        });
    });
}

fn sub_seq(
    base: BaseTypes,
    memory: MemoryId,
    calls: &Calls,
    seq: &mut InstrSeqBuilder<'_>,
    f: impl FnOnce(&mut Instructions<'_, '_>),
) {
    let mut s = Instructions {
        base,
        memory,
        calls: calls.clone(),
        seq: SeqRef::Borrowed(seq),
    };
    f(&mut s);
}

impl<'a, 'b> Instructions<'a, 'b> {
    /// The walrus builder, for code shared with the functions that are built
    /// with it directly.
    pub(super) fn builder(&mut self) -> &mut InstrSeqBuilder<'b> {
        self.seq.as_mut()
    }

    pub(super) fn i32_inc(&mut self, local: LocalId) -> &mut Self {
        self.local_get(local)
            .i32_const(1)
            .i32_add()
            .local_set(local)
    }

    /// Adds the number on the stack to `local`.
    pub(super) fn advance(&mut self, local: LocalId) -> &mut Self {
        self.local_get(local).i32_add().local_set(local)
    }

    pub(super) fn global_as_non_null(&mut self, global: GlobalId) -> &mut Self {
        self.global_get(global).ref_as_non_null()
    }

    pub(super) fn bool_const(&mut self, value: bool) -> &mut Self {
        self.i32_const(value as _)
    }

    pub(super) fn nil_const(&mut self) -> &mut Self {
        self.i32_const(0)
    }

    pub(super) fn bool_not(&mut self) -> &mut Self {
        self.i32_eqz()
    }

    /// Returns `value` from the function when the `Bool` on the stack is true.
    pub(super) fn return_if(&mut self, value: bool) -> &mut Self {
        self.if_(|then| {
            let _ = then.bool_const(value).return_();
        })
    }
}

impl<'a, 'b> Instructions<'a, 'b> {
    pub(super) fn constant(
        &mut self,
        generator: &mut Generator<'_>,
        scope: &Scope,
        const_: &TypedConstant,
    ) -> &mut Self {
        generator.push_constant(self, scope, const_);
        self
    }

    pub(super) fn constants<'c>(
        &mut self,
        generator: &mut Generator<'_>,
        scope: &Scope,
        consts: impl IntoIterator<Item = &'c TypedConstant>,
    ) -> &mut Self {
        for const_ in consts {
            generator.push_constant(self, scope, const_);
        }
        self
    }

    pub(super) fn expression(
        &mut self,
        generator: &mut Generator<'_>,
        scope: &Scope,
        expression: &TypedExpr,
    ) -> &mut Self {
        generator.push_expression(self, scope, expression, false);
        self
    }

    /// Like [`Self::expression`], but `expression` keeps the position of the
    /// expression that contains it, which is a tail position when `tail` is
    /// true.
    pub(super) fn tail_expression(
        &mut self,
        generator: &mut Generator<'_>,
        scope: &Scope,
        expression: &TypedExpr,
        tail: bool,
    ) -> &mut Self {
        generator.push_expression(self, scope, expression, tail);
        self
    }

    pub(super) fn expressions<'c>(
        &mut self,
        generator: &mut Generator<'_>,
        scope: &Scope,
        expressions: impl IntoIterator<Item = &'c TypedExpr>,
    ) -> &mut Self {
        for expression in expressions {
            generator.push_expression(self, scope, expression, false);
        }
        self
    }

    pub(super) fn pattern(
        &mut self,
        generator: &mut Generator<'_>,
        match_: &mut Match,
        pattern: &TypedPattern,
    ) -> &mut Self {
        generator.match_pattern(self, match_, pattern);
        self
    }

    /// The target of the failure of a pattern that never fails. No branch can
    /// reach it, so one to it, from a check that `pattern_can_fail` does not
    /// know, stops the compiler when it writes the module.
    pub(super) fn no_fail_target(&mut self) -> InstrSeqId {
        self.seq.as_mut().dangling_instr_seq(None).id()
    }

    pub(super) fn patterns<'c>(
        &mut self,
        generator: &mut Generator<'_>,
        match_: &mut Match,
        fields: Fields<'_>,
        elements: impl IntoIterator<Item = &'c Pattern<Arc<Type>>>,
    ) -> &mut Self {
        generator.match_patterns(self, match_, fields, elements);
        self
    }

    pub(super) fn clause_guard(
        &mut self,
        generator: &mut Generator<'_>,
        scope: &Scope,
        guard: &TypedClauseGuard,
    ) -> &mut Self {
        generator.push_clause_guard(self, scope, guard);
        self
    }

    pub(super) fn ref_null(&mut self, ty: HeapType) -> &mut Self {
        let _ = self.seq.as_mut().ref_null(RefType {
            nullable: true,
            heap_type: ty,
        });
        self
    }

    /// Replaces the struct of type `type_id` on the stack by its field
    /// `field`, or by `0` when the field is of a unit type and not stored
    /// (see `Generator::is_unit`).
    pub(super) fn field_get(&mut self, type_id: TypeId, field: Option<u32>) -> &mut Self {
        match field {
            Some(field) => self.struct_get(type_id, field),
            None => self.drop().i32_const(0),
        }
    }

    /// Like `field_get`, for a struct of type `type_id` referenced by a
    /// supertype.
    pub(super) fn variant_field_get(&mut self, type_id: TypeId, field: Option<u32>) -> &mut Self {
        match field {
            Some(field) => self
                .ref_cast_non_null(HeapType::Concrete(type_id))
                .struct_get(type_id, field),
            None => self.drop().i32_const(0),
        }
    }

    delegate! {
        local_set(index: LocalId),
        local_get(index: LocalId),
        local_tee(index: LocalId),
        global_set(global: GlobalId),
        global_get(global: GlobalId),
        struct_new(struct_type_id: TypeId),
        struct_get(struct_type_id: TypeId, field_index: u32),
        struct_set(struct_type_id: TypeId, field_index: u32),
        ref_func(function: FunctionId),
        ref_is_null(),
        ref_as_non_null(),
        ref_eq(),
        array_new(type_id: TypeId),
        array_new_default(type_id: TypeId),
        array_new_fixed(type_id: TypeId, len: u32),
        array_get(type_id: TypeId),
        array_new_data(type_id: TypeId, data_segment: DataId),
        array_len(),
        array_get_u(type_id: TypeId),
        array_set(type_id: TypeId),
        array_copy(array_type_id_dst: TypeId, array_type_id_src: TypeId),
        return_(),
        drop(),
        select(ty: Option<ValType>),
        unreachable(),
        br(l: InstrSeqId),
        br_if(l: InstrSeqId),
        br_on_non_null(block: InstrSeqId),
        i32_const(x: i32),
        i64_const(x: i64),
        f32_const(x: f32),
        f64_const(x: f64),
        throw(tag: walrus::TagId),
        throw_ref(),
    }

    binop!(i32_eq, I32Eq);
    binop!(f32_add, F32Add);
    binop!(f64_add, F64Add);
    binop!(i32_ne, I32Ne);
    binop!(i32_lt_u, I32LtU);
    binop!(i32_le_u, I32LeU);
    binop!(i32_ge_s, I32GeS);
    binop!(i32_lt_s, I32LtS);
    binop!(i32_gt_s, I32GtS);
    binop!(i32_ge_u, I32GeU);
    binop!(i32_add, I32Add);
    binop!(i32_sub, I32Sub);
    binop!(i32_mul, I32Mul);
    binop!(i32_and, I32And);
    binop!(i32_or, I32Or);
    binop!(i32_shl, I32Shl);
    binop!(i32_shr_s, I32ShrS);
    binop!(i32_shr_u, I32ShrU);
    binop!(i32_xor, I32Xor);
    binop!(i64_ne, I64Ne);
    binop!(i64_add, I64Add);
    binop!(i64_sub, I64Sub);
    binop!(i64_mul, I64Mul);
    binop!(i64_eq, I64Eq);
    binop!(i64_lt_s, I64LtS);
    binop!(i64_xor, I64Xor);
    binop!(i64_le_s, I64LeS);
    binop!(i64_shr_s, I64ShrS);
    binop!(i64_shr_u, I64ShrU);
    binop!(i64_shl, I64Shl);
    binop!(i64_and, I64And);
    binop!(i64_or, I64Or);

    unop!(i32_eqz, I32Eqz);
    unop!(i64_eqz, I64Eqz);
    unop!(i64_extend_i32_s, I64ExtendSI32);
    unop!(i32_wrap_i64, I32WrapI64);
    unop!(i64_extend_i32_u, I64ExtendUI32);
    unop!(f64_reinterpret_i64, F64ReinterpretI64);
    unop!(f32_reinterpret_i32, F32ReinterpretI32);
}
