// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The failures of `panic`, `todo`, `let assert` and `assert`, and of the
//! overflows, which call `_panic` with what failed, where it is, and the
//! message that the program gave, if any.
//!
//! `_panic` makes a `Failure` of the runtime (`runtime/failure.gleam`) when
//! something reads the values that explain the failure:
//!
//! - In a program that runs in a JavaScript host, one that calls a function
//!   of it or that has its strings, it throws the `Error` of the JavaScript
//!   target, which the host can catch, like on JavaScript.
//! - With `failure = "exception"`, it throws an exception of the tag of a
//!   failure, whose value is the `Failure`. `failure_catch` catches it, in any
//!   host, and `_start` calls `_panic_exit` with one that nothing caught,
//!   which throws the `Error`, or prints the failure and exits.
//!
//! Otherwise `_panic` takes only what it prints before it exits: the kind of
//! what failed, the file, the line and the message.

use super::*;
use host::{Direction, GLEAM_JS};

/// What failed, with the values that the `Cause` of the runtime has.
pub(super) enum Failure<'e> {
    Panic,
    Todo,
    LetAssert {
        value: LocalId,
        type_: Arc<Type>,
        subject: &'e TypedExpr,
        pattern: SrcSpan,
    },
    Assert {
        value: &'e TypedExpr,
        kind: AssertKind<'e>,
    },
    /// An `Int` operation whose result does not fit, see `overflow`.
    IntOverflow,
    /// A call past the limit of the depth of the calls, see `stack`.
    StackOverflow,
}

impl Failure<'_> {
    /// The variant of `Cause` in the runtime, and the function of the runtime
    /// that gives its `Kind`.
    fn names(&self) -> (&'static str, &'static str) {
        match self {
            Failure::Panic => ("Panic", "kind_panic"),
            Failure::Todo => ("Todo", "kind_todo"),
            Failure::LetAssert { .. } => ("LetAssert", "kind_let_assert"),
            Failure::Assert { .. } => ("Assert", "kind_assert"),
            Failure::IntOverflow => ("IntOverflow", "kind_int_overflow"),
            Failure::StackOverflow => ("StackOverflow", "kind_stack_overflow"),
        }
    }
}

/// The asserted expression of an `assert`.
pub(super) enum AssertKind<'e> {
    BinaryOperator {
        operator: &'static str,
        left: Asserted<'e>,
        right: Asserted<'e>,
    },
    FunctionCall(Vec<Asserted<'e>>),
    Expression(Asserted<'e>),
}

/// An operand of an asserted expression, with its value.
pub(super) struct Asserted<'e> {
    pub(super) expression: &'e TypedExpr,
    pub(super) value: AssertedValue,
}

pub(super) enum AssertedValue {
    /// Stored in a local.
    Local(LocalId),
    /// A variable, read again.
    Var,
    Bool(bool),
    Unevaluated,
}

/// The module of the runtime with the type of a failure.
const FAILURE_MODULE: &str = "builtins/failure";

const PANIC: &str = "_panic";

const PANIC_EXIT: &str = "_panic_exit";

/// `failure_catch(run)`, which calls `run` and gives its result, or the
/// `Failure` that it raised.
pub(super) const FAILURE_CATCH: &str = "failure_catch";

/// `stack_overflow_try(run)`, which calls `run` through the host import
/// `env.wasm_try` and gives its result, or `Error(Nil)` when the host caught a
/// stack overflow in `run`. A trap ends the code it hits, and only the host
/// can catch it, so the import calls `run` and returns 1 when a stack overflow
/// ended it.
pub(super) const STACK_OVERFLOW_TRY: &str = "stack_overflow_try";

/// The type of the error of `function`, when its type is
/// `fn(fn() -> a) -> Result(a, error)`.
pub(super) fn run_error_type(function: &TypedFunction) -> Option<Arc<Type>> {
    let run = RunFunction::of(&function_type(function))?;
    is_generic_type(&run.value).then_some(run.error)
}

/// The module and the name of the import that `stack_overflow_try` calls with
/// a function of the module and its argument.
const WASM_TRY: (&str, &str) = ("env", "wasm_try");

/// The type `fn(fn() -> value) -> Result(value, error)` of `failure_catch`
/// and `stack_overflow_try`.
struct RunFunction {
    /// `fn() -> value`.
    run: Arc<Type>,
    value: Arc<Type>,
    error: Arc<Type>,
}

impl RunFunction {
    /// `None` when `type_` does not have that shape.
    fn of(type_: &Arc<Type>) -> Option<Self> {
        let (params, return_) = type_.fn_types()?;
        let [run] = params.as_slice() else {
            return None;
        };
        let (run_params, value) = run.fn_types()?;
        let (ok, error) = return_.result_types()?;
        (run_params.is_empty() && ok.same_as(&value)).then(|| RunFunction {
            run: run.clone(),
            value,
            error,
        })
    }

    fn result(&self) -> Arc<Type> {
        type_::result(self.value.clone(), self.error.clone())
    }
}

/// The functions and the exception of the failures, once the program needs
/// them.
#[derive(Default)]
pub(super) struct Failures {
    /// `_panic`.
    panic: Option<FunctionId>,
    /// The tag of the exception of a failure, with `failure = "exception"`.
    tag: Option<walrus::TagId>,
    /// `_panic_exit`, with `failure = "exception"`.
    panic_exit: Option<FunctionId>,
}

impl Failures {
    /// What `_start` needs to end the program with a failure that nothing
    /// caught: the tag of its exception, and `_panic_exit`.
    pub(super) fn uncaught(&self) -> Option<(walrus::TagId, FunctionId)> {
        self.tag.zip(self.panic_exit)
    }
}

impl<'a> Generator<'a> {
    /// Calls `_panic` for `error` at `start`, with the message `message`, if
    /// the program gave one.
    pub(super) fn panic(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        locals: &Locals,
        scope: Scope,
        error: Failure<'_>,
        start: u32,
        message: Option<&TypedExpr>,
    ) {
        let names = error.names();
        if self.keeps_failures() {
            self.push_cause_values(instructions, locals, &scope, start, error);
        }
        self.make_cause(instructions, names);
        self.push_failure_location(instructions, start);
        match message {
            Some(message) => {
                assert!(message.type_().is_string());
                let ok = self.ok_variant_constructor(type_::string(), type_::nil());
                let _ = instructions
                    .expression(self, locals, scope, message)
                    .call(ok);
            }
            None => self.push_no_message(instructions),
        }
        self.call_panic(instructions);
    }

    /// Whether something reads the values of a failure, so the program makes
    /// them, see `panic`.
    fn keeps_failures(&self) -> bool {
        self.javascript_host || self.config.failure == WasmFailure::Exception
    }

    /// Makes the `Cause` of the failure with `names`, whose values are on the
    /// stack, or pushes its `Kind`, see `keeps_failures`.
    fn make_cause(&mut self, instructions: &mut Instructions<'_, '_>, (cause, kind): (&str, &str)) {
        let function = if self.keeps_failures() {
            self.failure_constructor("Cause", cause)
        } else {
            let type_ = self.runtime_named_type(FAILURE_MODULE, "Kind", vec![]);
            self.runtime_function_id(FAILURE_MODULE, kind, vec![], type_)
        };
        let _ = instructions.call(function);
    }

    fn call_panic(&mut self, instructions: &mut Instructions<'_, '_>) {
        let panic = self.function_panic();
        let _ = instructions.call(panic).unreachable();
    }

    /// Pushes the message of a failure without one.
    fn push_no_message(&mut self, instructions: &mut Instructions<'_, '_>) {
        let error = self.error_variant_constructor(type_::string(), type_::nil());
        let _ = instructions.nil_const().call(error);
    }

    /// Pushes where a failure at `start` is, the params of `_panic` after what
    /// failed, see `failure_location_types`.
    pub(super) fn push_failure_location(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        start: u32,
    ) {
        let (module, line) = self.source_location(start);
        let function = self.context.name.clone();
        self.push_location(instructions, &module, function, line);
    }

    fn push_location(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        module: &EcoString,
        function: EcoString,
        line: u32,
    ) {
        let mut strings = vec![self.program.source_file(module)];
        if self.keeps_failures() {
            strings.extend([module.clone(), function]);
        }
        for string in strings {
            let index = self.string_index(&string);
            let _ = instructions.global_as_non_null(index);
        }
        let _ = instructions.int_const(&line.into());
    }

    /// The types of the values that `push_failure_location` pushes: the file,
    /// the module and the function when something reads them, and the line.
    fn failure_location_types(&self) -> Vec<Arc<Type>> {
        let strings = if self.keeps_failures() { 3 } else { 1 };
        let mut types = vec![type_::string(); strings];
        types.push(type_::int());
        types
    }

    /// The locals of the values that `push_failure_location` pushes.
    pub(super) fn failure_location_locals(&mut self) -> Vec<LocalId> {
        let types = self.failure_location_types();
        self.val_types(types)
            .into_iter()
            .map(|val_type| self.wasm_local(val_type))
            .collect()
    }

    /// Calls `_panic` for an `Int` overflow at `location`, the locals of
    /// `failure_location_locals`.
    pub(super) fn int_overflow_failure(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        location: &[LocalId],
    ) {
        self.int_overflow_failure_with(instructions, |_, instructions| {
            for local in location {
                let _ = instructions.local_get(*local);
            }
        });
    }

    /// Calls `_panic` for an `Int` overflow at the declaration of
    /// `function` in `module`.
    pub(super) fn int_overflow_failure_at(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        function: &TypedFunction,
        module: &EcoString,
    ) {
        let line = self
            .program
            .lines(module)
            .line_number(function.location.start);
        let function = function_name(function).clone();
        self.int_overflow_failure_with(instructions, |generator, instructions| {
            generator.push_location(instructions, module, function, line);
        });
    }

    /// Calls `_panic` for an `Int` overflow at `start` in the source of the
    /// current function.
    pub(super) fn int_overflow_failure_at_start(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        start: u32,
    ) {
        self.int_overflow_failure_with(instructions, |generator, instructions| {
            generator.push_failure_location(instructions, start);
        });
    }

    /// Calls `_panic` for an `Int` overflow where `push_location` pushes.
    fn int_overflow_failure_with(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        push_location: impl FnOnce(&mut Self, &mut Instructions<'_, '_>),
    ) {
        self.make_cause(instructions, Failure::IntOverflow.names());
        push_location(self, instructions);
        self.push_no_message(instructions);
        self.call_panic(instructions);
    }

    /// The constructor `constructor` of the type `type_` of the module
    /// `builtins/failure` of the runtime.
    fn failure_constructor(&mut self, type_: &str, constructor: &str) -> FunctionId {
        let type_ = self.runtime_named_type(FAILURE_MODULE, type_, vec![]);
        let variant = self.variant_expect(FAILURE_MODULE.into(), constructor.into());
        let params = variant
            .constructor
            .arguments
            .iter()
            .map(|argument| argument.type_.clone())
            .collect();
        self.variant_constructor(params, type_, variant)
    }

    /// Pushes the values of the `Cause` of `error`, at `start`.
    fn push_cause_values(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        locals: &Locals,
        scope: &Scope,
        start: u32,
        error: Failure<'_>,
    ) {
        match error {
            Failure::Panic | Failure::Todo | Failure::IntOverflow | Failure::StackOverflow => {}
            Failure::LetAssert {
                value,
                type_,
                subject,
                pattern,
            } => {
                let _ = instructions.local_get(value);
                self.push_dynamic_of(instructions, &type_);
                for position in [start, subject.location().end, pattern.start, pattern.end] {
                    let _ = instructions.int_const(&position.into());
                }
            }
            Failure::Assert { value, kind } => {
                self.push_assertion(instructions, locals, scope, kind);
                let location = value.location();
                for position in [start, location.end, location.start] {
                    let _ = instructions.int_const(&position.into());
                }
            }
        }
    }

    /// Pushes the `Assertion` of `kind`.
    fn push_assertion(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        locals: &Locals,
        scope: &Scope,
        kind: AssertKind<'_>,
    ) {
        let constructor = match kind {
            AssertKind::BinaryOperator {
                operator,
                left,
                right,
            } => {
                let operator = self.string_index(&operator.into());
                let _ = instructions.global_as_non_null(operator);
                self.push_asserted(instructions, locals, scope, left);
                self.push_asserted(instructions, locals, scope, right);
                "BinaryOperator"
            }
            AssertKind::FunctionCall(arguments) => {
                let size = arguments.len() as u32;
                for argument in arguments {
                    self.push_asserted(instructions, locals, scope, argument);
                }
                let asserted = self.runtime_named_type(FAILURE_MODULE, "Asserted", vec![]);
                let array = self.array_type_index(&asserted);
                let _ = instructions.array_new_fixed(array, size);
                "FunctionCall"
            }
            AssertKind::Expression(expression) => {
                self.push_asserted(instructions, locals, scope, expression);
                "Expression"
            }
        };
        let constructor = self.failure_constructor("Assertion", constructor);
        let _ = instructions.call(constructor);
    }

    /// Pushes the `Asserted` of `asserted`.
    fn push_asserted(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        locals: &Locals,
        scope: &Scope,
        asserted: Asserted<'_>,
    ) {
        let Asserted { expression, value } = asserted;
        let location = expression.location();
        let _ = instructions
            .int_const(&location.start.into())
            .int_const(&location.end.into());
        let type_ = match value {
            AssertedValue::Local(local) => {
                let _ = instructions.local_get(local);
                Some(expression.type_())
            }
            AssertedValue::Var => {
                let _ = instructions.expression(self, locals, scope.clone(), expression);
                Some(expression.type_())
            }
            AssertedValue::Bool(value) => {
                let _ = instructions.bool_const(value);
                Some(type_::bool())
            }
            AssertedValue::Unevaluated => None,
        };
        let constructor = if let Some(type_) = type_ {
            self.push_dynamic_of(instructions, &type_);
            let _ = instructions.bool_const(expression.is_literal());
            "Evaluated"
        } else {
            "Unevaluated"
        };
        let constructor = self.failure_constructor("Asserted", constructor);
        let _ = instructions.call(constructor);
    }

    /// Makes the `Dynamic` of the value of type `type_` on the stack.
    fn push_dynamic_of(&mut self, instructions: &mut Instructions<'_, '_>, type_: &Arc<Type>) {
        let cast = self.function_dynamic_cast(type_);
        let _ = instructions.call(cast);
    }

    /// `_panic(what, location.., message)`, where `what` is the `Cause` of the
    /// failure, or only its `Kind`, see `keeps_failures`.
    fn function_panic(&mut self) -> FunctionId {
        if let Some(panic) = self.failures.panic {
            return panic;
        }
        let types = self.panic_params();
        let params = self.val_types(types.iter().cloned());
        let panic = self.allocate_placeholder_function(PANIC, &params, &[]);
        // The code that makes the error of the host may fail too.
        self.failures.panic = Some(panic);
        if self.config.failure == WasmFailure::Exception {
            self.failures.panic_exit = Some(self.code_panic_exit());
        }
        let code = self.code_panic(types, &params);
        replace_function_body(&mut self.wasm_module, panic, code);
        panic
    }

    /// The types of the params of `_panic`.
    fn panic_params(&self) -> Vec<Arc<Type>> {
        let what = if self.keeps_failures() {
            "Cause"
        } else {
            "Kind"
        };
        let mut types = vec![self.runtime_named_type(FAILURE_MODULE, what, vec![])];
        types.extend(self.failure_location_types());
        types.push(type_::result(type_::string(), type_::nil()));
        types
    }

    /// The type of a failure.
    pub(super) fn failure_type(&self) -> Arc<Type> {
        self.runtime_named_type(FAILURE_MODULE, "Failure", vec![])
    }

    /// The tag of the exception of a failure.
    pub(super) fn failure_tag(&mut self) -> walrus::TagId {
        if let Some(tag) = self.failures.tag {
            return tag;
        }
        let failure = self.val_type(&self.failure_type());
        let type_ = self.wasm_module.types.add(&[failure], &[]);
        let tag = self.wasm_module.tags.add(type_);
        self.failures.tag = Some(tag);
        tag
    }

    fn code_panic(&mut self, types: Vec<Arc<Type>>, params: &[ValType]) -> FunctionId {
        // params
        let params: Vec<_> = params
            .iter()
            .map(|val_type| self.wasm_local(*val_type))
            .collect();
        let mut function = Function::new(self, PANIC, &params, &[]);
        let mut instructions = function.extend_instructions(self);
        for param in &params {
            let _ = instructions.local_get(*param);
        }
        if self.keeps_failures() {
            let failure = self.failure_constructor("Failure", "Failure");
            let _ = instructions.call(failure);
            if self.config.failure == WasmFailure::Exception {
                let tag = self.failure_tag();
                let _ = instructions.throw(tag);
            } else {
                self.exit_with_failure(&mut instructions);
            }
        } else {
            let text =
                self.runtime_function_id(FAILURE_MODULE, "failure_text", types, type_::string());
            let _ = instructions.call(text);
            self.exit_with_text(&mut instructions);
        }
        let _ = instructions.end();
        function.finish(self)
    }

    /// `_panic_exit(failure)`, which ends the program with a failure that
    /// nothing caught.
    fn code_panic_exit(&mut self) -> FunctionId {
        let failure_vt = self.val_type(&self.failure_type());
        let failure = self.wasm_local(failure_vt);
        let mut function = Function::new(self, PANIC_EXIT, &[failure], &[]);
        let mut instructions = function.extend_instructions(self);
        let _ = instructions.local_get(failure);
        self.exit_with_failure(&mut instructions);
        let _ = instructions.end();
        function.finish(self)
    }

    /// `[Failure] -> []`: throws the `Error` of the JavaScript target in a
    /// JavaScript host, or prints the failure and exits.
    fn exit_with_failure(&mut self, instructions: &mut Instructions<'_, '_>) {
        let failure = self.failure_type();
        if !self.javascript_host {
            let text = self.runtime_function_id(
                FAILURE_MODULE,
                "failure_to_string",
                vec![failure],
                type_::string(),
            );
            let _ = instructions.call(text);
            self.exit_with_text(instructions);
            return;
        }
        let dynamic = self.runtime_named_type(DYNAMIC_MODULE, "Dynamic", vec![]);
        let to_dynamic = self.runtime_function_id(
            FAILURE_MODULE,
            "failure_to_dynamic",
            vec![failure],
            dynamic.clone(),
        );
        let _ = instructions.call(to_dynamic);
        if let Some(to_js) = self.conversion_call(&dynamic, Direction::ToJs) {
            let _ = instructions.call(to_js);
        }
        let param = self.js_val_type(&dynamic, Direction::ToJs);
        let throw = self.host_import(GLEAM_JS, "panic", &[param], &[]);
        let _ = instructions.call(throw).unreachable();
    }

    /// `[String] -> []`: prints the text and exits with 1.
    fn exit_with_text(&mut self, instructions: &mut Instructions<'_, '_>) {
        let string_vt = self.val_type(&type_::string());
        let text = self.wasm_local(string_vt);
        let string_to_memory =
            self.get_function_builtin_external(BuiltinFunctionExternal::StringToMemory);
        let arena_mark = self.rust_function(ARENA_MARK);
        let print = self.rust_function(PRINT);
        let exit = self.rust_function(EXIT);
        let _ = instructions
            .local_set(text)
            .i32_const(STDERR)
            .call(arena_mark)
            .local_get(text)
            .call(arena_mark)
            .call(string_to_memory)
            .call(print)
            .drop()
            .i32_const(1)
            .call(exit)
            .unreachable();
    }

    /// `failure_catch` for its type `type_`, declared by `function` in
    /// `module`.
    pub(super) fn function_failure_catch(
        &mut self,
        function: &TypedFunction,
        module: &EcoString,
        type_: &Arc<Type>,
    ) -> FunctionId {
        if self.config.failure != WasmFailure::Exception && self.error.is_none() {
            self.error = Some(Error::CatchWithoutException {
                module: module.clone(),
                location: function.location,
            });
        }
        let run = RunFunction::of(type_).expect("a validated external function");
        let builtin = BuiltinFunction::FailureCatch(
            self.val_type(&run.run),
            self.val_type(&run.result()),
            TypeKey::new(type_),
        );
        self.get_function_builtin(builtin, |s| s.code_failure_catch(&run))
    }

    /// The code of `failure_catch`. The arena goes back to where it was when
    /// it started, when it catches the failure and when an exception of
    /// another tag goes on.
    fn code_failure_catch(&mut self, function_type: &RunFunction) -> FunctionId {
        let RunFunction { run, value, error } = function_type;
        let run_closure = self.closure_type([], value.clone());
        let ok = self.ok_variant_constructor(value.clone(), error.clone());
        let error = self.error_variant_constructor(value.clone(), error.clone());
        let run_vt = self.val_type(run);
        let value_vt = self.val_type(value);
        let result_vt = self.val_type(&function_type.result());
        let failure_vt = self.val_type(&self.failure_type());
        let tag = self.failure_tag();
        let arena_mark = self.rust_function(ARENA_MARK);
        let arena_release = self.rust_function(ARENA_RELEASE);
        // The depth of the calls goes back with the arena.
        let stack_depth =
            (self.config.stack_overflow == WasmStackOverflow::Fail).then(|| self.stack_depth().0);
        // params
        let run = self.wasm_local(run_vt);
        // locals
        let mark = self.wasm_local(ValType::I32);
        let depth_mark = self.wasm_local(ValType::I32);
        let exception = self.wasm_local(ValType::Ref(RefType::EXNREF));
        let failure = self.wasm_local(failure_vt);
        let mut function = Function::new(self, FAILURE_CATCH, &[run], &[result_vt]);
        let mut instructions = function.extend_instructions(self);
        let _ = instructions.call(arena_mark).local_set(mark);
        if let Some(depth) = stack_depth {
            let _ = instructions.global_get(depth).local_set(depth_mark);
        }
        let restore = |instructions: &mut Instructions<'_, '_>| {
            let _ = instructions.local_get(mark).call(arena_release);
            if let Some(depth) = stack_depth {
                let _ = instructions.local_get(depth_mark).global_set(depth);
            }
        };
        let _ = instructions
            .block_(InstrSeqType::Simple(Some(failure_vt)), |caught| {
                let caught_label = caught.id();
                let _ = caught
                    .block_(
                        InstrSeqType::Simple(Some(ValType::Ref(RefType::EXNREF))),
                        |other| {
                            let catches = vec![
                                walrus::ir::TryTableCatch::Catch {
                                    tag,
                                    label: caught_label,
                                },
                                walrus::ir::TryTableCatch::CatchAllRef { label: other.id() },
                            ];
                            let _ = other
                                .try_table(InstrSeqType::Simple(Some(value_vt)), catches, |body| {
                                    let _ = body
                                        .local_get(run)
                                        .local_get(run)
                                        .struct_get(run_closure.type_index, 0)
                                        .call_ref(run_closure.code_type_index);
                                })
                                .call(ok)
                                .return_();
                        },
                    )
                    .local_set(exception);
                restore(caught);
                let _ = caught.local_get(exception).throw_ref();
            })
            .local_set(failure);
        restore(&mut instructions);
        let _ = instructions.local_get(failure).call(error).end();
        function.finish(self)
    }

    /// `stack_overflow_try` for its type `type_`.
    pub(super) fn function_stack_overflow_try(&mut self, type_: &Arc<Type>) -> FunctionId {
        let run = RunFunction::of(type_).expect("a validated external function");
        let builtin = BuiltinFunction::StackOverflowTry(
            self.val_type(&run.run),
            self.val_type(&run.result()),
            TypeKey::new(type_),
        );
        self.get_function_builtin(builtin, |s| s.code_stack_overflow_try(&run))
    }

    /// The code of `stack_overflow_try`. The import calls a function of the module with a
    /// cell that has `run`, and the function puts the result of `run` in the
    /// cell. After a stack overflow, the arena, the stack pointer of
    /// builtins-wasm and the depth of the calls go back to where they were,
    /// since the trap ended the calls that would restore them.
    fn code_stack_overflow_try(&mut self, function_type: &RunFunction) -> FunctionId {
        let RunFunction { run, value, error } = function_type;
        let run_closure = self.closure_type([], value.clone());
        let ok = self.ok_variant_constructor(value.clone(), error.clone());
        let error = self.error_variant_constructor(value.clone(), error.clone());
        let run_vt = self.val_type(run);
        let value_vt = self.val_type(value);
        let result_vt = self.val_type(&function_type.result());
        // The cell has no value until `run` returns, so a reference is null
        // and a number is 0 until then.
        let (field_vt, non_null) = match value_vt {
            ValType::Ref(ref_type) => (
                ValType::Ref(RefType {
                    nullable: true,
                    ..ref_type
                }),
                !ref_type.nullable,
            ),
            ValType::I32 | ValType::I64 | ValType::F32 | ValType::F64 | ValType::V128 => {
                (value_vt, false)
            }
        };
        let cell = self.wasm_module.types.add_struct(vec![
            FieldType {
                element_type: StorageType::Val(run_vt),
                mutable: false,
            },
            FieldType {
                element_type: StorageType::Val(field_vt),
                mutable: true,
            },
        ]);
        self.wasm_module.types.get_mut(cell).name = Some("stack_overflow_try::cell".into());
        let run_cell = self.code_run_cell(cell, run_vt, &run_closure);
        let (module, name) = WASM_TRY;
        let wasm_try = self.host_import(module, name, &[FUNCREF, ANYREF], &[ValType::I32]);
        let arena_mark = self.rust_function(ARENA_MARK);
        let arena_release = self.rust_function(ARENA_RELEASE);
        let reset_stack_pointer = self.linker.reset_stack_pointer(&mut self.wasm_module);
        let stack_depth =
            (self.config.stack_overflow == WasmStackOverflow::Fail).then(|| self.stack_depth().0);
        // params
        let run = self.wasm_local(run_vt);
        // locals
        let mark = self.wasm_local(ValType::I32);
        let depth_mark = self.wasm_local(ValType::I32);
        let cell_local = self.wasm_local(self.val_type_ref(cell));
        let mut function = Function::new(self, STACK_OVERFLOW_TRY, &[run], &[result_vt]);
        let mut instructions = function.extend_instructions(self);
        let _ = instructions.call(arena_mark).local_set(mark);
        if let Some(depth) = stack_depth {
            let _ = instructions.global_get(depth).local_set(depth_mark);
        }
        let _ = instructions.ref_func(run_cell).local_get(run);
        let _ = match field_vt {
            ValType::Ref(ref_type) => instructions.ref_null(ref_type.heap_type),
            ValType::I32 => instructions.i32_const(0),
            ValType::I64 => instructions.i64_const(0),
            ValType::F32 => instructions.f32_const(0.0),
            ValType::F64 => instructions.f64_const(0.0),
            ValType::V128 => unreachable!("no Gleam value is a V128"),
        };
        let _ = instructions
            .struct_new(cell)
            .local_tee(cell_local)
            .call(wasm_try)
            .if_(InstrSeqType::Simple(None), |overflowed| {
                let _ = overflowed
                    .local_get(mark)
                    .call(arena_release)
                    .call(reset_stack_pointer);
                if let Some(depth) = stack_depth {
                    let _ = overflowed.local_get(depth_mark).global_set(depth);
                }
                let _ = overflowed.nil_const().call(error).return_();
            })
            .local_get(cell_local)
            .struct_get(cell, 1);
        if non_null {
            let _ = instructions.ref_as_non_null();
        }
        let _ = instructions.call(ok).end();
        function.finish(self)
    }

    /// The function that `env.wasm_try` calls with a cell of
    /// `stack_overflow_try`. It calls the closure of the cell and puts its result in the cell.
    fn code_run_cell(
        &mut self,
        cell: TypeId,
        run_vt: ValType,
        run_closure: &ClosureType,
    ) -> FunctionId {
        // params
        let value = self.wasm_local(ANYREF);
        // locals
        let cell_local = self.wasm_local(self.val_type_ref(cell));
        let run = self.wasm_local(run_vt);
        let mut function = Function::new(self, "_run_cell", &[value], &[]);
        let _ = function
            .extend_instructions(self)
            .local_get(value)
            .ref_cast_non_null(HeapType::Concrete(cell))
            .local_tee(cell_local)
            .local_get(cell_local)
            .struct_get(cell, 0)
            .local_tee(run)
            .local_get(run)
            .struct_get(run_closure.type_index, 0)
            .call_ref(run_closure.code_type_index)
            .struct_set(cell, 1)
            .end();
        function.finish(self)
    }
}
