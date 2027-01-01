// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2025 The Gleam contributors

//! The WebAssembly backend, which generates a WasmGC module for a program.
//! `module` is its entry, and `Generator` has the state of a module that is
//! being generated. Each file of `webassembly/` has the part of the generator
//! of one subject.

mod array;
mod asserts;
mod bit_array;
mod bit_array_patterns;
mod builtins;
mod captures;
mod case;
mod checks;
mod closures;
mod constants;
mod constructors;
mod custom_types;
mod dynamic;
mod echo;
mod environment;
mod equality;
mod expressions;
mod externals;
mod functions;
mod global;
mod glue;
mod hash;
mod hooks;
mod host;
mod host_classes;
mod inspect;
mod instructions;
mod integer_builtins;
mod integers;
mod interrupt;
mod ints;
mod js_string;
mod kinds;
mod lines;
mod link;
mod lists;
mod literals;
mod liveness;
mod local_functions;
mod memory;
mod monomorphize;
mod numbers;
mod operators;
mod overflow;
mod panic;
mod patterns;
mod program;
mod records;
mod rewrite;
mod runtime;
mod scope;
mod session;
mod specialization;
mod stack;
mod start;
mod stdlib;
mod string;
mod string_operations;
mod types;
mod unions;
mod wasm_types;
mod words;

#[cfg(test)]
mod tests;

pub use environment::{is_environment_param, is_environment_result, is_wasm_number};
pub use externals::{ExternalModule, builtin_function_names};
pub use lines::{Lines, LinesError, LinesFunction};
pub use runtime::{RuntimeModule, modules as runtime_modules};
pub use session::{Once, OnceValue, Place, Session};

use array::*;
use asserts::assert_function;
use bit_array::*;
use builtins::*;
use captures::{Capture, Variables};
use checks::check_functions;
use closures::*;
use constants::*;
use constructors::*;
use custom_types::*;
use dynamic::*;
use echo::Echo;
use environment::is_environment_module;
use externals::*;
use functions::*;
use glue::*;
use hash::*;
use hooks::*;
use instructions::*;
use integers::{IntegerOperation, IntegerOrder, big_type, checked_integer_type, small_value};
use ints::{IntConversion, RuntimeInts, declared_type, is_integer};
use js_string::*;
use kinds::ValueKind;
use link::Signature;
use literals::validate_numeric_literals;
use local_functions::*;
use memory::*;
use monomorphize::*;
use numbers::{MachineInt, ProgramInt};
use operators::Operand;
use overflow::{DivisionLocals, IntOperation};
use panic::{
    AssertKind, Asserted, AssertedValue, Declaration, FAILURE_CATCH, Failure, Failures,
    STACK_OVERFLOW_TRY, run_error_type,
};
use patterns::*;
use program::*;
use records::*;
use runtime::{
    BIT_ARRAY_MODULE, DYNAMIC_MODULE, FAILURE_MODULE, Hook, INTEGER_MODULE, JS_MODULE,
    RUNTIME_PACKAGE, RuntimeType, STRING_TREE_MODULE, any_ref_type, array_type, bits_type,
    dynamic_dict_type, dynamic_type, failure_type, js_value_type, reflection_type,
    runtime_named_type, vtable_type, words_type,
};
use scope::*;
use specialization::*;
use start::Entry;
use stdlib::Shift;
use string::*;
use types::*;
use unions::UnionFunctions;
use wasm_types::*;
use words::*;

use ecow::EcoString;
use indexmap::IndexMap;
use itertools::Itertools;
use num_bigint::BigInt;
use std::{
    cell::{OnceCell, RefCell},
    collections::{HashMap, HashSet},
    iter,
    ops::Deref,
    rc::Rc,
    sync::Arc,
};
use walrus::{
    ConstExpr, DataId, FieldType, FunctionBuilder, FunctionId, GlobalId, HeapType, InstrSeqBuilder,
    LocalId, MemoryId, RefType, StorageType, TypeId, ValType,
    ir::{
        BinaryOp, ExtendedLoad, InstrSeqId, InstrSeqType, LoadKind, MemArg, StoreKind, UnaryOp,
        Value,
    },
};

use crate::{
    STDLIB_PACKAGE_NAME,
    ast::{
        AssignName, AssignmentKind, BinOp, BitArrayOption, CallArg, ClauseGuard, Constant,
        PIPE_VARIABLE, Pattern, Publicity, Statement, TypeAst, TypeAstVar, TypedArg,
        TypedAssignment, TypedClause, TypedClauseGuard, TypedConstant,
        TypedConstantBitArraySegment, TypedCustomType, TypedExpr, TypedExprBitArraySegment,
        TypedFunction, TypedModule, TypedModuleConstant, TypedPattern, TypedPatternBitArraySegment,
        TypedPipelineAssignment, TypedRecordConstructor, TypedRecordConstructorArg, TypedStatement,
        visit::{self, Visit},
    },
    build::Target,
    config::{
        WasmFailure, WasmFloat, WasmFunction, WasmInt, WasmIntOverflow, WasmStackOverflow,
        WasmString, WebAssemblyConfig,
    },
    parse::LiteralFloatValue,
    strings::convert_string_escape_chars,
    type_::{
        self, Deprecation, ModuleValueConstructor, PRELUDE_MODULE_NAME, Type, TypeVar,
        TypedCallArg, ValueConstructor, ValueConstructorVariant,
        error::{VariableDeclaration, VariableOrigin, VariableSyntax},
        printer::{Names, Printer},
    },
};
use src_span::{LineNumbers, SrcSpan};

/// The module that runs the WebAssembly programs in a JavaScript runtime,
/// providing the functions they import. Every package reaches it through its
/// `gleam.mjs`, like the prelude on JavaScript.
pub const HOST: &str = include_str!("../templates/wasm_host.mjs");

/// The location of `HOST` in the build directory of the target.
pub const HOST_FILE: &str = "host.mjs";

/// The `gleam.mjs` of a package, which gives its FFI modules the JavaScript
/// prelude, with the classes of the values they receive and return, and the
/// host.
pub const PACKAGE_PRELUDE: &str =
    "export * from \"../prelude.mjs\";\nexport * from \"../host.mjs\";\n";

const MAIN: &str = "main";
/// The name of the export of the memory.
const MEMORY_EXPORT: &str = "memory";
const INSPECT: &str = "inspect";

const EXIT: &str = "_exit";
const PRINT: &str = "_print";
const I32_TO_STR: &str = "_i32_to_str";
const I64_TO_STR: &str = "_i64_to_str";
const F32_TO_STR: &str = "_f32_to_str";
const F64_TO_STR: &str = "_f64_to_str";
const UTF_CODEPOINT_REPR: &str = "_utf_codepoint_repr";

const STDERR: i32 = 2;

#[derive(Debug, Eq, PartialEq, Clone)]
pub enum Error {
    UnknownExternalType {
        location: SrcSpan,
        name: EcoString,
    },
    UnknownBuiltinFunction {
        location: SrcSpan,
        name: EcoString,
    },
    WrongBuiltinFunctionSignature {
        location: SrcSpan,
        name: EcoString,
        expected: EcoString,
        got: EcoString,
    },
    UnknownExternalModule {
        location: SrcSpan,
        module: EcoString,
    },
    /// A function of WASI imported with another signature than the one
    /// that builtins-wasm imports it with.
    WrongWasiFunctionSignature {
        location: SrcSpan,
        name: EcoString,
        expected: EcoString,
        got: EcoString,
    },
    /// An external function or type outside the standard library, which
    /// alone reaches the builtins.
    ExternalOutsideStdlib {
        module: EcoString,
        location: SrcSpan,
    },
    /// A module of the program has the name of a module of the runtime.
    ReservedModuleName {
        name: EcoString,
    },
    /// A public function or constant of the main module, at `location` in
    /// `module`, has the name of an export of the runtime.
    ReservedExportName {
        module: EcoString,
        location: SrcSpan,
        name: EcoString,
    },
    WrongExternalTypeArity {
        location: SrcSpan,
        name: EcoString,
        expected: usize,
        got: usize,
    },
    UnsupportedFeature {
        location: SrcSpan,
        feature: EcoString,
    },
    IntLiteralOutOfRange {
        module: EcoString,
        location: SrcSpan,
        value: EcoString,
        target: EcoString,
    },
    FloatLiteralOutOfRange {
        module: EcoString,
        location: SrcSpan,
        value: EcoString,
        target: EcoString,
    },
    /// A type is too large to be generated, see `val_type`. `definition` is
    /// the module and the location of the outermost custom type in it.
    TypeTooLarge {
        type_: EcoString,
        definition: Option<(EcoString, SrcSpan)>,
    },
    /// A value of a type without constructors (an external type of other
    /// targets) that is not declared with `@external(webassembly, ...)`, see
    /// `val_type`. `definition` is the module and the location of the type.
    ExternalTypeWithoutRepresentation {
        type_: EcoString,
        definition: Option<(EcoString, SrcSpan)>,
    },
    /// A use of `failure_catch`, declared at `location` in `module`, in a
    /// program without `failure = "exception"`.
    CatchWithoutException {
        module: EcoString,
        location: SrcSpan,
    },
    /// A use of `dynamic_unsafe_cast`, declared at `location` in `module`,
    /// that gives a value of `type_`, which has no variant of `Dynamic`.
    UnsupportedUnsafeCast {
        module: EcoString,
        location: SrcSpan,
        type_: EcoString,
    },
    /// A local variable used with different types, see
    /// `Monomorphizer::bind_local_variables`. `location` is a reference in
    /// `module`.
    GenericLocalVariable {
        module: EcoString,
        location: SrcSpan,
        name: EcoString,
    },
    /// `assert = { module, function }` without `failure = "exception"`.
    AssertWithoutException,
    /// A program of a session without `failure = "exception"`.
    SessionWithoutException,
    /// A program of a session with `stack_overflow = "fail"`.
    SessionWithStackOverflowFail,
    /// The function `function` of `Session::shared` is not public in a module
    /// of the program.
    UnknownSharedFunction {
        module: EcoString,
        function: EcoString,
    },
    /// The function `function` of `Session::shared`, at `location` in
    /// `module`, has no body in Gleam or has type variables.
    WrongSharedFunction {
        module: EcoString,
        function: EcoString,
        location: SrcSpan,
    },
    /// The function `function` is twice in `Session::shared`, or its value is
    /// computed once too.
    RepeatedSharedFunction {
        module: EcoString,
        function: EcoString,
    },
    /// The function `function` of a session, at `location` in `module`, whose
    /// value is computed once, has a value that can be null, see `Once`.
    WrongOnceFunction {
        module: EcoString,
        function: EcoString,
        location: SrcSpan,
    },
    /// The value at `location` in `module`, which a session computes once, is not
    /// the same at each type, as the program can put a function of an open type in
    /// it, see `Once`.
    OpenFunctionInOnce {
        module: EcoString,
        location: SrcSpan,
    },
    /// The `option = { module, function }` of `[webassembly]` names a
    /// function that is not public in a module of the program.
    UnknownHookFunction {
        option: EcoString,
        module: EcoString,
        function: EcoString,
    },
    /// The `module` of `check = { module, run }` is not in the program.
    UnknownCheckModule {
        module: EcoString,
    },
    /// The function of `option = { module, function }`, at `location` in
    /// `module`, has no implementation for WebAssembly.
    HookFunctionWithoutWebAssembly {
        option: EcoString,
        module: EcoString,
        function: EcoString,
        location: SrcSpan,
    },
    /// The function of `option = { module, function }`, at `location` in
    /// `module`, does not have the type `expected`.
    WrongHookFunctionSignature {
        option: EcoString,
        module: EcoString,
        function: EcoString,
        location: SrcSpan,
        expected: EcoString,
        got: EcoString,
    },
}

impl Error {
    /// The module of the location of the error, when it may not be the
    /// module being generated.
    pub fn module(&self) -> Option<&EcoString> {
        match self {
            Error::TypeTooLarge {
                definition: Some((module, _)),
                ..
            }
            | Error::ExternalTypeWithoutRepresentation {
                definition: Some((module, _)),
                ..
            }
            | Error::GenericLocalVariable { module, .. }
            | Error::ExternalOutsideStdlib { module, .. }
            | Error::ReservedExportName { module, .. }
            | Error::CatchWithoutException { module, .. }
            | Error::WrongOnceFunction { module, .. }
            | Error::OpenFunctionInOnce { module, .. }
            | Error::WrongSharedFunction { module, .. }
            | Error::UnsupportedUnsafeCast { module, .. }
            | Error::HookFunctionWithoutWebAssembly { module, .. }
            | Error::WrongHookFunctionSignature { module, .. }
            | Error::IntLiteralOutOfRange { module, .. }
            | Error::FloatLiteralOutOfRange { module, .. } => Some(module),
            Error::ReservedModuleName { name } => Some(name),
            Error::UnknownExternalType { .. }
            | Error::UnknownBuiltinFunction { .. }
            | Error::WrongBuiltinFunctionSignature { .. }
            | Error::WrongWasiFunctionSignature { .. }
            | Error::UnknownExternalModule { .. }
            | Error::WrongExternalTypeArity { .. }
            | Error::UnsupportedFeature { .. }
            | Error::TypeTooLarge {
                definition: None, ..
            }
            | Error::ExternalTypeWithoutRepresentation {
                definition: None, ..
            }
            | Error::AssertWithoutException
            | Error::SessionWithoutException
            | Error::SessionWithStackOverflowFail
            | Error::UnknownSharedFunction { .. }
            | Error::RepeatedSharedFunction { .. }
            | Error::UnknownCheckModule { .. }
            | Error::UnknownHookFunction { .. } => None,
        }
    }
}

/// Refuses a public function or constant of `module`, the main module, that
/// would be exported with the name of the export of the memory.
fn check_export_names(module: &TypedModule) -> Result<(), Error> {
    let functions = module.definitions.functions.iter().filter_map(|function| {
        let exported = function.publicity.is_public()
            && function.implementations.supports(Target::WebAssembly);
        exported.then(|| (function_name(function), function.location))
    });
    let constants = module.definitions.constants.iter().filter_map(|constant| {
        let exported = constant.publicity.is_public()
            && constant.implementations.supports(Target::WebAssembly);
        exported.then_some((&constant.name, constant.location))
    });
    match functions
        .chain(constants)
        .find(|(name, _)| *name == MEMORY_EXPORT)
    {
        Some((name, location)) => Err(Error::ReservedExportName {
            module: module.name.clone(),
            location,
            name: name.clone(),
        }),
        None => Ok(()),
    }
}

/// The WebAssembly module of the program of `module`, one of `all_modules`,
/// whose lines are in `all_line_numbers`. `runtime` has the modules of the
/// runtime, see `runtime_modules`. `session` links the program to the ones that
/// ran before it, when it is of a session.
pub fn module(
    module: &TypedModule,
    all_modules: &HashMap<EcoString, &TypedModule>,
    all_line_numbers: &HashMap<EcoString, LineNumbers>,
    runtime: &[RuntimeModule],
    config: &WebAssemblyConfig,
    session: Option<&Session<'_>>,
) -> Result<Generated, Error> {
    let assert_function = match &config.assert {
        Some(assert) => Some(assert_function(assert, all_modules, config.failure)?),
        None => None,
    };
    let check_functions = match &config.check {
        Some(check) => Some(check_functions(check, all_modules)?),
        None => None,
    };
    match session {
        Some(session) => session.check(config, all_modules)?,
        None => check_export_names(module)?,
    }
    let shared = session.map_or(&[][..], |session| session.shared);
    let hooks = HookFunctions::new(config, all_modules)?;
    // The checks and the `assert`s of the package of the program, but not those
    // of `hook_imports`.
    let changes = |name: &EcoString| {
        !hooks.hook_imports.contains(name)
            && config
                .check
                .as_ref()
                .is_none_or(|check| check.module != *name)
            && all_modules
                .get(name)
                .is_some_and(|m| m.type_info.package == module.type_info.package)
    };
    let rewritten: Vec<TypedModule> = if check_functions.is_none() && assert_function.is_none() {
        vec![]
    } else {
        program_modules(module, &hooks, shared, all_modules)
            .into_iter()
            .filter(|m| changes(&m.name))
            .filter_map(|m| {
                let lines = all_line_numbers.get(&m.name)?;
                let mut rewritten = rewrite::clone_module(m);
                let checks = check_functions.as_ref().is_some_and(|functions| {
                    checks::rewrite_checks(&mut rewritten, functions, lines, &changes)
                });
                let asserts = assert_function
                    .as_ref()
                    .is_some_and(|function| asserts::wrap_asserts(&mut rewritten, function, lines));
                (checks || asserts).then_some(rewritten)
            })
            .collect()
    };
    let mut all_modules: HashMap<EcoString, &TypedModule> = all_modules.clone();
    for module in &rewritten {
        let _ = all_modules.insert(module.name.clone(), module);
    }
    let program = Program::new(
        &module.name,
        all_modules,
        all_line_numbers,
        runtime,
        hooks,
        shared,
    )?;
    validate_numeric_literals(&program.modules, config.int.into(), config.float)?;
    let javascript_host =
        config.string == WasmString::JsString || program.declares_host_functions();
    match Generator::new(&program, config, session, javascript_host).compile()? {
        Some(generated) => Ok(generated),
        // None of the functions of the host that the program declares is
        // called, so it is generated again without the host.
        None => Ok(Generator::new(&program, config, session, false)
            .compile()?
            .expect("a program without the host")),
    }
}

/// A program that `module` generated.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Generated {
    pub wasm: Vec<u8>,
    /// The names of the exports that a later program of the session can import
    /// from the module `repl`.
    pub exports: Vec<EcoString>,
    /// Whether a later program of the session can call the code of this one: it is
    /// the first, computes a value of the session, or can set the global. The last
    /// two hold also without an export, or after the program fails.
    pub leaves_values: bool,
}

/// The machine `Int` of a program whose `Int` is `int`, see `ints`.
fn machine_int(int: ProgramInt) -> MachineInt {
    #[cfg(test)]
    if tests::has_two_ints() {
        return MachineInt::I64;
    }
    match int {
        ProgramInt::Machine(int) => int,
        ProgramInt::Big => MachineInt::I64,
    }
}

struct Generator<'a> {
    program: &'a Program<'a>,
    config: &'a WebAssemblyConfig,
    /// The session of the program, if it is of one.
    session: Option<&'a Session<'a>>,
    wasm_module: walrus::Module,
    base: BaseTypes,
    /// Links the functions of builtins-wasm into the module.
    linker: link::Linker,
    wasm_types: WasmTypes,
    types: CustomTypes,
    specializations: Specializations,
    closures: Closures,
    builtins: Builtins,
    constructors: Constructors<'a>,
    /// What `_start` calls, when the program has a `main`.
    entry: Option<Entry>,
    /// The first error found while generating the code, see `val_type`.
    error: Option<Error>,
    /// Interned string literals and the global each one owns. Insertion
    /// ordered: `code_start` walks this map to lay out the data segments, so
    /// a `HashMap` here would make the emitted module differ between runs of
    /// the compiler over the same source.
    strings: IndexMap<EcoString, GlobalId>,
    /// The literals of an `Int` of any size that are not small, see `integers`.
    integers: HashMap<BigInt, GlobalId>,
    bit_arrays: BitArrays,
    consts: Vec<WasmConst>,
    /// The global of each constant that is not generic, by module and name. A
    /// function constant has the global of the closure of the function.
    constants: HashMap<(EcoString, EcoString), GlobalId>,
    /// The functions, by their names in the WebAssembly module. A function is
    /// added before its code is generated, so its recursive calls find it.
    functions: HashMap<EcoString, FunctionId>,
    /// The globals that the conversions of the values of the host use, by
    /// name, see `host`.
    host_globals: HashMap<EcoString, GlobalId>,
    /// The module function that is being generated.
    context: FunctionContext,
    failures: Failures,
    /// The global of `global_get` and `global_set`, see `global`.
    state_global: Option<GlobalId>,
    /// The names of what the program exports to the later ones of its session.
    session_exports: Vec<EcoString>,
    /// The closures of `closure_of_target` in a session, by name.
    session_closures: IndexMap<EcoString, GlobalId>,
    /// The globals of `session_global`, by their names.
    session_globals: HashMap<EcoString, GlobalId>,
    /// Whether the program has a function that sets the global.
    sets_state: bool,
    /// Whether the program can leave a value to the later ones of its session,
    /// see `generate_session_closures`.
    leaves_values: bool,
    /// With `stack_overflow = "fail"`, see `stack`.
    stack_depth: Option<stack::StackDepth>,
    /// With `check_interrupt`, see `interrupt`.
    interrupt_check: Option<interrupt::InterruptCheck>,
    /// With `call_lines`, see `lines`.
    lines: Option<lines::LineRecords>,
    /// Whether the program runs in a JavaScript host, see `panic`: always
    /// with JavaScript strings, and otherwise when it calls a function of the
    /// host, which `module` guesses from the ones it declares and `compile`
    /// checks.
    javascript_host: bool,
    /// Whether the program calls a function of the host that it declares.
    /// The functions of `gleam:js` tell nothing, as `_panic` calls them
    /// whenever the program may run in a JavaScript host.
    calls_host: bool,
    /// Whether the program imports a function of the environment, which
    /// reads and writes its memory, so the memory is exported.
    imports_environment: bool,
}

impl<'a> Generator<'a> {
    fn new(
        program: &'a Program<'a>,
        config: &'a WebAssemblyConfig,
        session: Option<&'a Session<'a>>,
        javascript_host: bool,
    ) -> Self {
        let call_lines = config.call_lines && !config.opt_level.is_enabled();
        let mut module_config = walrus::ModuleConfig::default();
        let _ = module_config.preserve_code_transform(call_lines);
        let mut wasm_module = walrus::Module::with_config(module_config);
        let linker = link::Linker::new(&mut wasm_module, session.map(|session| session.place));
        let bytes = BytesType::new(&mut wasm_module);
        let words = WordsType::new(&mut wasm_module);
        let cell = wasm_module.types.add_struct(vec![FieldType {
            element_type: StorageType::Val(ValType::I64),
            mutable: true,
        }]);
        wasm_module.types.get_mut(cell).name = Some("Cell".into());
        let digits = wasm_module.types.add_array(FieldType {
            element_type: StorageType::Val(ValType::I32),
            mutable: true,
        });
        wasm_module.types.get_mut(digits).name = Some("Digits".into());
        let string = StringType::new(&mut wasm_module, bytes, cell, config.string);
        let mut wasm_types = WasmTypes::default();
        wasm_types.insert(BytesType::wasm_type(), bytes.id);
        wasm_types.insert(WordsType::wasm_type(), words.id);
        Generator {
            program,
            config,
            session,
            wasm_module,
            base: BaseTypes {
                int: machine_int(config.int.into()),
                program_int: config.int.into(),
                float: config.float,
                bytes,
                words,
                string,
                cell,
                digits,
            },
            linker,
            wasm_types,
            types: CustomTypes::default(),
            specializations: Specializations::default(),
            closures: Closures::default(),
            builtins: Builtins::default(),
            constructors: Constructors::default(),
            entry: None,
            error: None,
            strings: IndexMap::new(),
            integers: HashMap::new(),
            bit_arrays: BitArrays::default(),
            consts: vec![],
            constants: HashMap::new(),
            functions: HashMap::new(),
            host_globals: HashMap::new(),
            context: FunctionContext::outside(&program.module.name),
            failures: Failures::default(),
            state_global: None,
            session_exports: vec![],
            session_closures: IndexMap::new(),
            session_globals: HashMap::new(),
            sets_state: false,
            leaves_values: false,
            stack_depth: None,
            interrupt_check: None,
            lines: call_lines.then(lines::LineRecords::default),
            javascript_host,
            calls_host: false,
            imports_environment: false,
        }
    }

    /// The module of the code that is being compiled and the line of the
    /// offset `start` of it.
    fn source_location(&self, start: u32) -> (EcoString, u32) {
        let module = &self.context.module;
        (
            module.clone(),
            self.program.lines(module).line_number(start),
        )
    }

    /// The WebAssembly module, or `None` when it was generated for a
    /// JavaScript host, guessed from the functions of the host that the
    /// program declares, but the program does not call any.
    fn compile(mut self) -> Result<Option<Generated>, Error> {
        let start = self.generate()?;
        if self.javascript_host
            && !matches!(self.base.string, StringType::Js(_))
            && !self.calls_host
        {
            return Ok(None);
        }
        self.wasm_module.name = Some(self.program.module.name.to_string());
        self.wasm_module.start = Some(start);
        if self.imports_environment || self.session.is_some() {
            self.linker.export_memory(&mut self.wasm_module);
        }
        self.add_lines_section();
        let link = self
            .linker
            .link(&mut self.wasm_module, self.session.map(|s| s.place));
        liveness::clear_dead_locals(&mut self.wasm_module);
        Ok(Some(Generated {
            wasm: link::emit(&mut self.wasm_module, link),
            exports: self.session_exports,
            leaves_values: self.leaves_values,
        }))
    }

    fn generate(&mut self) -> Result<FunctionId, Error> {
        // External types, like I32, must come first because of the external function type checking.
        // The types of the runtime come before the externals are checked, as an
        // external of the runtime is checked with them, like the `Bits` of a
        // `BitArray`.
        self.register_external_types()?;
        self.register_machine_int();
        self.register_prelude_types();
        self.register_runtime_types();
        self.validate_externals()?;
        self.register_types();
        self.export_enum_values();
        self.register_constants();
        self.generate_functions();
        self.generate_session_items();
        self.generate_computed_value();
        let constants = self.code_constants();
        self.generate_command_start();
        let start = self.code_start(constants);
        self.generate_session_closures();
        // The constants that the functions read are created with them, before
        // the function of the constants, see `code_constants`.
        assert!(
            self.consts.is_empty(),
            "a constant created after the function of the constants"
        );
        match self.error.take() {
            Some(error) => Err(error),
            None => Ok(start),
        }
    }

    /// Whether the code that is being generated is of the runtime.
    fn in_runtime(&self) -> bool {
        self.program.is_runtime(&self.context.module)
    }

    /// Records the error that `error` gives, when it is the first one.
    fn record_error(&mut self, error: impl FnOnce(&Self) -> Error) {
        if self.error.is_none() {
            self.error = Some(error(self));
        }
    }

    fn wasm_local(&mut self, val_type: ValType) -> LocalId {
        self.wasm_module.locals.add(val_type)
    }

    fn wasm_locals(&mut self, val_types: &[ValType]) -> Vec<LocalId> {
        val_types
            .iter()
            .map(|val_type| self.wasm_local(*val_type))
            .collect()
    }
}
