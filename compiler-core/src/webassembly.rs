// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2025 The Gleam contributors

#![allow(clippy::todo)]
mod array;
mod asserts;
mod bit_array;
mod bit_array_patterns;
mod builtins;
mod captures;
mod case;
mod closures;
mod constants;
mod constructors;
mod custom_types;
mod dynamic;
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
mod js_string;
mod lines;
mod link;
mod literals;
mod liveness;
mod local_functions;
mod memory;
mod monomorphize;
mod numbers;
mod overflow;
mod panic;
mod patterns;
mod runtime;
mod scope;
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

use environment::is_environment_module;
pub use environment::{is_environment_param, is_environment_result, is_wasm_number};
pub use externals::{ExternalModule, builtin_function_names};
pub use lines::{Lines, LinesFunction};
#[cfg(test)]
mod tests;

use array::*;
use bit_array::*;
use bit_array_patterns::*;
use builtins::*;
use captures::{Capture, Variables};
use closures::*;
use constants::*;
use constructors::*;
use custom_types::*;
use dynamic::*;
use externals::*;
use functions::*;
use glue::*;
use hash::*;
use hooks::*;
use instructions::*;
use js_string::*;
use local_functions::*;
use memory::*;
use monomorphize::*;
use numbers::*;
use overflow::IntOperation;
use panic::{
    AssertKind, Asserted, AssertedValue, FAILURE_CATCH, Failure, STACK_OVERFLOW_TRY, run_error_type,
};
use runtime::RUNTIME_PACKAGE;
pub use runtime::{RuntimeModule, modules as runtime_modules};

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
use patterns::*;
use scope::*;
use specialization::*;
use string::*;
use types::*;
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
        PIPE_VARIABLE, Pattern, Publicity, Statement, StringPrefixLeftSideAssignment, TypeAst,
        TypeAstVar, TypedArg, TypedAssignment, TypedClause, TypedClauseGuard, TypedConstant,
        TypedConstantBitArraySegment, TypedCustomType, TypedExpr, TypedExprBitArraySegment,
        TypedFunction, TypedModule, TypedModuleConstant, TypedPattern, TypedPatternBitArraySegment,
        TypedRecordConstructor, TypedRecordConstructorArg, TypedStatement,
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

const MAIN: &str = "main";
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
        location: SrcSpan,
    },
    /// A module of the program has the name of a module of the runtime.
    ReservedModuleName {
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
    /// A local variable used with different types, see
    /// `Monomorphizer::conflicting_reference`. `location` is a reference in
    /// `module`.
    GenericLocalVariable {
        module: EcoString,
        location: SrcSpan,
        name: EcoString,
    },
    /// `assert = { module, function }` without `failure = "exception"`.
    AssertWithoutException,
    /// The `option = { module, function }` of `[webassembly]` names a
    /// function that is not public in a module of the program.
    UnknownHookFunction {
        option: EcoString,
        module: EcoString,
        function: EcoString,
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
            | Error::CatchWithoutException { module, .. }
            | Error::WrongHookFunctionSignature { module, .. }
            | Error::IntLiteralOutOfRange { module, .. }
            | Error::FloatLiteralOutOfRange { module, .. } => Some(module),
            Error::ReservedModuleName { name } => Some(name),
            Error::UnknownExternalType { .. }
            | Error::UnknownBuiltinFunction { .. }
            | Error::WrongBuiltinFunctionSignature { .. }
            | Error::WrongWasiFunctionSignature { .. }
            | Error::UnknownExternalModule { .. }
            | Error::ExternalOutsideStdlib { .. }
            | Error::WrongExternalTypeArity { .. }
            | Error::UnsupportedFeature { .. }
            | Error::TypeTooLarge {
                definition: None, ..
            }
            | Error::ExternalTypeWithoutRepresentation {
                definition: None, ..
            }
            | Error::AssertWithoutException
            | Error::UnknownHookFunction { .. } => None,
        }
    }
}

#[cfg(test)]
pub(crate) fn validate_module(
    module: &TypedModule,
    all_modules: &HashMap<EcoString, &TypedModule>,
    config: WebAssemblyConfig,
) -> Result<(), Error> {
    let line_numbers = LineNumbers::new("");
    let all_line_numbers = HashMap::new();
    let modules = program_modules(module, &[], all_modules);
    let generator = Generator::new(
        module,
        &line_numbers,
        &modules,
        all_modules,
        &all_line_numbers,
        config,
    );
    generator.validate_numeric_literals()
}

pub fn module(
    module: &TypedModule,
    line_numbers: &LineNumbers,
    all_modules: &HashMap<EcoString, &TypedModule>,
    all_line_numbers: &HashMap<EcoString, LineNumbers>,
    runtime: &[RuntimeModule],
    config: &WebAssemblyConfig,
) -> Result<Vec<u8>, Error> {
    let assert_function = match &config.assert {
        Some(assert) => Some(assert_function(assert, all_modules, config.failure)?),
        None => None,
    };
    let echo_function = hook("echo", &config.echo, all_modules, &echo_function_type())?;
    let inspect_function = hook(
        "inspect",
        &config.inspect,
        all_modules,
        &inspect_function_type(),
    )?;
    let start_function = hook("start", &config.start, all_modules, &start_function_type())?;
    let hooks = [&echo_function, &inspect_function, &start_function]
        .into_iter()
        .flatten()
        .collect_vec();
    // The `assert`s of the package of the program, but not those of the
    // module of the function, which would call it again without end.
    let wrapped: Vec<TypedModule> = match &assert_function {
        Some(function) => program_modules(module, &hooks, all_modules)
            .into_iter()
            .filter(|m| {
                m.type_info.package == module.type_info.package && m.name != *function.module()
            })
            .filter_map(|m| {
                let lines = all_line_numbers.get(&m.name)?;
                let mut wrapped = asserts::clone_module(m);
                asserts::wrap_asserts(&mut wrapped, function, lines).then_some(wrapped)
            })
            .collect(),
        None => vec![],
    };
    let mut all_modules: HashMap<EcoString, &TypedModule> = all_modules.clone();
    for wrapped_module in &wrapped {
        let _ = all_modules.insert(wrapped_module.name.clone(), wrapped_module);
    }
    let module = all_modules.get(&module.name).copied().unwrap_or(module);
    for runtime_module in runtime {
        let name = &runtime_module.module.name;
        if all_modules
            .insert(name.clone(), &runtime_module.module)
            .is_some()
        {
            return Err(Error::ReservedModuleName { name: name.clone() });
        }
    }
    let modules = program_modules(module, &hooks, &all_modules);
    let generator = || {
        let mut generator = Generator::new(
            module,
            line_numbers,
            &modules,
            &all_modules,
            all_line_numbers,
            config.clone(),
        );
        generator.runtime = runtime;
        generator.echo = echo_function.clone();
        generator.inspect = inspect_function.clone();
        generator.start = start_function.clone();
        generator
    };
    match generator().compile()? {
        Some(wasm) => Ok(wasm),
        // None of the functions of the host that the program declares is
        // called, so it is generated again without the host.
        None => {
            let mut generator = generator();
            generator.javascript_host = false;
            Ok(generator.compile()?.expect("a program without the host"))
        }
    }
}

/// The function of `assert = { module, function }`, which must have the
/// type `fn(String, String, Int, fn() -> Nil) -> Nil`.
fn assert_function(
    assert: &WasmFunction,
    all_modules: &HashMap<EcoString, &TypedModule>,
    failure: WasmFailure,
) -> Result<asserts::AssertFunction, Error> {
    if failure != WasmFailure::Exception {
        return Err(Error::AssertWithoutException);
    }
    let function = hook_function(
        "assert",
        assert,
        all_modules,
        &asserts::assert_function_type(),
    )?;
    Ok(asserts::AssertFunction::new(assert, function.location))
}

/// The modules of the program of `module`: `module`, the first one, the
/// modules of `hooks`, which the program may not import, and the modules that
/// these import, directly or not.
fn program_modules<'a>(
    module: &'a TypedModule,
    hooks: &[&HookFunction],
    all_modules: &HashMap<EcoString, &'a TypedModule>,
) -> Vec<&'a TypedModule> {
    let find = |name: &EcoString| -> &'a TypedModule {
        all_modules
            .get(name)
            .unwrap_or_else(|| panic!("module not found during code generation: {name}"))
    };
    let mut seen = HashSet::new();
    let mut program = vec![];
    let mut modules: Vec<_> = hooks.iter().map(|hook| find(&hook.module)).collect();
    modules.push(module);
    while let Some(module) = modules.pop() {
        if !seen.insert(&module.name) {
            continue;
        }
        program.push(module);
        modules.extend(
            module
                .definitions
                .imports
                .iter()
                // The prelude can be imported, but it is not a module of the
                // build.
                .filter(|import| import.module != PRELUDE_MODULE_NAME)
                .map(|import| find(&import.module)),
        );
    }
    program
}

struct Generator<'a> {
    pub(super) wasm_module: walrus::Module,
    memory: Option<MemoryId>,
    /// Links the functions of builtins-wasm into the module.
    linker: link::Linker,
    wasm_types: IndexMap<WasmType, TypeId>,
    /// The type ids of the custom types instantiations.
    custom_type_ids: HashMap<EcoString, CustomTypeId>,
    custom_type_definitions: Vec<CustomTypeDefinition>,
    types: HashMap<(EcoString, EcoString), CustomType>,
    variants: HashMap<(EcoString, EcoString), Variant>,
    /// The module and the name of each opaque custom type, see `dynamic`.
    opaque_types: HashSet<(EcoString, EcoString)>,
    local_functions: HashMap<SrcSpan, Rc<LocalFunction>>,
    specializations: Specializations,
    /// The closure singleton of each code function.
    closure_globals: HashMap<FunctionId, GlobalId>,
    /// The closure singleton of each function used as a value, by the
    /// qualified name of its type: an external with a generic signature has
    /// one function for all its types.
    function_closures: HashMap<(FunctionId, EcoString), GlobalId>,
    /// The closure code of each function used as a value, by the qualified
    /// name of its type and the number of its first params that are captures.
    adapters: HashMap<(FunctionId, EcoString, usize), FunctionId>,
    /// The closure type of each function type, by its qualified name, see
    /// `closure_type`.
    closure_types: HashMap<EcoString, TypeId>,
    /// Anonymous functions are named after the specialization that contains
    /// them, as their code depends on its substitution.
    specialization: u32,
    next_specialization: u32,
    builtins: HashMap<BuiltinFunction, FunctionId>,
    /// The indexes of the constructors with values of each custom type, by
    /// the qualified name of its representation, see `constructed`.
    constructed: HashMap<EcoString, HashSet<usize>>,
    /// The functions of constructors without values yet, by the qualified
    /// name of the representation of their type and the index of the
    /// constructor, see `get_function_constructor`.
    pending: HashMap<(EcoString, usize), Vec<PendingFunction<'a>>>,
    builtins_external: HashMap<BuiltinFunctionExternal, FunctionId>,
    /// The builtin of each function of `builtins_external`.
    builtins_external_ids: HashMap<FunctionId, BuiltinFunctionExternal>,
    /// The functions of builtins-wasm, by name.
    rust_functions: HashMap<EcoString, FunctionId>,
    main: Option<FunctionId>,
    /// The first error found while generating the code, see `val_type`.
    error: Option<Error>,
    /// Interned string literals and the global each one owns. Insertion
    /// ordered: `code_start` walks this map to lay out the data segments, so
    /// a `HashMap` here would make the emitted module differ between runs of
    /// the compiler over the same source.
    strings: IndexMap<EcoString, GlobalId>,
    /// The bit arrays of literals, see `bit_array_global`.
    bit_arrays: IndexMap<Bits, GlobalId>,
    /// `bit_array_from_bytes` of the runtime, once a bit array is used.
    bit_array_from_bytes: Option<FunctionId>,
    consts: Vec<WasmConst>,
    globals: Rc<RefCell<Vec<Id>>>,
    int: IntType,
    float: FloatType,
    bytes: BytesType,
    /// The bytes of bit arrays.
    words: WordsType,
    string: StringType,
    /// The `Cell` of the runtime, `(struct (field (mut i64)))`: an `Int`
    /// that can be changed.
    cell: TypeId,
    module: &'a TypedModule,
    /// The modules of the program, see `program_modules`.
    modules: &'a [&'a TypedModule],
    line_numbers: &'a LineNumbers,
    all_modules: &'a HashMap<EcoString, &'a TypedModule>,
    /// The functions of every module, by module and function name.
    functions: HashMap<(EcoString, EcoString), &'a TypedFunction>,
    all_line_numbers: &'a HashMap<EcoString, LineNumbers>,
    /// The modules of the runtime, see `runtime`.
    runtime: &'a [RuntimeModule],
    /// The module currently being compiled (may differ from self.module for imports).
    current_module_name: EcoString,
    /// The function currently being compiled, for the errors, see `panic`.
    current_function_name: EcoString,
    /// `_panic`, when it is called, see `panic`.
    panic: Option<FunctionId>,
    /// What a failure does, see `panic`.
    failure: WasmFailure,
    /// The tag of the exception of a failure, and the function that prints
    /// it and exits, with `failure = "exception"`, see `panic`.
    failure_tag: Option<walrus::TagId>,
    panic_exit: Option<FunctionId>,
    /// The global of `global_get` and `global_set`, see `global`.
    state_global: Option<GlobalId>,
    /// What an `Int` operation does when it overflows, and the functions
    /// that check the operations, see `overflow`.
    int_overflow: WasmIntOverflow,
    checked_int: HashMap<IntOperation, FunctionId>,
    /// What a call does when the stack has no room for it, and the globals
    /// of the depth of the calls and of its limit, see `stack`.
    stack_overflow: WasmStackOverflow,
    stack_limit: u32,
    stack_depth: Option<(GlobalId, GlobalId)>,
    /// The lines of the calls, and the name and the file of each function
    /// that has them, with `call_lines`, see `lines`.
    call_lines: Option<Rc<lines::CallLines>>,
    call_lines_functions: HashMap<FunctionId, (EcoString, EcoString)>,
    /// The function that each `echo` calls, see `expression_echo_hook`.
    echo: Option<HookFunction>,
    /// The function that `string.inspect` calls, see `function_inspect_hook`.
    inspect: Option<HookFunction>,
    /// The function that `_start` calls with `main`, see `code_command_start`.
    start: Option<HookFunction>,
    /// The function of `start`, used with the type of `main`, and the closure
    /// of `main` that `_start` passes to it.
    main_start: Option<(FunctionId, GlobalId)>,
    /// Whether the program runs in a JavaScript host, see `panic`: always
    /// with JavaScript strings, and otherwise when it calls a function of the
    /// host, which is guessed from the ones it declares and checked by
    /// `compile`.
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
        module: &'a TypedModule,
        line_numbers: &'a LineNumbers,
        modules: &'a [&'a TypedModule],
        all_modules: &'a HashMap<EcoString, &'a TypedModule>,
        all_line_numbers: &'a HashMap<EcoString, LineNumbers>,
        config: WebAssemblyConfig,
    ) -> Self {
        let call_lines = config.call_lines && !config.opt_level.is_enabled();
        let mut module_config = walrus::ModuleConfig::default();
        let _ = module_config.preserve_code_transform(call_lines);
        let mut wasm_module = walrus::Module::with_config(module_config);
        let linker = link::Linker::new(&mut wasm_module);
        let memory = Some(linker.memory());
        let bytes = BytesType::new(&mut wasm_module);
        let words = WordsType::new(&mut wasm_module);
        let cell = wasm_module.types.add_struct(vec![FieldType {
            element_type: StorageType::Val(ValType::I64),
            mutable: true,
        }]);
        wasm_module.types.get_mut(cell).name = Some("Cell".into());
        let string = StringType::new(&mut wasm_module, bytes, cell, config.string);
        let mut wasm_types = IndexMap::new();
        let _ = wasm_types.insert(BytesType::wasm_type(), bytes.index);
        let _ = wasm_types.insert(WordsType::wasm_type(), words.index);
        Generator {
            wasm_module,
            memory,
            linker,
            wasm_types,
            custom_type_ids: HashMap::new(),
            custom_type_definitions: Vec::new(),
            types: HashMap::new(),
            variants: HashMap::new(),
            opaque_types: HashSet::new(),
            local_functions: HashMap::new(),
            specializations: Specializations::default(),
            closure_globals: HashMap::new(),
            function_closures: HashMap::new(),
            adapters: HashMap::new(),
            closure_types: HashMap::new(),
            specialization: 0,
            next_specialization: 0,
            builtins: HashMap::new(),
            constructed: HashMap::new(),
            pending: HashMap::new(),
            builtins_external: HashMap::new(),
            builtins_external_ids: HashMap::new(),
            rust_functions: HashMap::new(),
            main: None,
            error: None,
            strings: IndexMap::new(),
            bit_arrays: IndexMap::new(),
            bit_array_from_bytes: None,
            consts: vec![],
            globals: Rc::default(),
            int: match config.int {
                WasmInt::I32 => IntType::I32,
                WasmInt::I64 => IntType::I64,
            },
            float: match config.float {
                WasmFloat::F32 => FloatType::F32,
                WasmFloat::F64 => FloatType::F64,
            },
            bytes,
            words,
            string,
            cell,
            module,
            modules,
            line_numbers,
            all_modules,
            functions: iter::once(module)
                .chain(all_modules.values().copied())
                .flat_map(|module| {
                    module.definitions.functions.iter().map(|function| {
                        (
                            (module.name.clone(), function_name(function).clone()),
                            function,
                        )
                    })
                })
                .collect(),
            all_line_numbers,
            runtime: &[],
            current_module_name: module.name.clone(),
            current_function_name: EcoString::new(),
            panic: None,
            failure: config.failure,
            failure_tag: None,
            panic_exit: None,
            state_global: None,
            int_overflow: config.int_overflow,
            checked_int: HashMap::new(),
            stack_overflow: config.stack_overflow,
            stack_limit: config.stack_limit,
            stack_depth: None,
            call_lines: call_lines.then(Rc::default),
            call_lines_functions: HashMap::new(),
            echo: None,
            inspect: None,
            start: None,
            main_start: None,
            javascript_host: config.string == WasmString::JsString
                || modules
                    .iter()
                    // The runtime declares the functions of the host it uses
                    .filter(|module| module.type_info.package != RUNTIME_PACKAGE)
                    .any(|module| {
                        module
                            .definitions
                            .functions
                            .iter()
                            .filter_map(|function| function.external_webassembly.as_ref())
                            .any(|(external_module, _, _)| {
                                ExternalModule::of(external_module, &module.type_info.package)
                                    == ExternalModule::JavaScript
                            })
                    }),
            calls_host: false,
            imports_environment: false,
        }
    }

    /// The package of the module `module` of the program or of the runtime.
    fn module_package(&self, module: &EcoString) -> &'a str {
        if let Some(module) = self.all_modules.get(module) {
            return &module.type_info.package;
        }
        if self
            .runtime
            .iter()
            .any(|runtime| &runtime.module.name == module)
        {
            return RUNTIME_PACKAGE;
        }
        &self.module.type_info.package
    }

    /// The path of the source file of `module`, relative to its package.
    pub(super) fn source_file(&self, module: &EcoString) -> EcoString {
        let origin = self
            .all_modules
            .get(module)
            .copied()
            .unwrap_or(self.module)
            .type_info
            .origin;
        ecow::eco_format!("{}/{module}.gleam", origin.folder_name())
    }

    /// The module of the code that is being compiled and the line of the
    /// offset `start` of it.
    fn source_location(&self, start: u32) -> (EcoString, u32) {
        let (module, lines) = self.current_lines();
        (module.clone(), lines.line_number(start))
    }

    /// The module of the code that is being compiled, with its lines.
    fn current_lines(&self) -> (&EcoString, &LineNumbers) {
        let name = &self.current_module_name;
        let runtime = || self.runtime.iter().find(|m| m.module.name == *name);
        if let Some(lines) = self.all_line_numbers.get(name) {
            (name, lines)
        } else if let Some(runtime_module) = runtime() {
            (name, &runtime_module.line_numbers)
        } else {
            (&self.module.name, self.line_numbers)
        }
    }

    /// The program, or `None` when it was generated for a JavaScript host,
    /// which `javascript_host` guesses from the functions of the host that
    /// it declares, but it does not call any.
    fn compile(mut self) -> Result<Option<Vec<u8>>, Error> {
        let start = self.generate()?;
        if self.javascript_host && !matches!(self.string, StringType::Js(_)) && !self.calls_host {
            return Ok(None);
        }
        self.wasm_module.name = Some(self.module.name.to_string());
        self.wasm_module.start = Some(start);
        if self.imports_environment {
            self.linker.export_memory(&mut self.wasm_module);
        }
        self.add_lines_section();
        let link = self.linker.eliminate_dead_code(&mut self.wasm_module);
        liveness::clear_dead_locals(&mut self.wasm_module);
        Ok(Some(link::emit(&mut self.wasm_module, link)))
    }

    fn generate(&mut self) -> Result<FunctionId, Error> {
        // Validate all numeric literals fit in the target types before codegen.
        self.validate_numeric_literals()?;

        // External types, like I32, must come first because of the external function type checking.
        // Externals functions come first because of the indexes in the builtin wasm file.
        // The types of the runtime come before them too, as an external of
        // the runtime is checked with its types, like the `Bits` of a
        // `BitArray`.
        self.types_external()?;
        self.types_prelude();
        self.types_runtime();
        self.functions_external()?;
        self.types();
        self.constants();
        self.functions();
        let constants = self.function_constants();
        let start = self.function_start(constants);
        match self.error.take() {
            Some(error) => Err(error),
            None => Ok(start),
        }
    }

    /// `assert value`, whose error has the values of the operands of `value`,
    /// like on JavaScript: the arguments of a call and the operands of a
    /// binary operator, which are stored in locals before the operation.
    /// The operands of `&&` and `||` are known by the one that failed.
    fn assert(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: &Scope,
        locals: &Locals,
        assert: &crate::ast::Assert<TypedExpr>,
    ) {
        let value = &assert.value;
        assert!(value.type_().is_bool());
        let fail = |this: &mut Self, instructions: &mut Instructions<'_, '_>, kind| {
            this.panic(
                instructions,
                locals,
                scope.clone(),
                Failure::Assert { value, kind },
                assert.location.start,
                assert.message.as_ref(),
            );
        };
        let asserted = |expression, value| Asserted { expression, value };
        let operand = |expression: &TypedExpr| {
            if expression.is_var() {
                AssertedValue::Var
            } else {
                AssertedValue::Local(locals.for_asserted(expression))
            }
        };
        let kind = match value {
            TypedExpr::BinOp {
                operator: BinOp::And,
                left,
                right,
                ..
            } => {
                // block outer
                //   block short
                //     left; br_if.eqz short
                //     right; if { true; br outer }
                //     fail, left true and right false
                //   end
                //   fail, left false and right unevaluated
                // end
                let _ = instructions.block_(BOOL_VALTYPE, |outer| {
                    let outer_id = outer.id();
                    let _ = outer.block_(InstrSeqType::Simple(None), |short| {
                        let short_id = short.id();
                        let _ = short
                            .expression(self, locals, scope.clone(), left)
                            .i32_eqz()
                            .br_if(short_id)
                            .expression(self, locals, scope.clone(), right)
                            .if_(InstrSeqType::Simple(None), |then_s| {
                                let _ = then_s.bool_const(true).br(outer_id);
                            });
                        let kind = AssertKind::BinaryOperator {
                            operator: BinOp::And.name(),
                            left: asserted(left, AssertedValue::Bool(true)),
                            right: asserted(right, AssertedValue::Bool(false)),
                        };
                        fail(self, short, kind);
                    });
                    let kind = AssertKind::BinaryOperator {
                        operator: BinOp::And.name(),
                        left: asserted(left, AssertedValue::Bool(false)),
                        right: asserted(right, AssertedValue::Unevaluated),
                    };
                    fail(self, outer, kind);
                });
                return;
            }
            TypedExpr::BinOp {
                operator: BinOp::Or,
                left,
                right,
                ..
            } => {
                let _ = instructions.expression(self, locals, scope.clone(), value);
                AssertKind::BinaryOperator {
                    operator: BinOp::Or.name(),
                    left: asserted(left, AssertedValue::Bool(false)),
                    right: asserted(right, AssertedValue::Bool(false)),
                }
            }
            TypedExpr::BinOp {
                location,
                operator,
                operator_start,
                type_,
                left,
                right,
            } => {
                let mut scope = scope.clone();
                let left_var = self.asserted_operand(instructions, locals, &mut scope, left);
                let right_var = self.asserted_operand(instructions, locals, &mut scope, right);
                let operation = TypedExpr::BinOp {
                    location: *location,
                    operator: *operator,
                    operator_start: *operator_start,
                    type_: type_.clone(),
                    left: Box::new(left_var),
                    right: Box::new(right_var),
                };
                let _ = instructions.expression(self, locals, scope, &operation);
                AssertKind::BinaryOperator {
                    operator: operator.name(),
                    left: asserted(left, operand(left)),
                    right: asserted(right, operand(right)),
                }
            }
            TypedExpr::Call { fun, arguments, .. } => {
                let mut scope = scope.clone();
                let arguments_vars: Vec<_> = arguments
                    .iter()
                    .map(|argument| CallArg {
                        label: argument.label.clone(),
                        location: argument.location,
                        value: self.asserted_operand(
                            instructions,
                            locals,
                            &mut scope,
                            &argument.value,
                        ),
                        implicit: argument.implicit,
                    })
                    .collect();
                self.expression_call(locals, scope, instructions, fun, &arguments_vars, false);
                AssertKind::FunctionCall(
                    arguments
                        .iter()
                        .map(|argument| asserted(&argument.value, operand(&argument.value)))
                        .collect(),
                )
            }
            TypedExpr::Int { .. }
            | TypedExpr::Float { .. }
            | TypedExpr::String { .. }
            | TypedExpr::Block { .. }
            | TypedExpr::Pipeline { .. }
            | TypedExpr::Var { .. }
            | TypedExpr::Fn { .. }
            | TypedExpr::List { .. }
            | TypedExpr::Case { .. }
            | TypedExpr::RecordAccess { .. }
            | TypedExpr::PositionalAccess { .. }
            | TypedExpr::ModuleSelect { .. }
            | TypedExpr::Tuple { .. }
            | TypedExpr::TupleIndex { .. }
            | TypedExpr::Todo { .. }
            | TypedExpr::Panic { .. }
            | TypedExpr::Echo { .. }
            | TypedExpr::BitArray { .. }
            | TypedExpr::RecordUpdate { .. }
            | TypedExpr::NegateBool { .. }
            | TypedExpr::NegateInt { .. }
            | TypedExpr::Invalid { .. } => {
                let _ = instructions.expression(self, locals, scope.clone(), value);
                AssertKind::Expression(asserted(value, AssertedValue::Bool(false)))
            }
        };
        let _ = instructions.if_else(
            BOOL_VALTYPE,
            |then_s| {
                let _ = then_s.bool_const(true);
            },
            |else_s| fail(self, else_s, kind),
        );
    }

    /// Evaluates the operand `operand` of an asserted expression to its local,
    /// see `Locals::for_asserted`, and gives a variable of it in `scope`. A
    /// variable is its own.
    fn asserted_operand(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        locals: &Locals,
        scope: &mut Scope,
        operand: &TypedExpr,
    ) -> TypedExpr {
        if operand.is_var() {
            return operand.clone();
        }
        let local = locals.for_asserted(operand);
        let _ = instructions
            .expression(self, locals, scope.clone(), operand)
            .local_set(local);
        let name: EcoString = ecow::eco_format!("asserted@{}", operand.location().start);
        *scope = scope.insert_local(name.clone(), local);
        let location = operand.location();
        TypedExpr::Var {
            location,
            constructor: ValueConstructor::local_variable(
                location,
                VariableOrigin {
                    syntax: VariableSyntax::Generated,
                    declaration: VariableDeclaration::Generated,
                },
                operand.type_(),
            ),
            name,
        }
    }

    fn expression_echo(
        &mut self,
        locals: &Locals,
        scope: &Scope,
        instructions: &mut Instructions<'_, '_>,
        echo: &TypedExpr,
        expression: &Option<Box<TypedExpr>>,
        message: &Option<Box<TypedExpr>>,
    ) {
        // An `echo` in the module of the function would call it again
        // without end.
        if let Some(hook) = self.echo.clone()
            && hook.module != self.current_module_name
        {
            return self.expression_echo_hook(
                locals,
                scope,
                instructions,
                echo,
                expression,
                message,
                &hook,
            );
        }
        let print = self.rust_function(PRINT);
        let arena_mark = self.rust_function(ARENA_MARK);
        let string_to_memory =
            self.get_function_builtin_external(BuiltinFunctionExternal::StringToMemory);
        let (module, line) = self.source_location(echo.location().start);
        let file = self.source_file(&module);
        let suffix = if message.is_some() { ' ' } else { '\n' };
        // Grey, like in the other targets
        let string_index =
            self.string_index(&format!("\u{1b}[90m{file}:{line}\u{1b}[39m{suffix}").into());

        let (dest, expr) = locals.for_echo(echo);

        let expr = match expr {
            Ok(expr) => expr,
            Err(name) => self.var_id(scope, name, &echo.type_()).local_id(),
        };

        if let Some(expression) = expression {
            let _ = instructions.expression(self, locals, scope.clone(), expression);
        } else {
            // `|> echo` prints the value of the previous step
            let previous = scope
                .find_local(&PIPE_VARIABLE.into())
                .expect("echo with no previous step in a pipe");
            let _ = instructions.local_get(previous);
        }
        let _ = instructions.local_set(expr);
        // The message is computed before writing to the memory, which it
        // can use, like `inspect` does.
        let message = message.as_ref().map(|message| {
            let local = self.wasm_local(self.string.val_type());
            let _ = instructions
                .expression(self, locals, scope.clone(), message)
                .local_set(local);
            local
        });
        let _ = instructions
            // write the module name and line number
            .global_as_non_null(string_index)
            .call(arena_mark)
            .local_tee(dest)
            .call(string_to_memory)
            // update end
            .local_get(dest)
            .i32_add()
            .local_set(dest);

        if let Some(message) = message {
            let _ = instructions
                .local_get(message)
                .local_get(dest)
                .call(string_to_memory)
                // update end
                .local_get(dest)
                .i32_add()
                .local_tee(dest)
                // add new line
                .byte_store(b'\n')
                .i32_inc(dest);
        }

        let _ = instructions
            .local_get(expr)
            .local_get(dest)
            .call(self.function_repr(&echo.type_()))
            // update end
            .local_get(dest)
            .i32_add()
            .local_tee(dest)
            // add new line
            .byte_store(b'\n')
            .i32_inc(dest)
            // call print
            .i32_const(STDERR)
            .call(arena_mark)
            .local_get(dest)
            .call(arena_mark)
            .i32_sub()
            .call(print)
            .drop()
            // recover expression value
            .local_get(expr);
    }

    /// `echo` with `echo = { module, function }`, the call of the function
    /// with the file, the line, the message and the value as `Dynamic`. The
    /// value of the `echo` is the value of its expression.
    #[allow(clippy::too_many_arguments)]
    fn expression_echo_hook(
        &mut self,
        locals: &Locals,
        scope: &Scope,
        instructions: &mut Instructions<'_, '_>,
        echo: &TypedExpr,
        expression: &Option<Box<TypedExpr>>,
        message: &Option<Box<TypedExpr>>,
        hook: &HookFunction,
    ) {
        let (module, line) = self.source_location(echo.location().start);
        let file = self.string_index(&self.source_file(&module));
        let type_ = echo.type_();
        let expr = match locals.for_echo(echo).1 {
            Ok(expr) => expr,
            Err(name) => self.var_id(scope, name, &type_).local_id(),
        };
        if let Some(expression) = expression {
            let _ = instructions.expression(self, locals, scope.clone(), expression);
        } else {
            let previous = scope
                .find_local(&PIPE_VARIABLE.into())
                .expect("echo with no previous step in a pipe");
            let _ = instructions.local_get(previous);
        }
        let _ = instructions
            .local_set(expr)
            .global_as_non_null(file)
            .int_const(&BigInt::from(line));
        let (params, _) = hook.type_.fn_types().expect("echo function type");
        let option = params
            .get(2)
            .cloned()
            .expect("the message of the echo function");
        match message {
            Some(message) => {
                let some = self.variant_constructor(
                    vec![type_::string()],
                    option,
                    self.variant_expect(OPTION_MODULE.into(), "Some".into()),
                );
                let _ = instructions
                    .expression(self, locals, scope.clone(), message)
                    .call(some);
            }
            None => {
                let none = self.variant_constructor(
                    vec![],
                    option,
                    self.variant_expect(OPTION_MODULE.into(), "None".into()),
                );
                let _ = instructions.call(none);
            }
        }
        let cast = self.function_dynamic_cast(&type_);
        let function = self
            .function_imported(&hook.module, &hook.name, &hook.type_)
            .func_id();
        let _ = instructions
            .local_get(expr)
            .call(cast)
            .call(function)
            .drop()
            .local_get(expr);
    }

    pub(super) fn wasm_local(&mut self, val_type: ValType) -> LocalId {
        self.wasm_module.locals.add(val_type)
    }
}

impl Generator<'_> {
    /// The checked operation of `operator` with the divisor `right`, or
    /// `None` when it does not overflow or the module does not check.
    fn checked_int_bin_op(&self, operator: &BinOp, right: &TypedExpr) -> Option<IntOperation> {
        if !self.checks_int_overflow() {
            return None;
        }
        match operator {
            BinOp::AddInt => Some(IntOperation::Add),
            BinOp::SubInt => Some(IntOperation::Sub),
            BinOp::MultInt => Some(IntOperation::Mul),
            BinOp::DivInt if !divisor_is_safe(operator, right) => Some(IntOperation::Div),
            BinOp::DivInt
            | BinOp::RemainderInt
            | BinOp::And
            | BinOp::Or
            | BinOp::Eq
            | BinOp::NotEq
            | BinOp::LtInt
            | BinOp::LtEqInt
            | BinOp::GtInt
            | BinOp::GtEqInt
            | BinOp::AddFloat
            | BinOp::SubFloat
            | BinOp::MultFloat
            | BinOp::DivFloat
            | BinOp::LtFloat
            | BinOp::LtEqFloat
            | BinOp::GtFloat
            | BinOp::GtEqFloat
            | BinOp::Concatenate => None,
        }
    }

    /// `[Int Int] -> [Int]`: `operation` of a guard, checked at the guard
    /// when the module checks, and `modular` otherwise.
    fn guard_int_operation(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        operation: IntOperation,
        guard: &TypedClauseGuard,
        modular: impl FnOnce(&mut Instructions<'_, '_>),
    ) {
        if self.checks_int_overflow() {
            self.checked_int_operation(instructions, operation, guard.location().start);
        } else {
            modular(instructions);
        }
    }
}

/// Whether `divisor` is a literal for which the wasm instruction of
/// `operator` gives the Gleam result: not 0, which gives 0 instead of
/// trapping (or an infinity), nor -1 for `/`, as `MIN / -1` wraps.
fn divisor_is_safe(operator: &BinOp, divisor: &TypedExpr) -> bool {
    match (operator, divisor) {
        (BinOp::DivInt, TypedExpr::Int { int_value, .. }) => {
            *int_value != 0.into() && *int_value != (-1).into()
        }
        (BinOp::RemainderInt, TypedExpr::Int { int_value, .. }) => *int_value != 0.into(),
        // Also not 0 as an `f32`.
        (BinOp::DivFloat, TypedExpr::Float { float_value, .. }) => {
            float_value.value() as f32 != 0.0
        }
        _ => false,
    }
}
