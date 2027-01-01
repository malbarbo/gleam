// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

use std::collections::HashMap;
use std::sync::atomic::{AtomicU64, Ordering};

use crate::{
    analyse::TargetSupport,
    ast::TypedModule,
    build::{Origin, Target},
    config::{PackageConfig, WasmFloat, WasmInt, WebAssemblyConfig},
    type_::PRELUDE_MODULE_NAME,
    uid::UniqueIdGenerator,
    warning::{TypeWarningEmitter, WarningEmitter},
};
use camino::Utf8PathBuf;
use ecow::EcoString;
use src_span::LineNumbers;

static TEST_COUNTER: AtomicU64 = AtomicU64::new(0);

/// A name for the files of a test that no other test uses, even one of
/// another process running at the same time.
pub fn unique_name(prefix: &str) -> String {
    let id = TEST_COUNTER.fetch_add(1, Ordering::Relaxed);
    format!("{prefix}_{}_{id}", std::process::id())
}

/// The name of the module of a test.
const MAIN_MODULE: &str = "my/mod";

/// The package of the module of a test: the standard library, which reaches
/// the builtins, so the tests can declare them.
pub const TEST_PACKAGE: &str = crate::STDLIB_PACKAGE_NAME;

/// A module with the type `Dynamic` and its functions written over
/// `dynamic_view`, which opens one level of a value.
const DYNAMIC: &str = r#"
@external(webassembly, "builtins", "Dynamic")
pub type Dynamic

@external(webassembly, "builtins", "dynamic_cast")
pub fn cast(a: anything) -> Dynamic

@external(webassembly, "builtins", "dynamic_unsafe_cast")
pub fn unsafe_cast(data: Dynamic) -> anything

@external(webassembly, "builtins", "dynamic_view")
pub fn view(
  data: Dynamic,
  int: fn(Int) -> v,
  float: fn(Float) -> v,
  string: fn(String) -> v,
  bool: fn(Bool) -> v,
  nil: v,
  bit_array: fn(BitArray) -> v,
  utf_codepoint: fn(UtfCodepoint) -> v,
  tuple: fn(fn() -> List(Dynamic)) -> v,
  list: fn(List(Dynamic)) -> v,
  dict: fn(fn() -> Result(#(Dynamic, Dynamic, Dynamic), Nil)) -> v,
  record: fn(String, String, String, List(String), List(Dynamic), Bool) -> v,
  function: fn(Int) -> v,
  external: fn(String, String) -> v,
) -> v

pub type Value {
  Int(Int)
  String(String)
  BitArray(BitArray)
  /// A list or a tuple.
  Items(kind: String, items: List(Dynamic))
  /// Another kind, without its value.
  Other(kind: String)
}

pub fn open(data: Dynamic) -> Value {
  view(
    data,
    Int,
    fn(_) { Other("Float") },
    String,
    fn(_) { Other("Bool") },
    Other("Nil"),
    BitArray,
    fn(_) { Other("UtfCodepoint") },
    fn(items) { Items("Tuple", items()) },
    Items("List", _),
    fn(_) { Other("Dict") },
    fn(_, _, _, _, _, _) { Other("Record") },
    fn(_) { Other("Function") },
    fn(_, _) { Other("External") },
  )
}

pub fn kind(data: Dynamic) -> String {
  case open(data) {
    Int(_) -> "Int"
    String(_) -> "String"
    BitArray(_) -> "BitArray"
    Items(kind:, ..) | Other(kind:) -> kind
  }
}

pub fn int(data: Dynamic) -> Result(Int, Nil) {
  case open(data) {
    Int(value) -> Ok(value)
    _ -> Error(Nil)
  }
}

pub fn string(data: Dynamic) -> Result(String, Nil) {
  case open(data) {
    String(value) -> Ok(value)
    _ -> Error(Nil)
  }
}

pub fn bit_array(data: Dynamic) -> Result(BitArray, Nil) {
  case open(data) {
    BitArray(value) -> Ok(value)
    _ -> Error(Nil)
  }
}

pub fn items(data: Dynamic) -> Result(List(Dynamic), Nil) {
  case open(data) {
    Items(items:, ..) -> Ok(items)
    _ -> Error(Nil)
  }
}
"#;

/// A module that catches a failure and opens it, with the module `dynamic`.
const FAILURE: &str = r#"
import dynamic.{type Dynamic}

@external(webassembly, "builtins", "Failure")
type Raised

@external(webassembly, "builtins", "Asserted")
type Asserted

pub type Failure {
  Failure(
    cause: Cause,
    file: String,
    module: String,
    function: String,
    line: Int,
    message: Result(String, Nil),
  )
}

pub type Cause {
  Panic
  Todo
  LetAssert(value: Dynamic)
  BinaryOperator(operator: String, left: Operand, right: Operand)
  FunctionCall(arguments: List(Operand))
  Expression(expression: Operand)
  IntOverflow
  StackOverflow
}

pub type Operand {
  Evaluated(value: Dynamic, is_literal: Bool)
  Unevaluated
}

@external(webassembly, "builtins", "failure_catch")
fn catch_raised(run: fn() -> a) -> Result(a, Raised)

@external(webassembly, "builtins", "failure_view")
fn view(
  failure: Raised,
  panicked: c,
  todo_: c,
  let_assert: fn(Dynamic) -> c,
  binary_operator: fn(String, Asserted, Asserted) -> c,
  function_call: fn(List(Asserted)) -> c,
  expression: fn(Asserted) -> c,
  int_overflow: c,
  stack_overflow: c,
  with: fn(c, String, String, String, Int, Result(String, Nil)) -> v,
) -> v

@external(webassembly, "builtins", "asserted_view")
fn asserted_view(asserted: Asserted, evaluated: fn(Dynamic, Bool) -> v, unevaluated: v) -> v

pub fn catch(run: fn() -> a) -> Result(a, Failure) {
  case catch_raised(run) {
    Ok(value) -> Ok(value)
    Error(raised) ->
      Error(view(
        raised,
        Panic,
        Todo,
        LetAssert,
        fn(operator, left, right) {
          BinaryOperator(operator, operand(left), operand(right))
        },
        fn(arguments) { FunctionCall(operands(arguments)) },
        fn(expression) { Expression(operand(expression)) },
        IntOverflow,
        StackOverflow,
        Failure,
      ))
  }
}

fn operand(asserted: Asserted) -> Operand {
  asserted_view(asserted, Evaluated, Unevaluated)
}

fn operands(asserted: List(Asserted)) -> List(Operand) {
  case asserted {
    [] -> []
    [first, ..rest] -> [operand(first), ..operands(rest)]
  }
}
"#;

/// The JavaScript of `env.wasm_try`, which returns 1 when a stack overflow ended
/// the call.
const WASM_TRY: &str = r#"
function wasm_try(f, x) {
  try {
    f(x);
    return 0;
  } catch (error) {
    if (error instanceof RangeError) return 1;
    throw error;
  }
}
"#;

/// The module `failure`, and the one that it imports.
fn failure_modules() -> Vec<(&'static str, &'static str, &'static str)> {
    vec![
        (TEST_PACKAGE, "dynamic", DYNAMIC),
        (TEST_PACKAGE, "failure", FAILURE),
    ]
}

/// The configuration with `int` and `float`, the defaults otherwise.
pub fn wasm_config(int: WasmInt, float: WasmFloat) -> WebAssemblyConfig {
    WebAssemblyConfig {
        int,
        float,
        ..WebAssemblyConfig::default()
    }
}

pub fn compile(
    src: &str,
    deps: Vec<(&str, &str, &str)>,
) -> (TypedModule, HashMap<EcoString, TypedModule>) {
    compile_in(TEST_PACKAGE, src, deps)
}

/// Like `compile`, with the module in `package`.
pub fn compile_in(
    package: &str,
    src: &str,
    deps: Vec<(&str, &str, &str)>,
) -> (TypedModule, HashMap<EcoString, TypedModule>) {
    let mut modules = imbl::HashMap::new();
    let ids = UniqueIdGenerator::new();
    let _ = modules.insert(
        PRELUDE_MODULE_NAME.into(),
        crate::type_::build_prelude(&ids),
    );
    let direct_dependencies = deps
        .iter()
        .map(|(package, _, _)| ((*package).into(), ()))
        .collect();
    let mut infer = |package: &str, name: &str, src: &str, target_support| {
        let parsed = crate::parse::parse_module(
            Utf8PathBuf::from("test/path"),
            src,
            &WarningEmitter::null(),
        )
        .expect("syntax error");
        let mut ast = parsed.module;
        ast.name = name.into();
        let config = PackageConfig {
            name: package.into(),
            ..Default::default()
        };
        let module = crate::analyse::ModuleAnalyzerConstructor::<()> {
            target: Target::WebAssembly,
            ids: &ids,
            origin: Origin::Src,
            importable_modules: &modules,
            warnings: &TypeWarningEmitter::null(),
            direct_dependencies: &direct_dependencies,
            dev_dependencies: &std::collections::HashSet::new(),
            target_support,
            package_config: &config,
        }
        .infer_module(ast, LineNumbers::new(src), "src/module.gleam".into())
        .expect("should successfully infer");
        let _ = modules.insert(name.into(), module.type_info.clone());
        module
    };

    // The module of a hook may import the module of the program.
    let (after, before): (Vec<_>, Vec<_>) = deps
        .into_iter()
        .partition(|(_, _, src)| src.contains("import my/mod\n"));
    let mut dep_modules = HashMap::new();
    for (package, name, src) in before {
        let dep = infer(package, name, src, TargetSupport::Enforced);
        let _ = dep_modules.insert(name.into(), dep);
    }
    let module = infer(package, MAIN_MODULE, src, TargetSupport::NotEnforced);
    for (package, name, src) in after {
        let dep = infer(package, name, src, TargetSupport::Enforced);
        let _ = dep_modules.insert(name.into(), dep);
    }

    (module, dep_modules)
}

pub fn compile_wasm(src: &str, deps: Vec<(&str, &str, &str)>) -> Vec<u8> {
    compile_wasm_with_config(src, deps, WebAssemblyConfig::default())
}

pub fn compile_wasm_with_config(
    src: &str,
    deps: Vec<(&str, &str, &str)>,
    config: WebAssemblyConfig,
) -> Vec<u8> {
    compile_wasm_in(TEST_PACKAGE, src, deps, config)
}

/// Like `compile_wasm_with_config`, with the module in `package`.
pub fn compile_wasm_in(
    package: &str,
    src: &str,
    deps: Vec<(&str, &str, &str)>,
    config: WebAssemblyConfig,
) -> Vec<u8> {
    codegen_in(package, src, deps, config).expect("wasm codegen failed")
}

fn codegen_in(
    package: &str,
    src: &str,
    deps: Vec<(&str, &str, &str)>,
    config: WebAssemblyConfig,
) -> Result<Vec<u8>, crate::webassembly::Error> {
    let lines = all_line_numbers(src, &deps);
    let (module, dep_modules) = compile_in(package, src, deps);
    codegen(&module, &dep_modules, &lines, &config)
}

/// The lines of the module `src` and of the modules `deps`.
fn all_line_numbers(src: &str, deps: &[(&str, &str, &str)]) -> HashMap<EcoString, LineNumbers> {
    deps.iter()
        .map(|(_, name, src)| (*name, *src))
        .chain([(MAIN_MODULE, src)])
        .map(|(name, src)| (name.into(), LineNumbers::new(src)))
        .collect()
}

/// Whether the machine `Int` is not the one of the program, see `ints`. With the
/// variable `GLEAM_WASM_TWO_INTS`, a program of `Int`s of 32 bits has machine
/// ones of 64, so the module is not valid when the backend takes one for the
/// other.
pub fn has_two_ints() -> bool {
    std::env::var_os("GLEAM_WASM_TWO_INTS").is_some()
}

/// Whether every program has the layout of the one of a session, see
/// `unions::NullVariant`, with the variable `GLEAM_WASM_SESSION_LAYOUT`.
pub fn has_session_layout() -> bool {
    std::env::var_os("GLEAM_WASM_SESSION_LAYOUT").is_some()
}

fn codegen(
    module: &TypedModule,
    dep_modules: &HashMap<EcoString, TypedModule>,
    lines: &HashMap<EcoString, LineNumbers>,
    config: &WebAssemblyConfig,
) -> Result<Vec<u8>, crate::webassembly::Error> {
    codegen_session(module, dep_modules, lines, config, None).map(|generated| generated.wasm)
}

/// Like `codegen`, for a program of `session`.
fn codegen_session(
    module: &TypedModule,
    dep_modules: &HashMap<EcoString, TypedModule>,
    lines: &HashMap<EcoString, LineNumbers>,
    config: &WebAssemblyConfig,
    session: Option<&crate::webassembly::Session<'_>>,
) -> Result<crate::webassembly::Generated, crate::webassembly::Error> {
    let mut all_modules: HashMap<_, _> = dep_modules
        .iter()
        .map(|(name, m)| (name.clone(), m))
        .collect();
    let _ = all_modules.insert(module.name.clone(), module);
    crate::webassembly::module(
        module,
        &all_modules,
        lines,
        &crate::webassembly::runtime_modules(),
        config,
        session,
    )
}

/// The subsections of the name section of the wasm binary.
fn name_subsections(wasm_bytes: &[u8]) -> Vec<wasmparser::Name<'_>> {
    let mut subsections = vec![];
    for payload in wasmparser::Parser::new(0).parse_all(wasm_bytes) {
        if let wasmparser::Payload::CustomSection(section) = payload.expect("valid wasm")
            && let wasmparser::KnownCustom::Name(name_section) = section.as_known()
        {
            for subsection in name_section {
                subsections.push(subsection.expect("valid wasm"));
            }
        }
    }
    subsections
}

/// The index and the name of each item of `names`.
fn indexed_names(names: wasmparser::NameMap<'_>) -> impl Iterator<Item = (u32, String)> {
    names.into_iter().map(|naming| {
        let naming = naming.expect("valid wasm");
        (naming.index, naming.name.to_string())
    })
}

/// The index and the name of the types in the wasm binary.
fn indexed_type_names(wasm_bytes: &[u8]) -> Vec<(u32, String)> {
    let mut types = vec![];
    for subsection in name_subsections(wasm_bytes) {
        if let wasmparser::Name::Type(names) = subsection {
            types.extend(indexed_names(names));
        }
    }
    types
}

/// The index and the name of the functions in the wasm binary.
fn indexed_function_names(wasm_bytes: &[u8]) -> Vec<(u32, String)> {
    let mut functions = vec![];
    for subsection in name_subsections(wasm_bytes) {
        if let wasmparser::Name::Function(names) = subsection {
            functions.extend(indexed_names(names));
        }
    }
    functions
}

/// The names of the types in the wasm binary.
pub fn wasm_type_names(wasm_bytes: &[u8]) -> Vec<String> {
    let names = indexed_type_names(wasm_bytes).into_iter();
    names.map(|(_, name)| name).collect()
}

/// The number of fields of each named struct type of the wasm binary.
pub fn wasm_struct_fields(wasm_bytes: &[u8]) -> HashMap<String, usize> {
    let mut types = vec![];
    for payload in wasmparser::Parser::new(0).parse_all(wasm_bytes) {
        if let wasmparser::Payload::TypeSection(reader) = payload.expect("valid wasm") {
            for group in reader {
                for type_ in group.expect("valid wasm").types() {
                    let fields = match &type_.composite_type.inner {
                        wasmparser::CompositeInnerType::Struct(struct_) => {
                            Some(struct_.fields.len())
                        }
                        wasmparser::CompositeInnerType::Func(_)
                        | wasmparser::CompositeInnerType::Array(_)
                        | wasmparser::CompositeInnerType::Cont(_) => None,
                    };
                    types.push(fields);
                }
            }
        }
    }
    indexed_type_names(wasm_bytes)
        .into_iter()
        .filter_map(|(index, name)| Some((name, (*types.get(index as usize)?)?)))
        .collect()
}

/// The names of the functions in the wasm binary.
pub fn wasm_function_names(wasm_bytes: &[u8]) -> Vec<String> {
    let names = indexed_function_names(wasm_bytes).into_iter();
    names.map(|(_, name)| name).collect()
}

/// The exports of the wasm binary, as `(name, kind, index)`.
pub fn wasm_exports(wasm_bytes: &[u8]) -> Vec<(String, wasmparser::ExternalKind, u32)> {
    let mut exports = vec![];
    for payload in wasmparser::Parser::new(0).parse_all(wasm_bytes) {
        if let wasmparser::Payload::ExportSection(reader) = payload.expect("valid wasm") {
            for export in reader {
                let export = export.expect("valid wasm");
                exports.push((export.name.to_string(), export.kind, export.index));
            }
        }
    }
    exports
}

/// The function imports of the wasm binary, as `(module, name)`.
pub fn wasm_function_imports(wasm_bytes: &[u8]) -> Vec<(String, String)> {
    wasm_imports(wasm_bytes, |type_| {
        matches!(type_, wasmparser::TypeRef::Func(_))
    })
}

/// The global imports of the wasm binary, as `(module, name)`.
pub fn wasm_global_imports(wasm_bytes: &[u8]) -> Vec<(String, String)> {
    wasm_imports(wasm_bytes, |type_| {
        matches!(type_, wasmparser::TypeRef::Global(_))
    })
}

fn wasm_imports(
    wasm_bytes: &[u8],
    keep: impl Fn(&wasmparser::TypeRef) -> bool,
) -> Vec<(String, String)> {
    let mut imports = vec![];
    for payload in wasmparser::Parser::new(0).parse_all(wasm_bytes) {
        if let wasmparser::Payload::ImportSection(reader) = payload.expect("valid wasm") {
            for import in reader.into_imports() {
                let import = import.expect("valid wasm");
                if keep(&import.ty) {
                    imports.push((import.module.to_string(), import.name.to_string()));
                }
            }
        }
    }
    imports
}

/// Validates the wasm binary with all the features of wasmparser.
pub fn validate_wasm(wasm_bytes: &[u8]) {
    let _ = wasmparser::Validator::new_with_features(wasmparser::WasmFeatures::all())
        .validate_all(wasm_bytes)
        .expect("valid wasm");
}

/// The names of the globals in the wasm binary.
pub fn wasm_global_names(wasm_bytes: &[u8]) -> Vec<String> {
    let mut names = vec![];
    for subsection in name_subsections(wasm_bytes) {
        if let wasmparser::Name::Global(globals) = subsection {
            names.extend(indexed_names(globals).map(|(_, name)| name));
        }
    }
    names
}

/// The names of the named locals of each function in the wasm binary, in the
/// order of their indexes.
pub fn wasm_local_names(wasm_bytes: &[u8]) -> HashMap<String, Vec<String>> {
    let functions: HashMap<_, _> = indexed_function_names(wasm_bytes).into_iter().collect();
    let mut locals = HashMap::new();
    for subsection in name_subsections(wasm_bytes) {
        let wasmparser::Name::Local(names) = subsection else {
            continue;
        };
        for function in names {
            let function = function.expect("valid wasm");
            let name = functions.get(&function.index).cloned().unwrap_or_default();
            let names = indexed_names(function.names).map(|(_, name)| name);
            let _ = locals.insert(name, names.collect());
        }
    }
    locals
}

/// Count the calls through function references (`call_ref` and
/// `return_call_ref`) in the code of the wasm binary.
pub fn count_ref_calls(wasm_bytes: &[u8]) -> usize {
    let mut count = 0;
    for_each_operator(wasm_bytes, |_, op| {
        if let wasmparser::Operator::CallRef { .. } | wasmparser::Operator::ReturnCallRef { .. } =
            op
        {
            count += 1;
        }
    });
    count
}

/// Calls `f` with each operator in the code of the wasm binary and the name
/// of the function that contains it.
pub fn for_each_operator(wasm_bytes: &[u8], mut f: impl FnMut(&str, wasmparser::Operator<'_>)) {
    let names: HashMap<_, _> = indexed_function_names(wasm_bytes).into_iter().collect();
    let mut index = wasm_function_imports(wasm_bytes).len() as u32;
    for payload in wasmparser::Parser::new(0).parse_all(wasm_bytes) {
        if let wasmparser::Payload::CodeSectionEntry(body) = payload.expect("valid wasm") {
            let name = names.get(&index).map_or("", String::as_str);
            let mut reader = body.get_operators_reader().expect("valid wasm");
            while !reader.eof() {
                f(name, reader.read().expect("valid wasm"));
            }
            index += 1;
        }
    }
}

pub fn compile_wasm_error(src: &str) -> crate::webassembly::Error {
    compile_wasm_error_with(src, vec![])
}

/// Like `compile_wasm_error`, with the modules `deps`.
pub fn compile_wasm_error_with(
    src: &str,
    deps: Vec<(&str, &str, &str)>,
) -> crate::webassembly::Error {
    codegen_in(TEST_PACKAGE, src, deps, WebAssemblyConfig::default())
        .expect_err("expected codegen error")
}

/// Like `compile_wasm_error`, with the module in `package`.
pub fn compile_wasm_error_in(package: &str, src: &str) -> crate::webassembly::Error {
    codegen_in(package, src, vec![], WebAssemblyConfig::default())
        .expect_err("expected codegen error")
}

pub struct WasmOutput {
    pub stdout: String,
    pub stderr: String,
    pub status: std::process::ExitStatus,
}

impl From<std::process::Output> for WasmOutput {
    fn from(output: std::process::Output) -> Self {
        WasmOutput {
            stdout: String::from_utf8_lossy(&output.stdout).to_string(),
            stderr: String::from_utf8_lossy(&output.stderr).to_string(),
            status: output.status,
        }
    }
}

impl WasmOutput {
    /// The stderr without the grey of the locations of `echo`.
    pub fn stderr_without_colour(&self) -> String {
        self.stderr
            .replace("\u{1b}[90m", "")
            .replace("\u{1b}[39m", "")
    }
}

pub fn run_wasm(src: &str, deps: Vec<(&str, &str, &str)>) -> WasmOutput {
    run_wasm_with_config(src, deps, WebAssemblyConfig::default())
}

pub fn run_wasm_with_config(
    src: &str,
    deps: Vec<(&str, &str, &str)>,
    config: WebAssemblyConfig,
) -> WasmOutput {
    run_wasm_in(TEST_PACKAGE, src, deps, config)
}

/// Like `run_wasm_with_config`, with the module in `package`.
pub fn run_wasm_in(
    package: &str,
    src: &str,
    deps: Vec<(&str, &str, &str)>,
    config: WebAssemblyConfig,
) -> WasmOutput {
    run_wasmtime(&compile_wasm_in(package, src, deps, config), &[])
}

/// Runs a program with `run`, with `config` and also with an `Int` of any size,
/// which has to print the same. Returns the output of the first one.
#[track_caller]
pub fn run_also_with_big(
    config: WebAssemblyConfig,
    run: impl Fn(WebAssemblyConfig) -> WasmOutput,
) -> WasmOutput {
    let big = run(WebAssemblyConfig {
        int: WasmInt::Big,
        ..config.clone()
    });
    let output = run(config);
    assert_eq!(
        (&output.stderr, output.status),
        (&big.stderr, big.status),
        "with int = \"big\""
    );
    output
}

/// Runs the module `wasm` in wasmtime, with the options `options`.
pub fn run_wasmtime(wasm: &[u8], options: &[&std::ffi::OsStr]) -> WasmOutput {
    let tmp = std::env::temp_dir().join(format!("{}.wasm", unique_name("gleam_wasm_test")));
    std::fs::write(&tmp, wasm).expect("failed to write temp wasm file");
    let output = std::process::Command::new("wasmtime")
        .args([
            "-W",
            "function-references=y",
            "-W",
            "gc=y",
            "-W",
            "exceptions=y",
        ])
        .args(options)
        .arg(&tmp)
        .output()
        .expect("wasmtime not found — install it to run WASM tests");
    if output.status.success() {
        let _ = std::fs::remove_file(&tmp);
    }
    output.into()
}

/// Like `run_wasm`, with `string = "js_string"`, in Node.js with the host of
/// `HOST`, next to the JavaScript modules `files` (as `(name, source)`).
pub fn run_wasm_js(src: &str, files: &[(&str, &str)]) -> WasmOutput {
    run_wasm_js_with_config(src, vec![], WebAssemblyConfig::default(), files)
}

/// Like `run_wasm_js`, with the dependencies `deps` and the `config`, whose
/// `string` becomes `js_string`.
pub fn run_wasm_js_with_config(
    src: &str,
    deps: Vec<(&str, &str, &str)>,
    config: WebAssemblyConfig,
    files: &[(&str, &str)],
) -> WasmOutput {
    let config = WebAssemblyConfig {
        string: crate::config::WasmString::JsString,
        ..config
    };
    run_wasm_node(src, deps, config, files)
}

/// Runs `src`, compiled with `config`, in Node.js with the host of `HOST`,
/// next to the JavaScript modules `files` (as `(name, source)`).
pub fn run_wasm_node(
    src: &str,
    deps: Vec<(&str, &str, &str)>,
    config: WebAssemblyConfig,
    files: &[(&str, &str)],
) -> WasmOutput {
    run_wasm_node_in(TEST_PACKAGE, src, deps, config, files)
}

/// Like `run_wasm_node`, with the module in `package`.
pub fn run_wasm_node_in(
    package: &str,
    src: &str,
    deps: Vec<(&str, &str, &str)>,
    config: WebAssemblyConfig,
    files: &[(&str, &str)],
) -> WasmOutput {
    // The files are where the build writes them: the host and the prelude
    // in the directory of the target, and in the directory of each package
    // its `gleam.mjs` and the modules of the custom types of its modules,
    // and the program and `files` next to its module.
    let lines = all_line_numbers(src, &deps);
    let (module, dep_modules) = compile_in(package, src, deps);
    let dir = std::env::temp_dir().join(unique_name("gleam_wasm_js_test"));
    let write = |path: &str, contents: &[u8]| {
        let path = dir.join(path);
        let parent = path.parent().expect("a directory");
        std::fs::create_dir_all(parent).expect("failed to create the test directory");
        std::fs::write(path, contents).expect("failed to write a test file");
    };
    for dep in dep_modules.values().chain([&module]) {
        let lines = lines.get(&dep.name).expect("the lines of a module");
        let package = &dep.type_info.package;
        let types = crate::javascript::types_module(dep, lines);
        write(&format!("{package}/{}.mjs", dep.name), types.as_bytes());
        write(
            &format!("{package}/gleam.mjs"),
            crate::webassembly::PACKAGE_PRELUDE.as_bytes(),
        );
    }
    let program = match module.name.rsplit_once('/') {
        Some((directory, _)) => format!("{package}/{directory}"),
        None => package.to_owned(),
    };
    let run = format!(
        "import {{ run }} from \"./host.mjs\";\nawait run(new URL(\"./{program}/main.wasm\", import.meta.url));\n"
    );
    write("host.mjs", crate::webassembly::HOST.as_bytes());
    write("prelude.mjs", crate::javascript::PRELUDE.as_bytes());
    write("run.mjs", run.as_bytes());
    for (name, source) in files {
        write(&format!("{program}/{name}"), source.as_bytes());
    }
    let wasm_bytes = codegen(&module, &dep_modules, &lines, &config).expect("wasm codegen failed");
    write(&format!("{program}/main.wasm"), &wasm_bytes);
    let output = std::process::Command::new("node")
        .arg(dir.join("run.mjs"))
        .output()
        .expect("node not found — install it to run the WASM tests of JavaScript strings");
    if output.status.success() {
        let _ = std::fs::remove_dir_all(&dir);
    }
    output.into()
}

/// Compile and run WASM, assert it succeeds.
#[track_caller]
pub fn run_ok(src: &str) {
    let result = run_wasm(src, vec![]);
    assert!(
        result.status.success(),
        "WASM execution failed:\n{}",
        result.stderr
    );
}

/// Compile and run WASM with I64 int type, assert it succeeds.
#[track_caller]
pub fn run_ok_i64(src: &str) {
    let result = run_wasm_with_config(src, vec![], wasm_config(WasmInt::I64, WasmFloat::F64));
    assert!(
        result.status.success(),
        "WASM (I64) execution failed:\n{}",
        result.stderr
    );
}

/// Compile and run WASM, assert that it fails with a failure of Gleam, and not
/// with a trap, and that its stderr contains `expected`.
#[track_caller]
pub fn run_fail(src: &str, expected: &str) {
    let result = run_wasm(src, vec![]);
    assert_eq!(result.status.code(), Some(1), "{}", result.stderr);
    assert!(
        result.stderr.contains(expected),
        "Expected stderr to contain {:?}, got:\n{}",
        expected,
        result.stderr
    );
}

macro_rules! assert_wasm_echo {
    ($src:expr $(,)?) => {{
        let result = super::run_wasm($src, vec![]);
        assert!(
            result.status.success(),
            "WASM execution failed:\n{}",
            result.stderr
        );
        let output = format!(
            "----- SOURCE CODE\n{}\n\n----- STDERR\n{}",
            $src,
            result.stderr_without_colour()
        );
        insta::assert_snapshot!(insta::internals::AutoName, output, $src);
    }};
}

macro_rules! assert_wasm_error {
    ($src:expr $(,)?) => {{
        let error = super::compile_wasm_error($src);
        let output = format!("----- SOURCE CODE\n{}\n\n----- ERROR\n{:?}", $src, error);
        insta::assert_snapshot!(insta::internals::AutoName, output, $src);
    }};
}

pub fn compile_validate_error(src: &str, config: WebAssemblyConfig) -> crate::webassembly::Error {
    let (main_module, _) = compile(src, vec![]);
    crate::webassembly::literals::validate_numeric_literals(
        &[&main_module],
        config.int.into(),
        config.float,
    )
    .expect_err("expected validation error")
}

macro_rules! assert_wasm_validate_error {
    ($src:expr, $int:expr, $float:expr $(,)?) => {{
        let int = $int;
        let float = $float;
        let error = super::compile_validate_error($src, super::wasm_config(int, float));
        let output = format!(
            "----- SOURCE CODE\n{}\n\n----- CONFIG\nint={:?} float={:?}\n\n----- ERROR\n{:?}",
            $src, int, float, error
        );
        insta::assert_snapshot!(insta::internals::AutoName, output, $src);
    }};
}

mod arrays;
mod asserts;
mod bases;
mod bit_arrays;
mod bools;
mod captures;
mod case_;
mod checks;
mod closures;
mod consts;
mod custom_types;
mod echo;
mod echo_hook;
mod environment;
mod errors;
mod fail;
mod failure;
mod fixed_width;
mod function_fields;
mod functions;
mod global;
mod glue;
mod host;
mod inspect_hook;
mod integers;
mod interrupt;
mod js_strings;
mod lines;
mod link;
mod lists;
mod liveness;
mod local_closures;
mod memory;
mod numbers;
mod overflow;
mod runtime;
mod session;
mod specialization;
mod stack;
mod start_hook;
mod stdlib;
mod strings;
mod tail_calls;
mod try_;
mod tuples;
mod units;
mod view;
mod wasm_types;
