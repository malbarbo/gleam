// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! Links the functions of builtins-wasm into a generated module.
//!
//! The generated module refers to the exported functions of builtins-wasm
//! through stubs, functions with their signature and an `unreachable` body.
//! After the dead code elimination of walrus, the stubs that survived and the
//! builtins they reach are declared in the walrus module, with the memory,
//! table, global and data they need, and the emitted binary gets the bodies of
//! builtins-wasm in place of the stubs. builtins-wasm is parsed only once,
//! and its code never goes through walrus.

use super::{
    MEMORY_EXPORT, Place,
    session::{SESSION_MODULE, STACK_POINTER},
};
use itertools::Itertools;
use std::{
    borrow::Cow,
    collections::{HashMap, HashSet},
    convert::Infallible,
    ops::Range,
    sync::{Arc, LazyLock, OnceLock},
};
use walrus::{
    ConstExpr, DataKind, ElementItems, ElementKind, ExportItem, FunctionBuilder, FunctionId,
    GlobalId, IdsToIndices, MemoryId, RefType, TableId, TypeId, ValType, ir::Value,
};
use wasm_encoder::reencode::{Error as ReencodeError, Reencode};
use wasmparser::{BlockType, FunctionBody, Operator, Payload, TypeRef};

/// The name of the custom section that records the indexes of the items of
/// builtins-wasm in the emitted module, removed when linking.
const INDEXES_SECTION: &str = "gleam:builtins";

/// The custom sections of builtins-wasm that the generated module keeps.
const CUSTOM_SECTIONS: &[&str] = &["producers", "target_features"];

/// builtins-wasm, parsed once.
static RUST_MODULE: LazyLock<RustModule> = LazyLock::new(|| RustModule::parse(BUILTINS_WASM));

/// builtins-wasm, which `build.rs` builds in the target directory of the
/// compiler.
pub(super) const BUILTINS_WASM: &[u8] = include_bytes!(concat!(
    env!("OUT_DIR"),
    "/wasm32-unknown-unknown/release/builtins_wasm.wasm"
));

struct RustModule {
    types: Vec<Signature>,
    /// The imported functions, first in the index space of the functions.
    imports: Vec<Import>,
    /// The defined functions, after the imported ones.
    functions: Vec<RustFunction>,
    memory: u64,
    table: TableLimits,
    /// The active element segments, with their functions.
    elements: Vec<RustSegment<Vec<u32>>>,
    /// The initial value of the stack pointer, the only global.
    global: i32,
    /// The active data segments, with the range of their bytes in
    /// `BUILTINS_WASM`.
    data: Vec<RustSegment<Range<usize>>>,
    /// The name and the data of the custom sections that are kept.
    customs: Vec<(&'static str, &'static [u8])>,
}

/// The type of a function.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct Signature {
    pub(super) params: Vec<ValType>,
    pub(super) results: Vec<ValType>,
}

struct TableLimits {
    initial: u64,
    maximum: Option<u64>,
}

struct RustSegment<T> {
    offset: i32,
    items: T,
}

struct Import {
    module: String,
    name: String,
    type_: u32,
}

struct RustFunction {
    name: Option<String>,
    export: Option<String>,
    type_: u32,
    body: FunctionBody<'static>,
    /// The functions it calls or references.
    calls: Vec<u32>,
    /// The types its code refers to.
    types: Vec<u32>,
    indirect: bool,
    global: bool,
    /// Whether its code refers to an address of the data segments.
    data: bool,
}

impl RustModule {
    fn parse(wasm: &'static [u8]) -> Self {
        let mut rust = RustModule {
            types: vec![],
            imports: vec![],
            functions: vec![],
            memory: 0,
            table: TableLimits {
                initial: 0,
                maximum: None,
            },
            elements: vec![],
            global: 0,
            data: vec![],
            customs: vec![],
        };
        let mut function_types = vec![];
        let mut exports = HashMap::new();
        let mut names = HashMap::new();
        for payload in wasmparser::Parser::new(0).parse_all(wasm) {
            #[expect(
                clippy::wildcard_enum_match_arm,
                reason = "The sections of builtins-wasm that the compiler reads are a few."
            )]
            match payload.expect("valid builtins wasm") {
                Payload::TypeSection(reader) => {
                    for type_ in reader.into_iter_err_on_gc_types() {
                        let type_ = type_.expect("valid builtins wasm");
                        rust.types.push(Signature {
                            params: type_.params().iter().copied().map(val_type).collect(),
                            results: type_.results().iter().copied().map(val_type).collect(),
                        });
                    }
                }
                Payload::ImportSection(reader) => {
                    for import in reader.into_imports() {
                        let import = import.expect("valid builtins wasm");
                        let TypeRef::Func(type_) = import.ty else {
                            panic!("builtins wasm to import only functions");
                        };
                        rust.imports.push(Import {
                            module: import.module.into(),
                            name: import.name.into(),
                            type_,
                        });
                    }
                }
                Payload::FunctionSection(reader) => {
                    function_types = reader
                        .into_iter()
                        .collect::<Result<_, _>>()
                        .expect("valid builtins wasm");
                }
                Payload::TableSection(reader) => {
                    let table = reader
                        .into_iter()
                        .exactly_one()
                        .ok()
                        .expect("builtins wasm to have one table")
                        .expect("valid builtins wasm");
                    rust.table = TableLimits {
                        initial: table.ty.initial,
                        maximum: table.ty.maximum,
                    };
                }
                Payload::MemorySection(reader) => {
                    let memory = reader
                        .into_iter()
                        .exactly_one()
                        .ok()
                        .expect("builtins wasm to have one memory")
                        .expect("valid builtins wasm");
                    rust.memory = memory.initial;
                }
                Payload::GlobalSection(reader) => {
                    let global = reader
                        .into_iter()
                        .exactly_one()
                        .ok()
                        .expect("builtins wasm to have one global")
                        .expect("valid builtins wasm");
                    rust.global = const_i32(&global.init_expr);
                }
                Payload::ExportSection(reader) => exports = function_exports(reader),
                Payload::ElementSection(reader) => {
                    for element in reader {
                        let element = element.expect("valid builtins wasm");
                        let wasmparser::ElementKind::Active {
                            table_index: None | Some(0),
                            offset_expr,
                        } = element.kind
                        else {
                            panic!("builtins wasm to have only active elements");
                        };
                        let wasmparser::ElementItems::Functions(functions) = element.items else {
                            panic!("builtins wasm to have only function elements");
                        };
                        rust.elements.push(RustSegment {
                            offset: const_i32(&offset_expr),
                            items: functions
                                .into_iter()
                                .collect::<Result<_, _>>()
                                .expect("valid builtins wasm"),
                        });
                    }
                }
                Payload::DataSection(reader) => {
                    for data in reader {
                        let data = data.expect("valid builtins wasm");
                        let wasmparser::DataKind::Active {
                            memory_index: 0,
                            offset_expr,
                        } = data.kind
                        else {
                            panic!("builtins wasm to have only active data");
                        };
                        let start = data.data.as_ptr() as usize - wasm.as_ptr() as usize;
                        rust.data.push(RustSegment {
                            offset: const_i32(&offset_expr),
                            items: start..start + data.data.len(),
                        });
                    }
                }
                Payload::CodeSectionEntry(body) => {
                    let type_ = function_types
                        .get(rust.functions.len())
                        .copied()
                        .expect("valid builtins wasm");
                    rust.functions.push(RustFunction::parse(&body, type_));
                }
                Payload::CustomSection(section) => {
                    if CUSTOM_SECTIONS.contains(&section.name()) {
                        rust.customs.push((section.name(), section.data()));
                    } else if let wasmparser::KnownCustom::Name(reader) = section.as_known() {
                        for subsection in reader {
                            if let Ok(wasmparser::Name::Function(map)) = subsection {
                                for naming in map.into_iter().flatten() {
                                    let _ = names.insert(naming.index, naming.name.to_string());
                                }
                            }
                        }
                    }
                }
                _ => {}
            }
        }
        let imports = rust.imports.len() as u32;
        for (index, function) in rust.functions.iter_mut().enumerate() {
            let index = imports + index as u32;
            function.name = names.remove(&index);
            function.export = exports.remove(&index);
            function.data = addresses(&function.body).any(|address| {
                rust.data.iter().any(|segment| {
                    let start = segment.offset as u32 as u64;
                    (start..start + segment.items.len() as u64).contains(&address)
                })
            });
        }
        rust
    }

    /// The defined function `index`, `None` for an imported one.
    fn function(&self, index: u32) -> Option<&RustFunction> {
        let index = index.checked_sub(self.imports.len() as u32)?;
        Some(self.functions.get(index as usize).expect("function index"))
    }

    fn import(&self, index: u32) -> &Import {
        self.imports.get(index as usize).expect("import index")
    }

    /// The functions that `roots` reach, with them, sorted so that the emitted
    /// module is the same in every run.
    fn reached(&self, roots: Vec<u32>) -> Vec<u32> {
        let mut seen: HashSet<u32> = roots.iter().copied().collect();
        let mut pending = roots;
        let mut indirect = false;
        while let Some(index) = pending.pop() {
            let Some(function) = self.function(index) else {
                continue;
            };
            pending.extend(function.calls.iter().copied().filter(|&i| seen.insert(i)));
            if function.indirect && !indirect {
                indirect = true;
                let elements = self.elements.iter().flat_map(|segment| &segment.items);
                pending.extend(elements.copied().filter(|&i| seen.insert(i)));
            }
        }
        seen.into_iter().sorted_unstable().collect()
    }

    fn type_(&self, index: u32) -> &Signature {
        self.types.get(index as usize).expect("type index")
    }
}

impl RustFunction {
    fn parse(body: &FunctionBody<'static>, type_: u32) -> Self {
        let mut function = RustFunction {
            name: None,
            export: None,
            type_,
            body: body.clone(),
            calls: vec![],
            types: vec![],
            indirect: false,
            global: false,
            data: false,
        };
        let mut reader = body.get_operators_reader().expect("valid builtins wasm");
        while !reader.eof() {
            #[expect(
                clippy::wildcard_enum_match_arm,
                reason = "Only the instructions that refer to other items matter."
            )]
            match reader.read().expect("valid builtins wasm") {
                Operator::Call { function_index }
                | Operator::ReturnCall { function_index }
                | Operator::RefFunc { function_index } => function.calls.push(function_index),
                Operator::CallIndirect { type_index, .. }
                | Operator::ReturnCallIndirect { type_index, .. } => {
                    function.indirect = true;
                    function.types.push(type_index);
                }
                Operator::Block { blockty }
                | Operator::Loop { blockty }
                | Operator::If { blockty } => {
                    if let BlockType::FuncType(type_index) = blockty {
                        function.types.push(type_index);
                    }
                }
                Operator::GlobalGet { .. } | Operator::GlobalSet { .. } => function.global = true,
                Operator::MemoryInit { .. } | Operator::DataDrop { .. } => {
                    panic!("builtins wasm to not refer to data segments")
                }
                _ => {}
            }
        }
        function
    }
}

/// The name of each exported function, by its index. Two exports of one
/// function, as LTO makes of two functions with the same body, would leave
/// one of the names without a function, so they fail.
fn function_exports(reader: wasmparser::ExportSectionReader<'_>) -> HashMap<u32, String> {
    let mut exports = HashMap::new();
    for export in reader {
        let export = export.expect("valid builtins wasm");
        if export.kind == wasmparser::ExternalKind::Func
            && let Some(other) = exports.insert(export.index, export.name.to_string())
        {
            panic!(
                "builtins wasm to export {other} and {} as two functions",
                export.name
            );
        }
    }
    exports
}

/// The constant addresses that the code of a function can read or write: its
/// `i32.const` and the offsets of its loads and stores. A static of Rust is at
/// an address in the data segments that the code has as one of them.
fn addresses(body: &FunctionBody<'static>) -> impl Iterator<Item = u64> {
    let mut reader = body.get_operators_reader().expect("valid builtins wasm");
    std::iter::from_fn(move || {
        while !reader.eof() {
            #[expect(
                clippy::wildcard_enum_match_arm,
                reason = "Only the instructions with an address matter."
            )]
            match reader.read().expect("valid builtins wasm") {
                Operator::I32Const { value } => return Some(value as u32 as u64),
                Operator::I32Load { memarg }
                | Operator::I64Load { memarg }
                | Operator::F32Load { memarg }
                | Operator::F64Load { memarg }
                | Operator::I32Load8S { memarg }
                | Operator::I32Load8U { memarg }
                | Operator::I32Load16S { memarg }
                | Operator::I32Load16U { memarg }
                | Operator::I64Load8S { memarg }
                | Operator::I64Load8U { memarg }
                | Operator::I64Load16S { memarg }
                | Operator::I64Load16U { memarg }
                | Operator::I64Load32S { memarg }
                | Operator::I64Load32U { memarg }
                | Operator::I32Store { memarg }
                | Operator::I64Store { memarg }
                | Operator::F32Store { memarg }
                | Operator::F64Store { memarg }
                | Operator::I32Store8 { memarg }
                | Operator::I32Store16 { memarg }
                | Operator::I64Store8 { memarg }
                | Operator::I64Store16 { memarg }
                | Operator::I64Store32 { memarg } => return Some(memarg.offset),
                _ => {}
            }
        }
        None
    })
}

fn val_type(type_: wasmparser::ValType) -> ValType {
    match type_ {
        wasmparser::ValType::I32 => ValType::I32,
        wasmparser::ValType::I64 => ValType::I64,
        wasmparser::ValType::F32 => ValType::F32,
        wasmparser::ValType::F64 => ValType::F64,
        wasmparser::ValType::V128 | wasmparser::ValType::Ref(_) => {
            panic!("builtins wasm to use only numeric types")
        }
    }
}

fn const_i32(expr: &wasmparser::ConstExpr<'_>) -> i32 {
    match expr.get_operators_reader().read() {
        Ok(Operator::I32Const { value }) => value,
        _ => panic!("builtins wasm to use only i32 constant expressions"),
    }
}

/// The stubs of the exported functions of builtins-wasm in a generated
/// module.
#[derive(Debug)]
pub(super) struct Linker {
    memory: MemoryId,
    /// The stack pointer that the programs of a session share. Another program
    /// gets its own only when a builtin uses it.
    session_stack_pointer: Option<GlobalId>,
    /// The index in builtins-wasm of each exported function, and its stub,
    /// by the name of the export.
    stubs: HashMap<&'static str, (u32, FunctionId)>,
    /// The function that sets the stack pointer to its initial value, see
    /// `reset_stack_pointer`.
    reset_stack_pointer: Option<FunctionId>,
}

/// The type of the function `name` of the module `module` that
/// builtins-wasm imports, if it imports one.
pub(super) fn import_type(module: &str, name: &str) -> Option<&'static Signature> {
    let rust = &*RUST_MODULE;
    rust.imports
        .iter()
        .find(|import| import.module == module && import.name == name)
        .map(|import| rust.type_(import.type_))
}

impl Linker {
    /// Adds to `module` the memory and the custom sections of builtins-wasm
    /// and a stub for each of its exported functions. The memory and the stack
    /// pointer of the programs of a session, whose place is `place`, are the
    /// ones of the first.
    pub(super) fn new(module: &mut walrus::Module, place: Option<Place<'_>>) -> Self {
        let rust = &*RUST_MODULE;
        for &(name, data) in &rust.customs {
            let _ = module.customs.add(walrus::RawCustomSection {
                name: name.into(),
                data: data.into(),
            });
        }
        let (memory, session_stack_pointer) = match place {
            None => (add_memory(module), None),
            Some(Place::First) => {
                let memory = add_memory(module);
                let stack_pointer = add_stack_pointer(module);
                let _ = module.exports.add(STACK_POINTER, stack_pointer);
                (memory, Some(stack_pointer))
            }
            Some(Place::Later { .. }) => {
                let (memory, _) = module.add_import_memory(
                    SESSION_MODULE,
                    MEMORY_EXPORT,
                    false,
                    false,
                    rust.memory,
                    None,
                    None,
                );
                let (stack_pointer, _) = module.add_import_global(
                    SESSION_MODULE,
                    STACK_POINTER,
                    ValType::I32,
                    true,
                    false,
                );
                (memory, Some(stack_pointer))
            }
        };
        if place.is_some() {
            export_memory(module, memory);
        }
        let imports = rust.imports.len() as u32;
        let stubs = rust
            .functions
            .iter()
            .enumerate()
            .filter_map(|(index, function)| {
                let name = function.export.as_deref()?;
                Some((name, (imports + index as u32, stub(module, function))))
            })
            .collect();
        Linker {
            memory,
            session_stack_pointer,
            stubs,
            reset_stack_pointer: None,
        }
    }

    /// A function that sets the stack pointer of builtins-wasm to its
    /// initial value. A trap can leave it lower, and nothing else moves it
    /// back. The function is empty when no builtin uses the stack pointer, but
    /// in a session, where a builtin of another program can use it.
    pub(super) fn reset_stack_pointer(&mut self, module: &mut walrus::Module) -> FunctionId {
        *self.reset_stack_pointer.get_or_insert_with(|| {
            let mut builder = FunctionBuilder::new(&mut module.types, &[], &[]);
            let _ = builder.name("_reset_stack_pointer".into());
            let reset = builder.finish(vec![], &mut module.funcs);
            if let Some(stack_pointer) = self.session_stack_pointer {
                fill_reset_stack_pointer(module, reset, stack_pointer);
            }
            reset
        })
    }

    pub(super) fn memory(&self) -> MemoryId {
        self.memory
    }

    /// Exports the memory of `module`, which keeps it through the dead code
    /// elimination.
    pub(super) fn export_memory(&self, module: &mut walrus::Module) {
        export_memory(module, self.memory);
    }

    /// The type of the function that `builtins-wasm` exports as `name`.
    pub(super) fn export_type(&self, name: &str) -> Option<&'static Signature> {
        let rust = &*RUST_MODULE;
        let &(index, _) = self.stubs.get(name)?;
        Some(rust.type_(rust.function(index).expect("defined function").type_))
    }

    /// The stub of the function that builtins-wasm exports as `name`.
    pub(super) fn function(&self, name: &str) -> FunctionId {
        self.stubs
            .get(name)
            .unwrap_or_else(|| panic!("rust builtin \"{name}\" to be available"))
            .1
    }

    /// Eliminates the dead code of `module` and declares in it the items of
    /// builtins-wasm that the surviving stubs reach, see `emit`.
    pub(super) fn link(self, module: &mut walrus::Module) -> Link {
        let rust = &*RUST_MODULE;
        walrus::passes::gc::run(module);
        let alive: HashSet<FunctionId> = module.funcs.iter().map(|f| f.id()).collect();
        let stubs: HashMap<u32, FunctionId> = self
            .stubs
            .into_values()
            .filter(|(_, id)| alive.contains(id))
            .collect();
        let memory_alive = module.memories.iter().any(|m| m.id() == self.memory);
        if stubs.is_empty() {
            if memory_alive {
                export_memory(module, self.memory);
            }
            return Link(None);
        }
        let memory = if memory_alive {
            self.memory
        } else {
            add_memory(module)
        };
        export_memory(module, memory);

        let reached = rust.reached(stubs.keys().copied().collect());
        let uses = |use_: fn(&RustFunction) -> bool| {
            reached
                .iter()
                .filter_map(|&index| rust.function(index))
                .any(use_)
        };
        let (functions, types) = declare_functions(module, stubs, &reached);
        let global = self.session_stack_pointer.or_else(|| {
            uses(|function| function.global).then(|| {
                let stack_pointer = add_stack_pointer(module);
                if let Some(reset) = self.reset_stack_pointer.filter(|id| alive.contains(id)) {
                    fill_reset_stack_pointer(module, reset, stack_pointer);
                }
                stack_pointer
            })
        });
        let table = uses(|function| function.indirect).then(|| add_table(module, &functions));
        if uses(|function| function.data) {
            add_data(module, memory);
        }
        let indexes = Arc::new(OnceLock::new());
        let _ = module.customs.add(IndexesSection {
            ids: Ids {
                functions,
                types,
                global,
                table,
                memory,
            },
            indexes: Arc::clone(&indexes),
        });
        Link(Some(indexes))
    }
}

/// The indexes of the items of builtins-wasm, known when the module is
/// emitted.
#[derive(Debug)]
pub(super) struct Link(Option<Arc<OnceLock<Indexes>>>);

/// Adds to `module` a memory for builtins-wasm.
fn add_memory(module: &mut walrus::Module) -> MemoryId {
    module
        .memories
        .add_local(false, false, RUST_MODULE.memory, None, None)
}

/// Exports `memory` from `module`, unless it is exported already.
fn export_memory(module: &mut walrus::Module, memory: MemoryId) {
    if module.exports.get_exported_memory(memory).is_none() {
        let _ = module
            .exports
            .add(MEMORY_EXPORT, ExportItem::Memory(memory));
    }
}

/// Declares in `module` the functions `reached` of builtins-wasm that have no
/// stub in `stubs`, and the types that the functions use. Returns the id of
/// each function and of each type.
fn declare_functions(
    module: &mut walrus::Module,
    stubs: HashMap<u32, FunctionId>,
    reached: &[u32],
) -> (HashMap<u32, FunctionId>, HashMap<u32, TypeId>) {
    let rust = &*RUST_MODULE;
    let mut functions = stubs;
    let mut types = HashMap::new();
    let mut type_id = |module: &mut walrus::Module, index: u32| {
        *types.entry(index).or_insert_with(|| {
            let Signature { params, results } = rust.type_(index);
            module.types.add(params, results)
        })
    };
    for &index in reached {
        match rust.function(index) {
            Some(function) => {
                for &type_ in &function.types {
                    let _ = type_id(module, type_);
                }
                let _ = functions
                    .entry(index)
                    .or_insert_with(|| stub(module, function));
            }
            None => {
                let import = rust.import(index);
                let type_ = type_id(module, import.type_);
                // The program can import the function too.
                let id = imported_function(module, import, type_).unwrap_or_else(|| {
                    let (id, _) = module.add_import_func(&import.module, &import.name, type_);
                    id
                });
                let _ = functions.insert(index, id);
            }
        }
    }
    (functions, types)
}

/// The function that `module` imports already as `import`, with type `type_`.
fn imported_function(
    module: &walrus::Module,
    import: &Import,
    type_: TypeId,
) -> Option<FunctionId> {
    module
        .imports
        .iter()
        .filter(|other| other.module == import.module && other.name == import.name)
        .find_map(|other| match other.kind {
            walrus::ImportKind::Function(id) => (module.funcs.get(id).ty() == type_).then_some(id),
            walrus::ImportKind::Table(_)
            | walrus::ImportKind::Memory(_)
            | walrus::ImportKind::Global(_)
            | walrus::ImportKind::Tag(_) => None,
        })
}

/// Adds to `module` the stack pointer of builtins-wasm.
fn add_stack_pointer(module: &mut walrus::Module) -> GlobalId {
    module.globals.add_local(
        ValType::I32,
        true,
        false,
        ConstExpr::Value(Value::I32(RUST_MODULE.global)),
    )
}

/// Makes the function `reset` of `module` set the stack pointer to its initial
/// value.
fn fill_reset_stack_pointer(
    module: &mut walrus::Module,
    reset: FunctionId,
    stack_pointer: GlobalId,
) {
    let _ = module
        .funcs
        .get_mut(reset)
        .kind
        .unwrap_local_mut()
        .builder_mut()
        .func_body()
        .i32_const(RUST_MODULE.global)
        .global_set(stack_pointer);
}

/// Adds to `module` the table of builtins-wasm, with its elements.
fn add_table(module: &mut walrus::Module, functions: &HashMap<u32, FunctionId>) -> TableId {
    let TableLimits { initial, maximum } = RUST_MODULE.table;
    let table = module
        .tables
        .add_local(false, initial, maximum, RefType::FUNCREF);
    for segment in &RUST_MODULE.elements {
        let functions = segment
            .items
            .iter()
            .map(|index| *functions.get(index).expect("reached element"))
            .collect();
        let _ = module.elements.add(
            ElementKind::Active {
                table,
                offset: ConstExpr::Value(Value::I32(segment.offset)),
            },
            ElementItems::Functions(functions),
        );
    }
    table
}

/// Adds to `module` the data of builtins-wasm, in `memory`.
fn add_data(module: &mut walrus::Module, memory: MemoryId) {
    for segment in &RUST_MODULE.data {
        let _ = module.data.add(
            DataKind::Active {
                memory,
                offset: ConstExpr::Value(Value::I32(segment.offset)),
            },
            BUILTINS_WASM
                .get(segment.items.clone())
                .expect("data range")
                .to_vec(),
        );
    }
}

/// Adds to `module` a function with the signature of `function` and an
/// `unreachable` body.
fn stub(module: &mut walrus::Module, function: &RustFunction) -> FunctionId {
    let Signature { params, results } = RUST_MODULE.type_(function.type_);
    let mut builder = FunctionBuilder::new(&mut module.types, params, results);
    if let Some(name) = &function.name {
        let _ = builder.name(name.clone());
    }
    let _ = builder.func_body().unreachable();
    let args = params.iter().map(|&t| module.locals.add(t)).collect();
    builder.finish(args, &mut module.funcs)
}

#[derive(Debug)]
struct Ids {
    functions: HashMap<u32, FunctionId>,
    types: HashMap<u32, TypeId>,
    global: Option<GlobalId>,
    table: Option<TableId>,
    memory: MemoryId,
}

/// The indexes in the emitted module of the items of builtins-wasm.
#[derive(Debug)]
pub(super) struct Indexes {
    functions: HashMap<u32, u32>,
    types: HashMap<u32, u32>,
    /// `None` when no function that the module reaches uses it.
    global: Option<u32>,
    /// `None` when no function that the module reaches uses it.
    table: Option<u32>,
    memory: u32,
}

/// A custom section that records the indexes of the items of builtins-wasm
/// when walrus emits the module.
#[derive(Debug)]
struct IndexesSection {
    ids: Ids,
    indexes: Arc<OnceLock<Indexes>>,
}

impl walrus::CustomSection for IndexesSection {
    fn name(&self) -> &str {
        INDEXES_SECTION
    }

    fn data(&self, ids: &IdsToIndices) -> Cow<'_, [u8]> {
        let _ = self.indexes.set(Indexes {
            functions: self
                .ids
                .functions
                .iter()
                .map(|(&index, &id)| (index, ids.get_func_index(id)))
                .collect(),
            types: self
                .ids
                .types
                .iter()
                .map(|(&index, &id)| (index, ids.get_type_index(id)))
                .collect(),
            global: self.ids.global.map(|id| ids.get_global_index(id)),
            table: self.ids.table.map(|id| ids.get_table_index(id)),
            memory: ids.get_memory_index(self.ids.memory),
        });
        Cow::Borrowed(&[])
    }
}

/// Emits `module`, after `Linker::link`, with the bodies of
/// builtins-wasm in place of their stubs.
pub(super) fn emit(module: &mut walrus::Module, link: Link) -> Vec<u8> {
    let Link(Some(indexes)) = link else {
        return module.emit_wasm();
    };
    let imports = module
        .imports
        .iter()
        .filter(|i| matches!(i.kind, walrus::ImportKind::Function(_)))
        .count() as u32;
    let wasm = module.emit_wasm();
    let indexes = indexes.get().expect("indexes set when emitting");
    let stubs: HashMap<u32, u32> = indexes
        .functions
        .iter()
        .map(|(&builtin, &index)| (index, builtin))
        .collect();
    let mut relocation = Relocation { indexes };

    let mut output = wasm_encoder::Module::new();
    let mut code = None;
    let mut index = imports;
    for payload in wasmparser::Parser::new(0).parse_all(&wasm) {
        let payload = payload.expect("valid emitted wasm");
        #[expect(
            clippy::wildcard_enum_match_arm,
            reason = "The sections that the compiler changes are a few, and the rest are copied."
        )]
        match &payload {
            Payload::CodeSectionStart { .. } => code = Some(wasm_encoder::CodeSection::new()),
            Payload::CodeSectionEntry(body) => {
                let code = code.as_mut().expect("code section");
                match stubs.get(&index) {
                    Some(&builtin) => {
                        let function = RUST_MODULE.function(builtin).expect("defined function");
                        relocation
                            .parse_function_body(code, function.body.clone())
                            .expect("relocatable builtins wasm");
                    }
                    None => {
                        let _ = code.raw(wasm.get(body.range()).expect("body range"));
                    }
                }
                index += 1;
            }
            Payload::CustomSection(section) if section.name() == INDEXES_SECTION => {}
            _ => {
                if let Some(code) = code.take() {
                    let _ = output.section(&code);
                }
                if let Some((id, range)) = payload.as_section() {
                    let _ = output.section(&wasm_encoder::RawSection {
                        id,
                        data: wasm.get(range).expect("section range"),
                    });
                }
            }
        }
    }
    if let Some(code) = code.take() {
        let _ = output.section(&code);
    }
    output.finish()
}

struct Relocation<'a> {
    indexes: &'a Indexes,
}

impl Reencode for Relocation<'_> {
    type Error = Infallible;

    fn function_index(&mut self, func: u32) -> Result<u32, ReencodeError<Infallible>> {
        Ok(*self.indexes.functions.get(&func).expect("reached function"))
    }

    fn type_index(&mut self, ty: u32) -> Result<u32, ReencodeError<Infallible>> {
        Ok(*self.indexes.types.get(&ty).expect("reached type"))
    }

    fn global_index(&mut self, _global: u32) -> Result<u32, ReencodeError<Infallible>> {
        Ok(self.indexes.global.expect("reached global"))
    }

    fn table_index(&mut self, _table: u32) -> Result<u32, ReencodeError<Infallible>> {
        Ok(self.indexes.table.expect("reached table"))
    }

    fn memory_index(&mut self, _memory: u32) -> Result<u32, ReencodeError<Infallible>> {
        Ok(self.indexes.memory)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn export_section(names: &[(&str, u32)]) -> Vec<u8> {
        let mut exports = wasm_encoder::ExportSection::new();
        for &(name, index) in names {
            let _ = exports.export(name, wasm_encoder::ExportKind::Func, index);
        }
        let mut module = wasm_encoder::Module::new();
        let _ = module.section(&exports);
        module.finish()
    }

    fn exports_of(wasm: &[u8]) -> HashMap<u32, String> {
        for payload in wasmparser::Parser::new(0).parse_all(wasm) {
            if let Ok(Payload::ExportSection(reader)) = payload {
                return function_exports(reader);
            }
        }
        panic!("no export section")
    }

    #[test]
    fn function_exports_by_index() {
        let wasm = export_section(&[("a", 0), ("b", 1)]);
        assert_eq!(
            exports_of(&wasm),
            HashMap::from([(0, "a".to_string()), (1, "b".to_string())])
        );
    }

    #[test]
    #[should_panic(expected = "builtins wasm to export a and b as two functions")]
    fn two_exports_of_one_function_fail() {
        let wasm = export_section(&[("a", 0), ("b", 0)]);
        let _ = exports_of(&wasm);
    }
}
