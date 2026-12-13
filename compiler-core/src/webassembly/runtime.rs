// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The part of the WebAssembly target written in Gleam: the types that wasm
//! does not have (like a map that holds Gleam values) and their functions.
//! It plays the role of `prelude.mjs` on JavaScript. Programs reach it through
//! the `"builtins"` module, like the other builtins:
//!
//! ```gleam
//! @external(webassembly, "builtins", "Dict")
//! pub type Dict(key, value)
//!
//! @external(webassembly, "builtins", "dict_size")
//! pub fn size(dict: Dict(k, v)) -> Int
//! ```
//!
//! The external type is represented by the public type of the runtime with
//! the same name, and the external function is the public function of the
//! runtime with the same name, when the table of `externals` has it. The names
//! of the public types and functions are unique in the runtime.
//!
//! The modules of the runtime are analysed when a program is generated. They
//! import only the prelude and each other, and programs can't import them.

use camino::Utf8PathBuf;

use super::*;
use crate::{
    analyse::{ModuleAnalyzerConstructor, TargetSupport},
    build::Origin,
    config::PackageConfig,
    uid::UniqueIdGenerator,
    warning::{TypeWarningEmitter, WarningEmitter},
};

/// The package of the runtime modules.
pub(super) const RUNTIME_PACKAGE: &str = "gleam_wasm_runtime";

/// The modules of the runtime, in an order where a module comes after the
/// modules it imports.
const SOURCES: &[(&str, &str)] = &[
    ("builtins/base", include_str!("runtime/base.gleam")),
    ("builtins/array", include_str!("runtime/array.gleam")),
    ("builtins/dict", include_str!("runtime/dict.gleam")),
    (
        "builtins/string_tree",
        include_str!("runtime/string_tree.gleam"),
    ),
    (
        "builtins/bit_array",
        include_str!("runtime/bit_array.gleam"),
    ),
    ("builtins/dynamic", include_str!("runtime/dynamic.gleam")),
    ("builtins/failure", include_str!("runtime/failure.gleam")),
    ("builtins/js", include_str!("runtime/js.gleam")),
];

/// The functions of the runtime that give `==`, `hash` and the text of
/// `string.inspect` of one of its types, when they are not structural.
pub(super) struct Hooks {
    /// `fn(T, T) -> Bool`.
    pub(super) equal: &'static str,
    /// `fn(T) -> Int`, consistent with `equal`.
    pub(super) hash: &'static str,
    /// `fn(T) -> String`.
    pub(super) inspect: &'static str,
}

/// The hooks of the types of the runtime, by module and type name.
const HOOKS: &[(&str, &str, Hooks)] = &[
    (
        "builtins/dict",
        "Dict",
        Hooks {
            equal: "dict_equal",
            hash: "dict_hash",
            inspect: "dict_inspect",
        },
    ),
    (
        "builtins/string_tree",
        "StringTree",
        Hooks {
            equal: "string_tree_is_equal",
            hash: "string_tree_hash",
            inspect: "string_tree_inspect",
        },
    ),
    (
        "builtins/bit_array",
        "Bits",
        Hooks {
            equal: "bit_array_equal",
            hash: "bit_array_hash",
            inspect: "bit_array_inspect",
        },
    ),
    (
        "builtins/dynamic",
        "Dynamic",
        Hooks {
            equal: "dynamic_equal",
            hash: "dynamic_hash",
            inspect: "dynamic_inspect",
        },
    ),
    // Also of the external types of values of the host, see `host`.
    (
        "builtins/js",
        "JsValue",
        Hooks {
            equal: "js_equal",
            hash: "js_hash",
            inspect: "js_inspect",
        },
    ),
];

/// The hooks of the type `name` of the module `module`.
pub(super) fn hooks(module: &str, name: &str) -> Option<&'static Hooks> {
    HOOKS
        .iter()
        .find(|(m, n, _)| *m == module && *n == name)
        .map(|(_, _, hooks)| hooks)
}

/// A module of the runtime, analysed.
#[derive(Debug)]
pub struct RuntimeModule {
    pub(super) module: TypedModule,
    pub(super) line_numbers: LineNumbers,
}

/// Analyses the modules of the runtime, once for all the modules compiled
/// with them, see `module`.
///
/// Panics when they don't type check, which is a bug of the compiler.
pub fn modules() -> Vec<RuntimeModule> {
    let ids = UniqueIdGenerator::new();
    let mut importable = imbl::HashMap::new();
    let _ = importable.insert(PRELUDE_MODULE_NAME.into(), type_::build_prelude(&ids));
    let config = PackageConfig {
        name: RUNTIME_PACKAGE.into(),
        ..Default::default()
    };
    let mut modules = vec![];
    for (name, source) in SOURCES {
        let path = Utf8PathBuf::from(format!("{name}.gleam"));
        let parsed = crate::parse::parse_module(path.clone(), source, &WarningEmitter::null())
            .unwrap_or_else(|error| panic!("runtime module {name} to parse: {error:?}"));
        let mut ast = parsed.module;
        ast.name = (*name).into();
        let line_numbers = LineNumbers::new(source);
        let module = ModuleAnalyzerConstructor::<()> {
            target: Target::WebAssembly,
            ids: &ids,
            origin: Origin::Src,
            importable_modules: &importable,
            warnings: &TypeWarningEmitter::null(),
            direct_dependencies: &HashMap::new(),
            dev_dependencies: &HashSet::new(),
            target_support: TargetSupport::NotEnforced,
            package_config: &config,
        }
        .infer_module(ast, line_numbers.clone(), path)
        .into_result()
        .unwrap_or_else(|errors| panic!("runtime module {name} to type check: {errors:?}"));
        let _ = importable.insert(EcoString::from(*name), module.type_info.clone());
        modules.push(RuntimeModule {
            module,
            line_numbers,
        });
    }
    modules
}

impl<'a> Generator<'a> {
    /// The public type `name` of the runtime and its module.
    pub(super) fn runtime_type(&self, name: &str) -> Option<(EcoString, &'a TypedCustomType)> {
        self.runtime.iter().find_map(|runtime_module| {
            let module = &runtime_module.module;
            module
                .definitions
                .custom_types
                .iter()
                .find(|t| {
                    t.name == name
                        && t.publicity.is_importable()
                        && t.external_webassembly.is_none()
                })
                .map(|t| (module.name.clone(), t))
        })
    }

    /// The public function `name` of the runtime and its module.
    pub(super) fn runtime_function(&self, name: &str) -> (EcoString, &'a TypedFunction) {
        self.runtime
            .iter()
            .find_map(|runtime_module| {
                let module = &runtime_module.module;
                module
                    .definitions
                    .functions
                    .iter()
                    .find(|f| function_name(f) == name && f.publicity.is_importable())
                    .map(|f| (module.name.clone(), f))
            })
            .unwrap_or_else(|| panic!("the runtime to have the function {name}"))
    }

    /// The type of the runtime that represents `type_`, when `type_` is an
    /// external type represented by the runtime.
    pub(super) fn representation(&self, type_: &Arc<Type>) -> Option<Arc<Type>> {
        let (CustomType::Runtime { module, name }, arguments) = self.custom_type(type_)? else {
            return None;
        };
        Some(Arc::new(Type::Named {
            publicity: Publicity::Public,
            package: RUNTIME_PACKAGE.into(),
            module,
            name,
            arguments,
            inferred_variant: None,
        }))
    }

    /// The module and the hooks of `type_`, when it is a type of the runtime
    /// with hooks.
    pub(super) fn type_hooks(&self, type_: &Arc<Type>) -> Option<(EcoString, &'static Hooks)> {
        let (module, name, _) = type_.named_type_information()?;
        // The values of the host are compared, hashed and shown by the host,
        // as the values of `JsValue`.
        let (module, name) = if self.external_val_type(type_) == Some(EXTERNREF) {
            (host::JS_MODULE.into(), "JsValue".into())
        } else {
            (module, name)
        };
        hooks(&module, &name).map(|hooks| (module, hooks))
    }

    /// The hook `name` of the runtime module `module`, with type `type_`.
    pub(super) fn function_hook(
        &mut self,
        module: &EcoString,
        name: &str,
        type_: Arc<Type>,
    ) -> FunctionId {
        self.function_imported(module, &name.into(), &type_)
            .func_id()
    }

    /// `type_` with each external type represented by the runtime replaced
    /// by its representation, at any depth.
    pub(super) fn represent(&self, type_: &Arc<Type>) -> Arc<Type> {
        match type_.as_ref() {
            Type::Named {
                publicity,
                package,
                module,
                name,
                arguments,
                inferred_variant,
            } => {
                let arguments = arguments.iter().map(|a| self.represent(a)).collect();
                if let Some((CustomType::Runtime { module, name }, _)) = self.custom_type(type_) {
                    Arc::new(Type::Named {
                        publicity: Publicity::Public,
                        package: RUNTIME_PACKAGE.into(),
                        module,
                        name,
                        arguments,
                        inferred_variant: None,
                    })
                } else {
                    Arc::new(Type::Named {
                        publicity: *publicity,
                        package: package.clone(),
                        module: module.clone(),
                        name: name.clone(),
                        arguments,
                        inferred_variant: *inferred_variant,
                    })
                }
            }
            Type::Fn { arguments, return_ } => Arc::new(Type::Fn {
                arguments: arguments.iter().map(|a| self.represent(a)).collect(),
                return_: self.represent(return_),
            }),
            Type::Tuple { elements } => Arc::new(Type::Tuple {
                elements: elements.iter().map(|e| self.represent(e)).collect(),
            }),
            Type::Var { type_: var } => match &*var.borrow() {
                TypeVar::Link { type_ } => self.represent(type_),
                TypeVar::Unbound { .. } | TypeVar::Generic { .. } => type_.clone(),
            },
        }
    }

    /// The external function `name` of the runtime, with type `type_` in the
    /// types of the program.
    pub(super) fn function_runtime(
        &mut self,
        module: &EcoString,
        name: &EcoString,
        type_: &Arc<Type>,
    ) -> Id {
        let type_ = self.represent(type_);
        self.function_imported(module, name, &type_)
    }

    /// Registers the types of the runtime, which programs don't import.
    pub(super) fn types_runtime(&mut self) {
        for runtime_module in self.runtime {
            self.add_module_types(&runtime_module.module);
        }
        // The `BitArray` of the prelude is the `Bits` of the runtime.
        let _ = self.types.insert(
            (PRELUDE_MODULE_NAME.into(), "BitArray".into()),
            CustomType::Runtime {
                module: BIT_ARRAY_MODULE.into(),
                name: "Bits".into(),
            },
        );
    }

    /// The type `name` of the runtime module `module`.
    pub(super) fn runtime_named_type(
        &self,
        module: &str,
        name: &str,
        arguments: Vec<Arc<Type>>,
    ) -> Arc<Type> {
        Arc::new(Type::Named {
            publicity: Publicity::Public,
            package: RUNTIME_PACKAGE.into(),
            module: module.into(),
            name: name.into(),
            arguments,
            inferred_variant: None,
        })
    }

    /// The function `name` of the runtime module `module`, with the type
    /// `fn(arguments) -> return_` (see `represent`).
    pub(super) fn runtime_function_id(
        &mut self,
        module: &str,
        name: &str,
        arguments: Vec<Arc<Type>>,
        return_: Arc<Type>,
    ) -> FunctionId {
        let type_ = self.represent(&type_::fn_(arguments, return_));
        self.function_imported(&module.into(), &name.into(), &type_)
            .func_id()
    }
}
