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
        self.function_named(module, &name.into(), &type_)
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
    ) -> FunctionId {
        let type_ = self.represent(type_);
        self.function_named(module, name, &type_)
    }

    /// Registers the types of the runtime, which programs don't import.
    pub(super) fn types_runtime(&mut self) {
        for runtime_module in self.program.runtime {
            self.add_module_types(&runtime_module.module);
        }
        // The `BitArray` of the prelude is the `Bits` of the runtime.
        self.types.insert(
            PRELUDE_MODULE_NAME.into(),
            "BitArray".into(),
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
        self.function_runtime(
            &module.into(),
            &name.into(),
            &type_::fn_(arguments, return_),
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn hooks_are_functions_of_the_runtime() {
        let modules = modules();
        for (module, name, hooks) in HOOKS {
            let module = modules
                .iter()
                .find(|runtime| runtime.module.name == *module)
                .unwrap_or_else(|| panic!("the module {module}"));
            // The type of the function `hook`, whose params are all `name`.
            let return_type = |hook: &str, arity: usize| {
                let function = module
                    .module
                    .definitions
                    .functions
                    .iter()
                    .find(|function| function_name(function) == hook)
                    .unwrap_or_else(|| panic!("the hook {hook}"));
                assert!(function.publicity.is_public(), "{hook}");
                assert_eq!(function.arguments.len(), arity, "{hook}");
                for argument in &function.arguments {
                    let (_, argument_name) = argument.type_.named_type_name().expect("a type");
                    assert_eq!(argument_name, *name, "{hook}");
                }
                function.return_type.clone()
            };
            assert!(return_type(hooks.equal, 2).is_bool());
            assert!(return_type(hooks.hash, 1).is_int());
            assert!(return_type(hooks.inspect, 1).is_string());
        }
    }
}
