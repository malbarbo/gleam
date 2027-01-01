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
use strum::{EnumIter, IntoEnumIterator};

use crate::{
    analyse::{ModuleAnalyzerConstructor, TargetSupport},
    build::Origin,
    config::PackageConfig,
    uid::UniqueIdGenerator,
    warning::{TypeWarningEmitter, WarningEmitter},
};

/// The package of the runtime modules.
pub(super) const RUNTIME_PACKAGE: &str = "gleam_wasm_runtime";

pub(super) const BASE_MODULE: &str = "builtins/base";
pub(super) const ARRAY_MODULE: &str = "builtins/array";
pub(super) const BIT_ARRAY_MODULE: &str = "builtins/bit_array";
pub(super) const DICT_MODULE: &str = "builtins/dict";
pub(super) const DYNAMIC_MODULE: &str = "builtins/dynamic";
pub(super) const FAILURE_MODULE: &str = "builtins/failure";
/// The module of the `Int` of any size, see `integers`.
pub(super) const INTEGER_MODULE: &str = "builtins/integer";
/// The module of the text of an `Int` of 32 or 64 bits.
pub(super) const NUMBER_MODULE: &str = "builtins/number";
/// The module of the values of the host, see `host`.
pub(super) const JS_MODULE: &str = "builtins/js";
pub(super) const STRING_TREE_MODULE: &str = "builtins/string_tree";

/// The modules of the runtime, in an order where a module comes after the
/// modules it imports.
const SOURCES: &[(&str, &str)] = &[
    (BASE_MODULE, include_str!("runtime/base.gleam")),
    (ARRAY_MODULE, include_str!("runtime/array.gleam")),
    (DICT_MODULE, include_str!("runtime/dict.gleam")),
    (
        STRING_TREE_MODULE,
        include_str!("runtime/string_tree.gleam"),
    ),
    (BIT_ARRAY_MODULE, include_str!("runtime/bit_array.gleam")),
    (NUMBER_MODULE, include_str!("runtime/number.gleam")),
    (INTEGER_MODULE, include_str!("runtime/integer.gleam")),
    (DYNAMIC_MODULE, include_str!("runtime/dynamic.gleam")),
    (FAILURE_MODULE, include_str!("runtime/failure.gleam")),
    (JS_MODULE, include_str!("runtime/js.gleam")),
];

/// The types of the runtime that the compiler treats apart: they have `Hooks`,
/// and some of them have a `Cast` and a `Conversion` of their own.
#[derive(Debug, Clone, Copy, PartialEq, Eq, EnumIter)]
pub(super) enum RuntimeType {
    Dict,
    StringTree,
    /// The type that represents `BitArray`.
    Bits,
    Dynamic,
    /// A value of the host.
    JsValue,
}

impl RuntimeType {
    /// The module and the name of the type.
    fn name(self) -> (&'static str, &'static str) {
        match self {
            RuntimeType::Dict => (DICT_MODULE, "Dict"),
            RuntimeType::StringTree => (STRING_TREE_MODULE, "StringTree"),
            RuntimeType::Bits => (BIT_ARRAY_MODULE, "Bits"),
            RuntimeType::Dynamic => (DYNAMIC_MODULE, "Dynamic"),
            RuntimeType::JsValue => (JS_MODULE, "JsValue"),
        }
    }

    /// The type, with `arguments`.
    fn type_(self, arguments: Vec<Arc<Type>>) -> Arc<Type> {
        let (module, name) = self.name();
        runtime_named_type(module, name, arguments)
    }

    /// The type of the runtime that `type_` is. A type of the program that is
    /// represented by one is not it, see `representation`.
    pub(super) fn of(type_: &Arc<Type>) -> Option<RuntimeType> {
        let (module, name) = type_.named_type_name()?;
        RuntimeType::iter().find(|runtime_type| runtime_type.name() == (&module, &name))
    }

    fn hooks(self) -> Hooks {
        match self {
            RuntimeType::Dict => Hooks {
                equal: "dict_equal",
                hash: "dict_hash",
                inspect: "dict_inspect",
            },
            RuntimeType::StringTree => Hooks {
                equal: "string_tree_equal",
                hash: "string_tree_hash",
                inspect: "string_tree_inspect",
            },
            RuntimeType::Bits => Hooks {
                equal: "bit_array_equal",
                hash: "bit_array_hash",
                inspect: "bit_array_inspect",
            },
            RuntimeType::Dynamic => Hooks {
                equal: "dynamic_equal",
                hash: "dynamic_hash",
                inspect: "dynamic_inspect",
            },
            RuntimeType::JsValue => Hooks {
                equal: "js_equal",
                hash: "js_hash",
                inspect: "js_inspect",
            },
        }
    }
}

/// The functions of the runtime that give `==`, `hash` and the text of
/// `string.inspect` of one of its types, when they are not structural.
struct Hooks {
    /// `fn(T, T) -> Bool`.
    equal: &'static str,
    /// `fn(T) -> Int`, consistent with `equal`.
    hash: &'static str,
    /// `fn(T) -> String`.
    inspect: &'static str,
}

/// One of the `Hooks`.
#[derive(Debug, Clone, Copy)]
pub(super) enum Hook {
    Equal,
    Hash,
    Inspect,
}

/// The type `name` of the runtime module `module`.
pub(super) fn runtime_named_type(
    module: impl Into<EcoString>,
    name: impl Into<EcoString>,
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

pub(super) fn dynamic_type() -> Arc<Type> {
    RuntimeType::Dynamic.type_(vec![])
}

/// The type of one level of a `Dynamic`.
pub(super) fn reflection_type() -> Arc<Type> {
    runtime_named_type(DYNAMIC_MODULE, "Reflection", vec![])
}

/// The table of functions of a value in `DOther`.
pub(super) fn vtable_type() -> Arc<Type> {
    runtime_named_type(DYNAMIC_MODULE, "VTable", vec![])
}

pub(super) fn any_ref_type() -> Arc<Type> {
    runtime_named_type(DYNAMIC_MODULE, "AnyRef", vec![])
}

/// `Dict(Dynamic, Dynamic)`.
pub(super) fn dynamic_dict_type() -> Arc<Type> {
    RuntimeType::Dict.type_(vec![dynamic_type(); 2])
}

pub(super) fn array_type(element: Arc<Type>) -> Arc<Type> {
    runtime_named_type(ARRAY_MODULE, "Array", vec![element])
}

/// The type that represents `BitArray`.
pub(super) fn bits_type() -> Arc<Type> {
    RuntimeType::Bits.type_(vec![])
}

/// The type of the bytes of a bit array.
pub(super) fn words_type() -> Arc<Type> {
    runtime_named_type(BIT_ARRAY_MODULE, "Words", vec![])
}

/// The type of a value of the host.
pub(super) fn js_value_type() -> Arc<Type> {
    RuntimeType::JsValue.type_(vec![])
}

pub(super) fn failure_type() -> Arc<Type> {
    runtime_named_type(FAILURE_MODULE, "Failure", vec![])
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
        Some(runtime_named_type(module, name, arguments))
    }

    /// The type of the runtime whose hooks compare, hash and show the values of
    /// `type_`, when it has one.
    pub(super) fn hooked_type(&self, type_: &Arc<Type>) -> Option<RuntimeType> {
        // The values of the host are compared, hashed and shown by the host,
        // as the values of `JsValue`. Without a JavaScript host nothing gives
        // one, so the type has no values.
        if self.javascript_host && self.external_val_type(type_) == Some(EXTERNREF) {
            Some(RuntimeType::JsValue)
        } else {
            RuntimeType::of(type_)
        }
    }

    /// The hook of `runtime_type` for the values of `type_`.
    pub(super) fn function_hook(
        &mut self,
        runtime_type: RuntimeType,
        hook: Hook,
        type_: &Arc<Type>,
    ) -> FunctionId {
        let (module, _) = runtime_type.name();
        let hooks = runtime_type.hooks();
        let (name, params, return_) = match hook {
            Hook::Equal => (hooks.equal, vec![type_.clone(); 2], type_::bool()),
            Hook::Hash => (hooks.hash, vec![type_.clone()], self.machine_int()),
            Hook::Inspect => (hooks.inspect, vec![type_.clone()], type_::string()),
        };
        self.function_named(&module.into(), &name.into(), &type_::fn_(params, return_))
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
                    runtime_named_type(module, name, arguments)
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
    pub(super) fn function_runtime_external(
        &mut self,
        module: &EcoString,
        name: &EcoString,
        type_: &Arc<Type>,
    ) -> FunctionId {
        let type_ = self.represent(type_);
        self.function_named(module, name, &type_)
    }

    /// Registers the types of the runtime, which programs don't import.
    pub(super) fn register_runtime_types(&mut self) {
        for runtime_module in self.program.runtime {
            self.add_module_types(&runtime_module.module);
        }
        // The `BitArray` of the prelude is the `Bits` of the runtime.
        let (module, name) = RuntimeType::Bits.name();
        self.types.insert(
            PRELUDE_MODULE_NAME.into(),
            "BitArray".into(),
            CustomType::Runtime {
                module: module.into(),
                name: name.into(),
            },
        );
    }

    /// The function `name` of the runtime module `module`, with the type
    /// `fn(arguments) -> return_` (see `represent`).
    pub(super) fn function_runtime(
        &mut self,
        module: &str,
        name: &str,
        arguments: Vec<Arc<Type>>,
        return_: Arc<Type>,
    ) -> FunctionId {
        self.function_runtime_external(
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
        for runtime_type in RuntimeType::iter() {
            let (module, name) = runtime_type.name();
            let hooks = runtime_type.hooks();
            let module = modules
                .iter()
                .find(|runtime| runtime.module.name == module)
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
                    assert_eq!(argument_name, name, "{hook}");
                }
                function.return_type.clone()
            };
            assert!(return_type(hooks.equal, 2).is_bool());
            assert!(return_type(hooks.hash, 1).is_int());
            assert!(return_type(hooks.inspect, 1).is_string());
        }
    }
}
