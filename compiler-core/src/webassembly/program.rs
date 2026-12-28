// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The program: its modules, the ones of the runtime, and the functions that
//! the configuration names. It is made once and does not change.

use super::*;

pub(super) struct Program<'a> {
    /// The main module.
    pub(super) module: &'a TypedModule,
    /// The modules of the program, see `program_modules`.
    pub(super) modules: Vec<&'a TypedModule>,
    /// Every module that the compiler received, and the ones of the runtime.
    all_modules: HashMap<EcoString, &'a TypedModule>,
    /// The functions of every module, by module and function name.
    functions: HashMap<(EcoString, EcoString), &'a TypedFunction>,
    /// The lines of every module.
    line_numbers: HashMap<&'a EcoString, &'a LineNumbers>,
    pub(super) runtime: &'a [RuntimeModule],
    pub(super) hooks: HookFunctions,
}

impl<'a> Program<'a> {
    /// The program of the module `name` of `modules`, which do not have the
    /// ones of `runtime`, with the functions `hooks` of the configuration and
    /// the functions `shared` of its session.
    pub(super) fn new(
        name: &EcoString,
        modules: HashMap<EcoString, &'a TypedModule>,
        line_numbers: &'a HashMap<EcoString, LineNumbers>,
        runtime: &'a [RuntimeModule],
        hooks: HookFunctions,
        shared: &[WasmFunction],
    ) -> Result<Self, Error> {
        let mut all_modules = modules;
        let mut line_numbers: HashMap<_, _> = line_numbers.iter().collect();
        for runtime_module in runtime {
            let module = &runtime_module.module;
            if all_modules.insert(module.name.clone(), module).is_some() {
                return Err(Error::ReservedModuleName {
                    name: module.name.clone(),
                });
            }
            let _ = line_numbers.insert(&module.name, &runtime_module.line_numbers);
        }
        let module = find_module(&all_modules, name);
        Ok(Program {
            module,
            modules: program_modules(module, &hooks, shared, &all_modules),
            functions: all_modules
                .values()
                .flat_map(|module| {
                    module.definitions.functions.iter().map(|function| {
                        (
                            (module.name.clone(), function_name(function).clone()),
                            function,
                        )
                    })
                })
                .collect(),
            all_modules,
            line_numbers,
            runtime,
            hooks,
        })
    }

    /// Every module that the compiler received, and the ones of the runtime.
    pub(super) fn all_modules(&self) -> impl Iterator<Item = &'a TypedModule> {
        self.all_modules.values().copied()
    }

    /// The module `name`, or `None` when the compiler did not receive it.
    pub(super) fn find_module(&self, name: &str) -> Option<&'a TypedModule> {
        self.all_modules.get(name).copied()
    }

    /// The module `name`.
    pub(super) fn module_named(&self, name: &EcoString) -> &'a TypedModule {
        find_module(&self.all_modules, name)
    }

    /// The package of the module `module`.
    pub(super) fn module_package(&self, module: &EcoString) -> &'a str {
        &self.module_named(module).type_info.package
    }

    /// Whether the module `module` is of the runtime.
    pub(super) fn is_runtime(&self, module: &EcoString) -> bool {
        self.module_package(module) == RUNTIME_PACKAGE
    }

    /// The path of the source file of `module`, relative to its package.
    pub(super) fn source_file(&self, module: &EcoString) -> EcoString {
        let origin = self.module_named(module).type_info.origin;
        ecow::eco_format!("{}/{module}.gleam", origin.folder_name())
    }

    /// The lines of the source of `module`.
    pub(super) fn lines(&self, module: &EcoString) -> &'a LineNumbers {
        self.line_numbers
            .get(module)
            .unwrap_or_else(|| panic!("the lines of the module {module}"))
    }

    /// The definition of the function `name` of the module `module`.
    pub(super) fn function(&self, module: &EcoString, name: &EcoString) -> &'a TypedFunction {
        self.functions
            .get(&(module.clone(), name.clone()))
            .copied()
            .unwrap_or_else(|| panic!("function not found during code generation: {module}.{name}"))
    }

    /// The module and the location of the definition of the type `name` of
    /// `module`.
    pub(super) fn type_definition(
        &self,
        module: &EcoString,
        name: &EcoString,
    ) -> Option<(EcoString, SrcSpan)> {
        let custom_type = self
            .find_module(module)?
            .definitions
            .custom_types
            .iter()
            .find(|t| t.name == *name)?;
        Some((module.clone(), custom_type.location))
    }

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

    /// Whether the program declares a function of a JavaScript host. The
    /// functions that the runtime declares tell nothing, as it declares the
    /// ones it uses in any program.
    pub(super) fn declares_host_functions(&self) -> bool {
        self.modules
            .iter()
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
            })
    }
}

pub(super) fn find_module<'a>(
    modules: &HashMap<EcoString, &'a TypedModule>,
    name: &EcoString,
) -> &'a TypedModule {
    modules
        .get(name)
        .unwrap_or_else(|| panic!("module not found during code generation: {name}"))
}

/// The modules of the program of `module`: `module`, the first one, the
/// modules of `hooks` and of `shared`, which the program may not import, and the
/// modules that these import, directly or not.
pub(super) fn program_modules<'a>(
    module: &'a TypedModule,
    hooks: &HookFunctions,
    shared: &[WasmFunction],
    all_modules: &HashMap<EcoString, &'a TypedModule>,
) -> Vec<&'a TypedModule> {
    let mut modules: Vec<_> = hooks
        .iter()
        .map(|hook| &hook.module)
        .chain(shared.iter().map(|function| &function.module))
        .map(|module| find_module(all_modules, module))
        .collect();
    modules.push(module);
    imported_modules(modules, all_modules)
}

/// The modules of `modules` and the modules that these import, directly or
/// not, each once, starting with the last of `modules`.
pub(super) fn imported_modules<'a>(
    mut modules: Vec<&'a TypedModule>,
    all_modules: &HashMap<EcoString, &'a TypedModule>,
) -> Vec<&'a TypedModule> {
    let mut seen = HashSet::new();
    let mut program = vec![];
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
                .map(|import| find_module(all_modules, &import.module)),
        );
    }
    program
}
