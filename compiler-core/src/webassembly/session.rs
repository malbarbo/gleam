// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The programs of a session, which run one after the other in the same host,
//! such as the inputs of a REPL. Each one is a module of its own, with the code
//! of all that it reaches, and what goes from one to the next is the value of
//! the functions that a session computes once, see `Once`. The functions of
//! `Session::shared` are generated only in the first one, and the others call
//! them there.
//!
//! The programs share one linear memory, which the first one defines, with the
//! stack pointer and the data of the functions in Rust. Each program has a copy
//! of the Rust functions that it uses, which find the data and their state at the
//! same addresses. `run`
//! empties the arena and the stack of Rust, where a program that a trap ended
//! left what it was using, so an address is not valid in a later program.
//!
//! A program of a session exports only `run`, which calls its `main`, the value
//! that it computes, and the memory, and the first one exports the stack pointer,
//! the shared functions and the tag of a failure too. It imports what the earlier
//! programs export from the module `repl`.

use super::*;

/// The module of the imports that come from the earlier programs.
pub(super) const SESSION_MODULE: &str = "repl";

/// The tag of a failure, which has no dot, as the names of `Once` do.
const FAILURE_TAG: &str = "failure";

/// The stack pointer of the functions in Rust, which has no dot either.
pub(super) const STACK_POINTER: &str = "stack_pointer";

/// How a program is linked to the programs that ran before it in the same
/// session. It needs `failure = "exception"`, and `stack_overflow = "trap"`, as
/// each program would count the depth of its own calls.
#[derive(Debug, Clone, Copy)]
pub struct Session<'a> {
    pub place: Place<'a>,
    /// Public functions that the first program exports and the others import.
    /// The list and the configuration are the same in every program. Each one
    /// has a body in Gleam and no type variables. It runs in the first program,
    /// with the global of that one.
    pub shared: &'a [WasmFunction],
    /// The function that this program computes, if any, whose value it exports.
    /// The value is null until the program calls the function.
    pub computes: Option<&'a Once>,
}

/// Which program of the session it is.
#[derive(Debug, Clone, Copy)]
pub enum Place<'a> {
    /// It has what all the programs use: the memory, the shared functions, and
    /// the tag of the exception of a failure, so each one catches the failures of
    /// the closures that another one made.
    First,
    Later {
        /// The functions that earlier programs computed.
        computed: &'a [Once],
    },
}

impl<'a> Session<'a> {
    /// The names of the exports of the program that a later one can import from
    /// the module `repl`.
    pub fn exports(&self) -> Vec<EcoString> {
        let mut names = vec![];
        if matches!(self.place, Place::First) {
            names.extend([MEMORY_EXPORT, STACK_POINTER, FAILURE_TAG].map(EcoString::from));
            names.extend(
                self.shared
                    .iter()
                    .map(|shared| export_name(&shared.module, &shared.function)),
            );
        }
        names.extend(self.computes.map(Once::name));
        names
    }

    /// The functions that earlier programs computed.
    fn computed(&self) -> &'a [Once] {
        match self.place {
            Place::First => &[],
            Place::Later { computed } => computed,
        }
    }

    /// Refuses the configuration and the shared functions that a session
    /// cannot have.
    pub(super) fn check(
        &self,
        config: &WebAssemblyConfig,
        all_modules: &HashMap<EcoString, &TypedModule>,
    ) -> Result<(), Error> {
        if config.failure != WasmFailure::Exception {
            return Err(Error::SessionWithoutException);
        }
        if config.int == WasmInt::Big {
            return Err(Error::UnsupportedFeature {
                location: SrcSpan::default(),
                feature: "a session with int = \"big\"".into(),
            });
        }
        if config.stack_overflow == WasmStackOverflow::Fail {
            return Err(Error::SessionWithStackOverflowFail);
        }
        for (index, shared) in self.shared.iter().enumerate() {
            let WasmFunction { module, function } = shared;
            let Some(definition) = public_function(all_modules, shared) else {
                return Err(Error::UnknownSharedFunction {
                    module: module.clone(),
                    function: function.clone(),
                });
            };
            if definition.external_webassembly.is_some()
                || !definition.implementations.supports(Target::WebAssembly)
                || is_generic_type(&function_type(definition))
            {
                return Err(Error::WrongSharedFunction {
                    module: module.clone(),
                    function: function.clone(),
                    location: definition.location,
                });
            }
            let mut computed = self.computes.into_iter().chain(self.computed());
            if self.shared.iter().take(index).any(|other| other == shared)
                || computed.any(|once| once.is(module, function))
            {
                return Err(Error::RepeatedSharedFunction {
                    module: module.clone(),
                    function: function.clone(),
                });
            }
        }
        Ok(())
    }
}

/// The name of the export with the function `function` of the module `module`
/// or with its value, and of its import in the module `repl`.
fn export_name(module: &EcoString, function: &EcoString) -> EcoString {
    ecow::eco_format!("{module}.{function}")
}

/// A public function without arguments whose value is computed once in a
/// session. When its type has variables, only the value with the variables left
/// open is, and the function is generated for the other types as any other.
/// The value has to be a reference that is never null, such as a tuple.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Once {
    pub module: EcoString,
    pub function: EcoString,
}

impl Once {
    /// The name of the export with the value, and of its import in the module
    /// `repl`.
    pub fn name(&self) -> EcoString {
        export_name(&self.module, &self.function)
    }

    fn is(&self, module: &EcoString, function: &EcoString) -> bool {
        self.module == *module && self.function == *function
    }
}

impl<'a> Generator<'a> {
    /// Generates and exports the shared functions, in the first program of a
    /// session.
    pub(super) fn generate_shared_functions(&mut self) {
        let Some(Session {
            place: Place::First,
            shared,
            ..
        }) = self.session
        else {
            return;
        };
        for WasmFunction { module, function } in *shared {
            let type_ = function_type(self.program.function(module, function));
            let id = self.function_named(module, function, &type_);
            let _ = self
                .wasm_module
                .exports
                .add(&export_name(module, function), id);
        }
    }

    /// Whether the function `name` of the module `module` is shared by the
    /// programs of the session.
    pub(super) fn is_shared(&self, module: &EcoString, name: &EcoString) -> bool {
        self.session.is_some_and(|session| {
            session
                .shared
                .iter()
                .any(|shared| shared.module == *module && shared.function == *name)
        })
    }

    /// The import of `function` of the module `module`, when it is shared and
    /// the first program of the session has it. Its name in the module is
    /// `name`.
    pub(super) fn function_of_first_program(
        &mut self,
        function: &TypedFunction,
        module: &EcoString,
        name: &EcoString,
    ) -> Option<FunctionId> {
        let session = self.session?;
        if matches!(session.place, Place::First) || !self.is_shared(module, function_name(function))
        {
            return None;
        }
        let (params, result) = function_type(function).fn_types().expect("function type");
        let params = self.val_types(params);
        let results = self.val_types([result]);
        let export = export_name(module, function_name(function));
        let id = self.function_import(SESSION_MODULE, &export, &params, &results);
        self.wasm_module.funcs.get_mut(id).name = Some(name.to_string());
        self.register_function(name, id);
        Some(id)
    }

    /// Generates the function that the program computes for its session, so its
    /// value is exported even when nothing calls it.
    pub(super) fn generate_computed_value(&mut self) {
        let Some(once) = self.session.and_then(|session| session.computes) else {
            return;
        };
        let type_ = open_type(self.program.function(&once.module, &once.function));
        let _ = self.function_named(&once.module, &once.function, &type_);
    }

    /// The function of a session that computes or reads the value of `function`
    /// of the module `module`, used with type `type_`, when it is computed once.
    /// Its name in the module is `name`.
    pub(super) fn function_computed_once(
        &mut self,
        function: &TypedFunction,
        module: &EcoString,
        type_: &Arc<Type>,
        name: &EcoString,
    ) -> Option<FunctionId> {
        let session = self.session?;
        let is_function = |once: &&Once| once.is(module, function_name(function));
        let computes = session.computes.filter(is_function);
        let once = computes.or_else(|| session.computed().iter().find(is_function))?;
        if qualified_type_name(type_) != qualified_type_name(&open_type(function)) {
            return None;
        }
        let (_, result) = type_.fn_types().expect("function type");
        let val_type = self.val_type(&result);
        let ValType::Ref(RefType {
            nullable: false,
            heap_type: HeapType::Concrete(type_id),
        }) = val_type
        else {
            self.record_error(|_| Error::WrongOnceFunction {
                module: module.clone(),
                function: once.function.clone(),
                location: function.location,
            });
            return None;
        };
        let id = self.allocate_placeholder_function(name, &[], &[val_type]);
        self.register_function(name, id);
        let code = if computes.is_some() {
            self.code_compute_once(function, module, type_, name, once, type_id)
        } else {
            self.code_read_once(name, once, type_id)
        };
        replace_function_body(&mut self.wasm_module, id, code);
        Some(id)
    }

    /// The function that computes the value of `once` in the first call. A
    /// failure leaves it null, so the next call computes it again.
    fn code_compute_once(
        &mut self,
        function: &TypedFunction,
        module: &EcoString,
        type_: &Arc<Type>,
        name: &EcoString,
        once: &Once,
        type_id: TypeId,
    ) -> FunctionId {
        let specialization = self.specializations.allocate();
        let compute = self.code_instance(
            function,
            module,
            type_,
            &ecow::eco_format!("{name}@once"),
            specialization,
            HashMap::new(),
        );
        let export = once.name();
        let null = const_expr_ref_null(type_id);
        let global = self.add_global(&export, val_type_ref_nullable(type_id), null, true);
        let _ = self.wasm_module.exports.add(&export, global);
        let mut code = Function::new(self, name, &[], &[val_type_ref(type_id)]);
        let _ = code
            .extend_instructions(self)
            .global_get(global)
            .ref_is_null()
            .if_(|then| {
                let _ = then.call(compute).global_set(global);
            })
            .global_as_non_null(global);
        code.finish(self)
    }

    /// The function that reads the value of `once`, which an earlier program
    /// computed.
    fn code_read_once(&mut self, name: &EcoString, once: &Once, type_id: TypeId) -> FunctionId {
        let (global, _) = self.wasm_module.add_import_global(
            SESSION_MODULE,
            &once.name(),
            val_type_ref_nullable(type_id),
            true,
            false,
        );
        let mut code = Function::new(self, name, &[], &[val_type_ref(type_id)]);
        let _ = code.extend_instructions(self).global_as_non_null(global);
        code.finish(self)
    }

    /// Adds the tag of a failure, whose exception has a value of `type_`. A
    /// program that is not of a session has its own.
    pub(super) fn add_failure_tag(&mut self, type_: TypeId) -> walrus::TagId {
        match self.session.map(|session| session.place) {
            None => self.wasm_module.tags.add(type_),
            Some(Place::First) => {
                let tag = self.wasm_module.tags.add(type_);
                let _ = self.wasm_module.exports.add(FAILURE_TAG, tag);
                tag
            }
            Some(Place::Later { .. }) => {
                let (tag, _) = self
                    .wasm_module
                    .add_import_tag(SESSION_MODULE, FAILURE_TAG, type_);
                tag
            }
        }
    }

    /// Exports `item`, which is public in the main module, unless the program
    /// is of a session.
    pub(super) fn export_public(&mut self, name: &str, item: impl Into<walrus::ExportItem>) {
        if self.session.is_none() {
            let _ = self.wasm_module.exports.add(name, item);
        }
    }
}
