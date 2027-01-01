// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The programs of a session, which run one after the other in the same host,
//! such as the inputs of a REPL. Each one is a module of its own, with the code
//! of all that it reaches, and what goes from one to the next is the value of
//! the functions that a session computes once, see `Once`, and the global of
//! `global_get` and `global_set`. The functions of `Session::shared` are
//! generated only in the first one, and the others call them there.
//!
//! `==` takes functions by reference, so a program that leaves values for the
//! later ones also gives them the closures of the functions of the modules and
//! of the constructors, and they use these in place of their own, see
//! `closure_of_target`. The first program always does, for what the
//! shared functions return.
//!
//! The programs share one linear memory, which the first one defines, with the
//! stack pointer and the data of the functions in Rust. Each program has a copy
//! of the Rust functions that it uses, which find the data and their state at the
//! same addresses. `run`
//! empties the arena and the stack of Rust, where a program that a trap ended
//! left what it was using, so an address is not valid in a later program.
//!
//! A program of a session exports only `run`, which calls its `main`, the value
//! that it computes, the closures, and the memory, and the first one exports the
//! stack pointer, the shared functions, the global and the tag of a failure too.
//! It imports what the earlier programs export from the module `repl`.

use super::*;

/// The module of the imports that come from the earlier programs.
pub(super) const SESSION_MODULE: &str = "repl";

/// The tag of a failure, which has no dot, as the names of `Once` do.
const FAILURE_TAG: &str = "failure";

/// The stack pointer of the functions in Rust, which has no dot either.
pub(super) const STACK_POINTER: &str = "stack_pointer";

/// The global of `global_get` and `global_set`, which has no dot either.
const STATE: &str = "state";

/// The same global, exported by a program that sets it and can leave a function
/// that does to the later ones. Each of these that reads a value can then call
/// the function, and leave its own closures in the global.
const STATE_SETTER: &str = "state_setter";

/// How a program is linked to the programs that ran before it in the same
/// session. It needs `failure = "exception"`, and `stack_overflow = "trap"`, as
/// each program would count the depth of its own calls.
#[derive(Debug, Clone, Copy)]
pub struct Session<'a> {
    pub place: Place<'a>,
    /// Public functions that the first program exports and the others import.
    /// The list and the configuration are the same in every program. Each one
    /// has a body in Gleam and no type variables. It runs in the first program.
    pub shared: &'a [WasmFunction],
    /// The function that this program computes, if any, whose value it exports.
    /// The value is null until the program calls the function.
    pub computes: Option<&'a Once>,
}

/// Which program of the session it is.
#[derive(Debug, Clone, Copy)]
pub enum Place<'a> {
    /// It has what all the programs use: the memory, the shared functions, the
    /// global, and the tag of the exception of a failure, so each one catches the
    /// failures of the closures that another one made.
    First,
    Later {
        /// `Generated::exports` of the earlier programs that ended well.
        exported: &'a HashSet<EcoString>,
    },
}

impl<'a> Session<'a> {
    /// Whether an earlier program exports `name`.
    fn has_exported(&self, name: &EcoString) -> bool {
        match self.place {
            Place::First => false,
            Place::Later { exported } => exported.contains(name),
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
            if self.shared.iter().take(index).any(|other| other == shared)
                || self.computes.is_some_and(|once| once.is(module, function))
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
/// session. When its type has variables, the program that computes it leaves them
/// open, and the later ones read the same value at any type. Only the code of a
/// function depends on the type: a value that has one with an open type is an
/// error, unless it is an `OnceValue::Function`, which is made again by the first program
/// that reads it at each type. The value has to be a reference that is never
/// null, such as a tuple.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Once {
    pub module: EcoString,
    pub function: EcoString,
    pub value: OnceValue,
}

/// What the value of a `Once` is.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum OnceValue {
    /// Only a function, written there or by its name, so making it at another
    /// type runs no code of the program.
    Function,
    /// Any other, whose expression is at `location`.
    Computed { location: SrcSpan },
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
    /// Generates and exports, in the first program of a session, what all the
    /// programs use.
    pub(super) fn generate_session_items(&mut self) {
        let Some(Session {
            place: Place::First,
            shared,
            ..
        }) = self.session
        else {
            return;
        };
        // The later ones call the shared functions.
        self.leaves_values = true;
        // `link` exports these.
        self.session_exports
            .extend([MEMORY_EXPORT, STACK_POINTER].map(EcoString::from));
        let _ = self.state_global();
        for WasmFunction { module, function } in *shared {
            let type_ = function_type(self.program.function(module, function));
            let id = self.function_named(module, function, &type_);
            self.export_to_session(export_name(module, function), id);
        }
    }

    /// Exports `item` to the later programs of the session.
    fn export_to_session(&mut self, name: EcoString, item: impl Into<walrus::ExportItem>) {
        let _ = self.wasm_module.exports.add(&name, item);
        self.session_exports.push(name);
    }

    /// The global of `global_get` and `global_set`, whose type is the reference
    /// `type_id` or null. A session has a single one, of its first program.
    pub(super) fn add_state_global(&mut self, type_id: TypeId) -> GlobalId {
        if self.session.is_some() {
            self.session_global(STATE.into(), type_id)
        } else {
            let null = const_expr_ref_null(type_id);
            self.add_global("_global", val_type_ref_nullable(type_id), null, true)
        }
    }

    /// The global `export` of the session, a reference `type_id` that is null
    /// until a program sets it: the one of an earlier program, if any has it, or
    /// a new one, which the later ones use.
    fn session_global(&mut self, export: EcoString, type_id: TypeId) -> GlobalId {
        if let Some(global) = self.session_globals.get(&export) {
            return *global;
        }
        let val_type = val_type_ref_nullable(type_id);
        let imported = self
            .session
            .is_some_and(|session| session.has_exported(&export));
        let global = if imported {
            self.import_from_session(&export, val_type, true)
        } else {
            let null = const_expr_ref_null(type_id);
            let global = self.add_global(&export, val_type, null, true);
            self.export_to_session(export.clone(), global);
            global
        };
        let _ = self.session_globals.insert(export, global);
        global
    }

    fn import_from_session(&mut self, name: &str, val_type: ValType, mutable: bool) -> GlobalId {
        let (global, _) =
            self.wasm_module
                .add_import_global(SESSION_MODULE, name, val_type, mutable, false);
        global
    }

    /// The closure of the function `target` used with type `type_`. In a session
    /// it is the one of the first program that gave it to the later ones.
    pub(super) fn closure_of_target(
        &mut self,
        target: StaticTarget<'_>,
        type_: &Arc<Type>,
    ) -> GlobalId {
        let function = self.function_static_target(target, type_);
        let Some(session) = self.session else {
            return self.closure_of(function, type_);
        };
        let name = self.closure_name(target, type_);
        if let Some(global) = self.session_closures.get(&name) {
            return *global;
        }
        let global = if session.has_exported(&name) {
            let val_type = self.val_type(type_);
            self.import_from_session(&name, val_type, false)
        } else {
            self.closure_of(function, type_)
        };
        let _ = self.session_closures.insert(name, global);
        global
    }

    /// The name of the closure of `target` used with type `type_`: the same in
    /// every program of the session, and of no other function. The space keeps it
    /// apart from the other exports.
    fn closure_name(&self, target: StaticTarget<'_>, type_: &Arc<Type>) -> EcoString {
        let type_name = qualified_type_name(type_);
        match target {
            StaticTarget::Function { module, name } => {
                match &self.program.function(module, name).external_webassembly {
                    None => ecow::eco_format!("fn {module}.{name}: {type_name}"),
                    // Two externals of one function are equal, but a builtin can
                    // be another function in the runtime, see `function_external`.
                    Some((external_module, name, _)) => {
                        let place = if self.program.is_runtime(module) {
                            "runtime external"
                        } else {
                            "external"
                        };
                        ecow::eco_format!("{place} {external_module} {name}: {type_name}")
                    }
                }
            }
            // The type has the module, and a constructor is one in it.
            StaticTarget::Constructor(name) => {
                ecow::eco_format!("constructor {name}: {type_name}")
            }
        }
    }

    /// Gives the closures of the program to the later ones, when it can leave
    /// them a value with one: when it computes a value of the session or sets
    /// the global.
    pub(super) fn generate_session_closures(&mut self) {
        let Some(session) = self.session else {
            return;
        };
        // The shared functions can set the global, but return no function that
        // does, so the first program gives one only in a value that it computes.
        let gives_functions = match session.place {
            Place::First => session.computes.is_some(),
            Place::Later { .. } => true,
        };
        if self.sets_state && gives_functions && !session.has_exported(&STATE_SETTER.into()) {
            let global = self.state_global();
            self.export_to_session(STATE_SETTER.into(), global);
        }
        if !self.leaves_values {
            return;
        }
        for (name, global) in std::mem::take(&mut self.session_closures) {
            if !session.has_exported(&name) {
                self.export_to_session(name, global);
            }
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
        let open = export_name(module, function_name(function));
        let computes = session
            .computes
            .filter(|once| once.is(module, function_name(function)));
        if computes.is_none() && !session.has_exported(&open) {
            return None;
        }
        let (_, result) = type_.fn_types().expect("function type");
        let (_, open_result) = open_type(function).fn_types().expect("function type");
        let is_any_type = !self.depends_on_its_variables(&open_result);
        if !is_any_type
            && let Some(Once {
                value: OnceValue::Computed { location },
                ..
            }) = computes
        {
            self.record_error(|_| Error::OpenFunctionInOnce {
                module: module.clone(),
                location: *location,
            });
            return None;
        }
        // The value with the variables left open is the one of every type.
        let reads_open = is_any_type || result.same_as(&open_result);
        let export = if reads_open {
            open
        } else {
            mangle(&open, &result)
        };
        let val_type = self.val_type(&result);
        let ValType::Ref(RefType {
            nullable: false,
            heap_type: HeapType::Concrete(type_id),
        }) = val_type
        else {
            self.record_error(|_| Error::WrongOnceFunction {
                module: module.clone(),
                function: function_name(function).clone(),
                location: function.location,
            });
            return None;
        };
        let global_type = if reads_open {
            self.type_id(&open_result)
        } else {
            type_id
        };
        let id = self.allocate_placeholder_function(name, &[], &[val_type]);
        self.register_function(name, id);
        let global = self.session_global(export, global_type);
        let code = if reads_open && computes.is_none() {
            self.code_read_once(name, global, type_id)
        } else {
            self.code_compute_once(function, module, type_, name, global, type_id)
        };
        replace_function_body(&mut self.wasm_module, id, code);
        Some(id)
    }

    /// The function that computes the value of `global` in the first call. A
    /// failure leaves it null, so the next call computes it again.
    fn code_compute_once(
        &mut self,
        function: &TypedFunction,
        module: &EcoString,
        type_: &Arc<Type>,
        name: &EcoString,
        global: GlobalId,
        type_id: TypeId,
    ) -> FunctionId {
        self.leaves_values = true;
        let specialization = self.specializations.allocate();
        let compute = self.code_instance(
            function,
            module,
            type_,
            &ecow::eco_format!("{name}@once"),
            specialization,
            HashMap::new(),
        );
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

    /// The function that reads the value of `global`, which an earlier program
    /// computed, as a `type_id`. Its type has the same definition, but the module
    /// can have both.
    fn code_read_once(
        &mut self,
        name: &EcoString,
        global: GlobalId,
        type_id: TypeId,
    ) -> FunctionId {
        self.leaves_values |= self
            .session
            .is_some_and(|session| session.has_exported(&STATE_SETTER.into()));
        let mut code = Function::new(self, name, &[], &[val_type_ref(type_id)]);
        let _ = code
            .extend_instructions(self)
            .global_get(global)
            .ref_cast_non_null(HeapType::Concrete(type_id));
        code.finish(self)
    }

    /// Whether the value of `type_`, with its type variables left open, is not
    /// the one of any other type. The representation of the data is the same,
    /// see `unions::NullVariant`, as an open part has no value of its type. But
    /// the code of a function depends on its type, and so does the wasm type of
    /// `is_in_group_of_function`.
    fn depends_on_its_variables(&self, type_: &Arc<Type>) -> bool {
        let mut seen = HashSet::new();
        let mut pending = vec![type_.clone()];
        while let Some(type_) = pending.pop() {
            if !mentions_never(&type_) || !seen.insert(qualified_type_name(&type_)) {
                continue;
            }
            if type_.fn_types().is_some() || self.is_in_group_of_function(&type_) {
                return true;
            }
            pending.extend(type_arguments(&type_));
            pending.extend(self.field_types(&type_));
        }
        false
    }

    /// Whether a function in a value of the custom type `type_` takes or gives
    /// the same custom type. It is then in the rec group of the closure, where
    /// two structs with the same fields are different types.
    fn is_in_group_of_function(&self, type_: &Arc<Type>) -> bool {
        let Some((module, name, _)) = type_.named_type_information() else {
            return false;
        };
        let mut seen = HashSet::new();
        let mut pending: Vec<_> = self
            .field_types(type_)
            .into_iter()
            .map(|type_| (type_, false))
            .collect();
        while let Some((type_, in_function)) = pending.pop() {
            if !seen.insert((qualified_type_name(&type_), in_function)) {
                continue;
            }
            if in_function
                && type_
                    .named_type_information()
                    .is_some_and(|(m, n, _)| m == module && n == name)
            {
                return true;
            }
            let in_function = in_function || type_.fn_types().is_some();
            pending.extend(
                type_arguments(&type_)
                    .into_iter()
                    .chain(self.field_types(&type_))
                    .map(|type_| (type_, in_function)),
            );
        }
        false
    }

    /// The types of the fields of the constructors of `type_`, with each argument
    /// as `never_type` when it is open and as `Nil` otherwise. Only that
    /// matters here, and a type that grows without bound has a finite number of
    /// them.
    fn field_types(&self, type_: &Arc<Type>) -> Vec<Arc<Type>> {
        let Some((
            CustomType::Struct { custom_type } | CustomType::Union { custom_type },
            arguments,
        )) = self.custom_type(type_)
        else {
            return vec![];
        };
        let arguments: Vec<_> = arguments
            .iter()
            .map(|argument| match mentions_never(argument) {
                true => never_type(),
                false => type_::nil(),
            })
            .collect();
        custom_type
            .constructors
            .iter()
            .flat_map(|constructor| {
                Monomorphizer::variant_constructor(&custom_type, constructor, &arguments)
            })
            .collect()
    }

    /// Adds the tag of a failure, whose exception has a value of `type_`. A
    /// program that is not of a session has its own.
    pub(super) fn add_failure_tag(&mut self, type_: TypeId) -> walrus::TagId {
        match self.session.map(|session| session.place) {
            None => self.wasm_module.tags.add(type_),
            Some(Place::First) => {
                let tag = self.wasm_module.tags.add(type_);
                self.export_to_session(FAILURE_TAG.into(), tag);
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

/// Whether `never_type` is in `type_`.
fn mentions_never(type_: &Arc<Type>) -> bool {
    is_never_type(type_) || type_arguments(type_).iter().any(mentions_never)
}
