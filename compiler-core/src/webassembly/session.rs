// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The programs of a session, which run one after the other in the same host,
//! such as the inputs of a REPL. Each one is a module of its own, with the code
//! of all that it reaches, and what goes from one to the next is the value of
//! the functions that a session computes once, see `Once`.
//!
//! A program of a session exports only `run`, which calls its `main`, the value
//! that it computes, the tag of a failure and the memory. It imports the values
//! of the earlier programs from the module `repl`.

use super::*;

/// The module of the imports that come from the earlier programs.
const SESSION_MODULE: &str = "repl";

/// The tag of a failure, which has no dot, as the names of `Once` do.
const FAILURE_TAG: &str = "failure";

/// How a program is linked to the programs that ran before it in the same
/// session. It needs `failure = "exception"`.
#[derive(Debug, Clone, Copy)]
pub struct Session<'a> {
    /// The function that this program computes, if any, whose value it exports.
    /// The value is null until the program calls the function.
    pub computes: Option<&'a Once>,
    /// The functions that earlier programs computed.
    pub computed: &'a [Once],
    pub tag: FailureTag,
}

/// Which program has the tag of the exception of a failure. All the programs
/// of a session have the same, so each one catches the failures of the
/// closures that another one made.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FailureTag {
    /// This one, which exports it.
    Defined,
    /// An earlier one.
    Imported,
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
        ecow::eco_format!("{}.{}", self.module, self.function)
    }

    fn is(&self, module: &EcoString, function: &EcoString) -> bool {
        self.module == *module && self.function == *function
    }
}

impl<'a> Generator<'a> {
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
        let once = computes.or_else(|| session.computed.iter().find(is_function))?;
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
        match self.session.map(|session| session.tag) {
            None => self.wasm_module.tags.add(type_),
            Some(FailureTag::Defined) => {
                let tag = self.wasm_module.tags.add(type_);
                let _ = self.wasm_module.exports.add(FAILURE_TAG, tag);
                tag
            }
            Some(FailureTag::Imported) => {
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
