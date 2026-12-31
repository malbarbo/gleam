// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The closures, the values of the function types: a struct with the code and,
//! in a subtype, the captures. A function of a module that is used as a value
//! has a single closure, and the adapter that it calls ignores the closure. Each
//! evaluation of a function literal makes a new one.

use super::*;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) struct ClosureType {
    pub(super) type_id: TypeId,
    pub(super) code_type_id: TypeId,
}

impl Instructions<'_, '_> {
    /// `[closure args.. closure] -> [result]`: calls the code of `closure`.
    pub(super) fn call_closure(&mut self, closure: ClosureType, tail: bool) -> &mut Self {
        self.struct_get(closure.type_id, 0)
            .call_ref_maybe_tail(closure.code_type_id, tail)
    }
}

/// The closures of the functions of the modules, and the codes that all the
/// closures call.
#[derive(Default)]
pub(super) struct Closures {
    /// The closure singleton of each code function.
    globals: HashMap<FunctionId, GlobalId>,
    /// The closure code of each function used as a value, by the qualified
    /// name of its type and the number of its first params that are captures.
    adapters: HashMap<(FunctionId, EcoString, usize), FunctionId>,
}

impl<'a> Generator<'a> {
    /// The closure types of functions with these arguments and return. They
    /// are created once for each signature, in their own rec group, unless the
    /// function type is recursive (see `define_types`):
    ///
    /// ```wat
    /// (rec
    ///   (type $closure (sub (struct (field (ref $code)))))
    ///   (type $code (func (param (ref $closure) A...) (result R))))
    /// ```
    ///
    /// `$code` is final and has no supertype, so the type that
    /// `FunctionBuilder::new` adds for a code function is `$code`.
    pub(super) fn closure_type(
        &mut self,
        arguments: impl IntoIterator<Item = Arc<Type>>,
        return_: Arc<Type>,
    ) -> ClosureType {
        self.named_closure_type(arguments, return_).1
    }

    /// The closure type of `closure_type`, with the qualified name of the
    /// function type.
    fn named_closure_type(
        &mut self,
        arguments: impl IntoIterator<Item = Arc<Type>>,
        return_: Arc<Type>,
    ) -> (EcoString, ClosureType) {
        let arguments = arguments.into_iter().collect_vec();
        let name = qualified_function_type_name(&arguments, &return_);
        let type_id = self.declared_type_id(DeclaredType::Function { arguments, return_ });
        (name, self.closure_type_of(type_id))
    }

    fn closure_type_of(&self, type_id: TypeId) -> ClosureType {
        let walrus::CompositeType::Struct(struct_) = self.wasm_module.types.get(type_id).kind()
        else {
            panic!("closure type should be a struct");
        };
        let [
            FieldType {
                element_type:
                    StorageType::Val(ValType::Ref(RefType {
                        heap_type: HeapType::Concrete(code_type_id),
                        ..
                    })),
                ..
            },
        ] = *struct_.fields
        else {
            panic!("closure type field should be a code reference");
        };
        ClosureType {
            type_id,
            code_type_id,
        }
    }

    /// The closure of the code function `code`, a singleton global.
    pub(super) fn closure_global(&mut self, code: FunctionId, closure: &ClosureType) -> GlobalId {
        if let Some(global) = self.closures.globals.get(&code) {
            return *global;
        }
        let name = self.wasm_module.funcs.get(code).name.clone();
        let global = self.wasm_module.globals.add_local(
            val_type_ref(closure.type_id),
            false,
            false,
            ConstExpr::Extended(vec![
                walrus::ConstOp::RefFunc(code),
                walrus::ConstOp::StructNew(closure.type_id),
            ]),
        );
        self.wasm_module.globals.get_mut(global).name = name;
        let _ = self.closures.globals.insert(code, global);
        global
    }

    /// The closure that calls `function`, whose type is `type_`. Its code is
    /// an adapter that drops the closure param.
    pub(super) fn closure_of(&mut self, function: FunctionId, type_: &Arc<Type>) -> GlobalId {
        let (arguments, return_) = type_.fn_types().expect("function type");
        let closure = self.closure_type(arguments, return_);
        let code = self.function_closure_adapter(function, type_, &[]);
        self.closure_global(code, &closure)
    }

    /// Pushes the closure of the function `target` used with type `type_`.
    pub(super) fn push_closure_of(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        target: StaticTarget<'_>,
        type_: &Arc<Type>,
    ) {
        let closure = self.closure_of_target(target, type_);
        let _ = instructions.global_get(closure);
    }

    /// The code of the closures that call `function`, whose type is `type_`
    /// and whose first params are `captures`. It reads the captures from the
    /// environment of the closure and passes the other params along.
    pub(super) fn function_closure_adapter(
        &mut self,
        function: FunctionId,
        type_: &Arc<Type>,
        captures: &[Capture],
    ) -> FunctionId {
        let (arguments, return_) = type_.fn_types().expect("function type");
        let (name, closure) = self.named_closure_type(arguments, return_);
        let key = (function, name, captures.len());
        if let Some(adapter) = self.closures.adapters.get(&key) {
            return *adapter;
        }
        let function_type = self.wasm_module.funcs.get(function).ty();
        let function_type = self.wasm_module.types.get(function_type);
        let (params, results) = (
            function_type
                .params()
                .iter()
                .skip(captures.len())
                .copied()
                .collect_vec(),
            function_type.results().to_vec(),
        );
        let adapter_name = format!(
            "{}@closure",
            self.wasm_module
                .funcs
                .get(function)
                .name
                .as_deref()
                .unwrap_or("function")
        );
        let closure_param = self.wasm_local(val_type_ref(closure.type_id));
        let params = self.wasm_locals(&params);
        let all_params = iter::once(closure_param)
            .chain(params.iter().copied())
            .collect_vec();
        let mut adapter = Function::new(self, &adapter_name, &all_params, &results);
        let mut instructions = adapter.extend_instructions(self);
        self.push_environment_values(&mut instructions, &closure, closure_param, captures);
        for param in params {
            let _ = instructions.local_get(param);
        }
        let _ = instructions.return_call(function);
        let code = adapter.finish(self);
        let _ = self.closures.adapters.insert(key, code);
        if let Some(known) = self.specializations.returned(function) {
            self.specializations.insert_returned(code, known);
        }
        code
    }

    /// The environment type of the closures of `closure` that capture
    /// `captures`. Closures with the same signature and capture val types
    /// share it, and its name comes from the captures of the first one.
    pub(super) fn closure_environment_type(
        &mut self,
        closure: &ClosureType,
        captures: &[Capture],
    ) -> TypeId {
        // A capture of a unit type is not stored, see `push_new_closure`.
        let captures_val_types = self.val_types(
            captures
                .iter()
                .filter(|capture| !self.is_unit(&capture.type_))
                .map(|capture| capture.type_.clone())
                .collect_vec(),
        );
        let comp = immutable_struct(
            iter::once(val_type_ref(closure.code_type_id)).chain(captures_val_types),
        );
        let types = &mut self.wasm_module.types;
        let id = types.add_composite(comp, true, Some(closure.type_id));
        if types.get(id).name.is_none() {
            let closure_name = types
                .get(closure.type_id)
                .name
                .clone()
                .expect("closure type name");
            let captures_names = captures
                .iter()
                .map(|capture| qualified_type_name(&capture.type_).replace(" ", ""))
                .join(",");
            types.get_mut(id).name = Some(format!("{closure_name}::environment({captures_names})"));
        }
        id
    }

    /// Pushes a new closure of `closure` with the code `code` and, when there
    /// are `captures`, an environment with them, whose values are in `locals`.
    /// The captures of unit types are not stored.
    pub(super) fn push_new_closure(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        closure: &ClosureType,
        code: FunctionId,
        captures: &[Capture],
        locals: impl IntoIterator<Item = LocalId>,
    ) {
        let environment = if captures.is_empty() {
            closure.type_id
        } else {
            self.closure_environment_type(closure, captures)
        };
        let _ = instructions.ref_func(code);
        for (capture, local) in captures.iter().zip(locals) {
            if !self.is_unit(&capture.type_) {
                let _ = instructions.local_get(local);
            }
        }
        let _ = instructions.struct_new(environment);
    }

    /// Pushes the values of `captures` from the environment of the closure
    /// `closure_local`, created by `push_new_closure`.
    pub(super) fn push_environment_values(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        closure: &ClosureType,
        closure_local: LocalId,
        captures: &[Capture],
    ) {
        if captures.is_empty() {
            return;
        }
        let environment_type = self.closure_environment_type(closure, captures);
        let environment = self.wasm_local(val_type_ref(environment_type));
        let _ = instructions
            .local_get(closure_local)
            .ref_cast_non_null(HeapType::Concrete(environment_type))
            .local_set(environment);
        let mut field = 1;
        for capture in captures {
            if self.is_unit(&capture.type_) {
                let _ = instructions.i32_const(0);
            } else {
                let _ = instructions
                    .local_get(environment)
                    .struct_get(environment_type, field);
                field += 1;
            }
        }
    }
}
