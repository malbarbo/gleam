// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The closures, the values of the function types: a struct with the code and,
//! in a subtype, the captures. A function without captures that is used as a
//! value has a single closure, and the adapter that it calls ignores the
//! closure.

use super::*;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) struct ClosureType {
    pub(super) type_index: TypeId,
    pub(super) code_type_index: TypeId,
}

/// The closures of the functions without captures, and the codes that they
/// call.
#[derive(Default)]
pub(super) struct Closures {
    /// The closure singleton of each code function.
    globals: HashMap<FunctionId, GlobalId>,
    /// The closure singleton of each function used as a value, by the
    /// qualified name of its type: an external with a generic signature has
    /// one function for all its types.
    functions: HashMap<(FunctionId, EcoString), GlobalId>,
    /// The closure code of each function used as a value, by the qualified
    /// name of its type and the number of its first params that are captures.
    adapters: HashMap<(FunctionId, EcoString, usize), FunctionId>,
}

impl<'a> Generator<'a> {
    /// The closure types of functions with these arguments and return. They
    /// are created once for each signature, in their own rec group:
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
    /// function type, which does not change when the closure type moves.
    fn named_closure_type(
        &mut self,
        arguments: impl IntoIterator<Item = Arc<Type>>,
        return_: Arc<Type>,
    ) -> (EcoString, ClosureType) {
        let arguments = arguments.into_iter().collect_vec();
        let name = qualified_function_type_name(&arguments, &return_);
        let closure = self.closure_type_by_name(name.clone(), arguments, return_);
        (name, closure)
    }

    fn closure_type_by_name(
        &mut self,
        name: EcoString,
        arguments: Vec<Arc<Type>>,
        return_: Arc<Type>,
    ) -> ClosureType {
        if let Some(type_index) = self.wasm_types.closure(&name) {
            return self.closure_type_of(type_index);
        }
        // Computing the val types may define recursive types that move the
        // closure types, so the cache is checked after it.
        let params = self.val_types(arguments.iter().cloned());
        let results = self.val_types([return_]);
        let key = WasmType {
            name: None,
            kind: WasmTypeKind::Closure(params.clone(), results.clone()),
        };
        if let Some(type_index) = self.wasm_types.get(&key) {
            self.wasm_types.insert_closure(name, type_index);
            return self.closure_type_of(type_index);
        }
        let ref_ = |id| {
            ValType::Ref(RefType {
                heap_type: HeapType::Concrete(id),
                nullable: false,
            })
        };
        let ids = self.wasm_module.types.add_rec_group(2, |ids| {
            let &[type_index, code_type_index] = ids else {
                panic!("two closure types");
            };
            let closure_definition = walrus::CompositeType::Struct(walrus::StructType {
                fields: Box::new([FieldType {
                    element_type: StorageType::Val(ref_(code_type_index)),
                    mutable: false,
                }]),
            });
            let code_params = iter::once(ref_(type_index)).chain(params).collect_vec();
            let code_definition = walrus::CompositeType::Function(walrus::FunctionType::new(
                code_params.into_boxed_slice(),
                results.into_boxed_slice(),
            ));
            vec![
                (closure_definition, false, None),
                (code_definition, true, None),
            ]
        });
        let [type_index, code_type_index] = ids[..] else {
            panic!("two closure types");
        };
        let types = &mut self.wasm_module.types;
        let wasm_name = name.replace(" ", "");
        types.get_mut(code_type_index).name = Some(format!("{wasm_name}::code"));
        types.get_mut(type_index).name = Some(wasm_name.to_string());
        self.wasm_types.insert(key, type_index);
        self.wasm_types.insert_closure(name, type_index);
        ClosureType {
            type_index,
            code_type_index,
        }
    }

    fn closure_type_of(&self, type_index: TypeId) -> ClosureType {
        let walrus::CompositeType::Struct(struct_) = self.wasm_module.types.get(type_index).kind()
        else {
            panic!("closure type should be a struct");
        };
        let [
            FieldType {
                element_type:
                    StorageType::Val(ValType::Ref(RefType {
                        heap_type: HeapType::Concrete(code_type_index),
                        ..
                    })),
                ..
            },
        ] = *struct_.fields
        else {
            panic!("closure type field should be a code reference");
        };
        ClosureType {
            type_index,
            code_type_index,
        }
    }

    /// The closure of the code function `code`, a singleton global.
    pub(super) fn closure_global(&mut self, code: FunctionId, closure: &ClosureType) -> GlobalId {
        if let Some(global) = self.closures.globals.get(&code) {
            return *global;
        }
        let name = self.wasm_module.funcs.get(code).name.clone();
        let global = self.wasm_module.globals.add_local(
            self.val_type_ref(closure.type_index),
            false,
            false,
            ConstExpr::Extended(vec![
                walrus::ConstOp::RefFunc(code),
                walrus::ConstOp::StructNew(closure.type_index),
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
        let (name, closure) = self.named_closure_type(arguments, return_);
        let key = (function, name);
        if let Some(global) = self.closures.functions.get(&key) {
            return *global;
        }
        let code = self.closure_adapter(function, type_, &[]);
        let global = self.closure_global(code, &closure);
        let _ = self.closures.functions.insert(key, global);
        global
    }

    /// Pushes the closure of `closure_of`.
    pub(super) fn push_closure_of(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        function: FunctionId,
        type_: &Arc<Type>,
    ) {
        let closure = self.closure_of(function, type_);
        let _ = instructions.global_get(closure);
    }

    /// The code of the closures that call `function`, whose type is `type_`
    /// and whose first params are `captures`. It reads the captures from the
    /// environment of the closure and passes the other params along.
    pub(super) fn closure_adapter(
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
        let name = format!(
            "{}@closure",
            self.wasm_module
                .funcs
                .get(function)
                .name
                .as_deref()
                .unwrap_or("function")
        );
        let closure_param = self.wasm_local(self.val_type_ref(closure.type_index));
        let params = params
            .into_iter()
            .map(|param| self.wasm_local(param))
            .collect_vec();
        let all_params = iter::once(closure_param)
            .chain(params.iter().copied())
            .collect_vec();
        let mut adapter = Function::new(self, &name, &all_params, &results);
        let mut instructions = adapter.extend_instructions(self);
        self.closure_environment_values(&mut instructions, &closure, closure_param, captures);
        for param in params {
            let _ = instructions.local_get(param);
        }
        let _ = instructions.return_call(function).end();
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
        // A capture of a unit type is not stored, see `closure_new`.
        let captures_val_types = self.val_types(
            captures
                .iter()
                .filter(|capture| !self.is_unit(&capture.type_))
                .map(|capture| capture.type_.clone())
                .collect_vec(),
        );
        let fields = iter::once(self.val_type_ref(closure.code_type_index))
            .chain(captures_val_types)
            .map(|val_type| FieldType {
                element_type: StorageType::Val(val_type),
                mutable: false,
            })
            .collect_vec();
        let comp = walrus::CompositeType::Struct(walrus::StructType {
            fields: fields.into_boxed_slice(),
        });
        let types = &mut self.wasm_module.types;
        let id = types.add_composite(comp, true, Some(closure.type_index));
        if types.get(id).name.is_none() {
            let closure_name = types
                .get(closure.type_index)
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

    /// Pushes a new closure of `closure` with the code `code` and an
    /// environment with `captures`, whose values are in `locals`. The
    /// captures of unit types are not stored.
    pub(super) fn closure_new(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        closure: &ClosureType,
        code: FunctionId,
        captures: &[Capture],
        locals: impl IntoIterator<Item = LocalId>,
    ) {
        let environment = self.closure_environment_type(closure, captures);
        let _ = instructions.ref_func(code);
        for (capture, local) in captures.iter().zip(locals) {
            if !self.is_unit(&capture.type_) {
                let _ = instructions.local_get(local);
            }
        }
        let _ = instructions.struct_new(environment);
    }

    /// Pushes the values of `captures` from the environment of the closure
    /// `closure_local`, created by `closure_new`.
    pub(super) fn closure_environment_values(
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
        let environment = self.wasm_local(self.val_type_ref(environment_type));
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
