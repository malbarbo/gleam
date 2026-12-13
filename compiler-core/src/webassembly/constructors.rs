// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The functions of the constructors of the custom types, and which constructors
//! the program uses: a function that reads the fields of a constructor gets its
//! code only when something constructs a value of it.

use super::*;

/// A function of `get_function_constructor` and the code of its body.
type PendingFunction<'a> = (
    FunctionId,
    Box<dyn FnOnce(&mut Generator<'a>) -> FunctionId + 'a>,
);

/// Which constructors the program uses.
#[derive(Default)]
pub(super) struct Constructors<'a> {
    /// The indexes of the constructors with values of each custom type, by
    /// the qualified name of its representation, see `constructed`.
    constructed: HashMap<EcoString, HashSet<usize>>,
    /// The functions of constructors without values yet, by the qualified
    /// name of the representation of their type and the index of the
    /// constructor, see `get_function_constructor`.
    pending: HashMap<(EcoString, usize), Vec<PendingFunction<'a>>>,
}

impl<'a> Generator<'a> {
    pub(super) fn variant_constructor(
        &mut self,
        params: Vec<Arc<Type>>,
        return_: Arc<Type>,
        variant: Variant,
    ) -> FunctionId {
        self.constructed(&return_, variant.index);
        let key = match &variant.custom_type {
            CustomType::Union { .. } => TypeKey::variant(&return_, &variant.constructor().name),
            CustomType::External { .. }
            | CustomType::Enum { .. }
            | CustomType::Struct { .. }
            | CustomType::Runtime { .. }
            | CustomType::Array => TypeKey::new(&return_),
        };
        let builtin = BuiltinFunction::VariantConstructor(
            self.val_types(params.iter().cloned()),
            self.val_type(&return_),
            key,
        );

        self.get_function_builtin(builtin, |s| {
            s.code_variant_constructor_for(return_, variant)
        })
    }

    pub(super) fn ok_variant_constructor(&mut self, ok: Arc<Type>, error: Arc<Type>) -> FunctionId {
        self.variant_constructor(
            vec![ok.clone()],
            type_::result(ok, error),
            self.variant_expect(PRELUDE_MODULE_NAME.into(), "Ok".into()),
        )
    }

    pub(super) fn error_variant_constructor(
        &mut self,
        ok: Arc<Type>,
        error: Arc<Type>,
    ) -> FunctionId {
        self.variant_constructor(
            vec![error.clone()],
            type_::result(ok, error),
            self.variant_expect(PRELUDE_MODULE_NAME.into(), "Error".into()),
        )
    }

    /// The constructor of the lists of type `list_type` that are not empty:
    /// `fn(rest, first) -> List(a)`.
    pub(super) fn cons_constructor(&mut self, list_type: &Arc<Type>) -> FunctionId {
        let (custom_type, args) = self.list_custom_type(list_type);
        let item_type = args.first().expect("list item type").clone();
        self.variant_constructor(
            vec![type_::list(item_type.clone()), item_type],
            list_type.clone(),
            Variant {
                custom_type: CustomType::Union { custom_type },
                index: CONS_INDEX,
            },
        )
    }

    fn code_variant_constructor_for(&mut self, return_: Arc<Type>, variant: Variant) -> FunctionId {
        let (_, _, args) = return_
            .named_type_information()
            .expect("named type information");
        let (type_index, tag, types) = match &variant.custom_type {
            CustomType::External { .. }
            | CustomType::Runtime { .. }
            | CustomType::Array
            | CustomType::Enum { .. } => {
                panic!("external/enum types should not reach code generation")
            }
            CustomType::Struct { custom_type } => {
                let (type_index, types) = self.mono_struct_type_index(&return_, custom_type, &args);
                (type_index, None, types)
            }
            CustomType::Union { custom_type } => {
                let (_, type_index, types) =
                    self.mono_union_subtype_index(&return_, custom_type, variant.index, &args);
                let tag = self
                    .union_layout(&return_)
                    .tagged
                    .then_some(variant.index as i32);
                (type_index, tag, types)
            }
        };
        let (null_supertype, field_mapping) =
            if let CustomType::Union { custom_type } = &variant.custom_type {
                let layout = self.union_layout(&return_);
                let null_supertype = (layout.null_tag == Some(variant.index))
                    .then(|| self.mono_union_supertype_index(&return_, custom_type));
                (null_supertype, layout.fields(variant.index).to_vec())
            } else {
                (None, self.field_indices(&types))
            };
        let result_type = self.val_type(&return_);
        // Params in Gleam (declaration) order — this is the function signature.
        let param_vts = self.val_types(types);
        self.code_variant_constructor(
            type_index,
            tag,
            null_supertype,
            &field_mapping,
            result_type,
            &param_vts,
        )
    }

    fn code_variant_constructor(
        &mut self,
        struct_index: TypeId,
        tag: Option<i32>,
        null_supertype: Option<TypeId>,
        field_mapping: &[Option<u32>],
        result_type: ValType,
        param_vts: &[ValType],
    ) -> FunctionId {
        let param_ids: Vec<LocalId> = param_vts.iter().map(|vt| self.wasm_local(*vt)).collect();

        let mut function = Function::new(self, "_create_variant", &param_ids, &[result_type]);
        let mut instructions = function.extend_instructions(self);
        if let Some(supertype_index) = null_supertype {
            let _ = instructions
                .ref_null(HeapType::Concrete(supertype_index))
                .end();
            return function.finish(self);
        }
        if let Some(tag) = tag {
            let _ = instructions.i32_const(tag);
        }
        // The params in the order of the struct fields (shared first, then
        // specific), without the ones of unit types, which are not stored.
        let params = field_mapping
            .iter()
            .zip(&param_ids)
            .filter_map(|(field_index, param)| Some((field_index.as_ref()?, param)))
            .sorted_by_key(|(field_index, _)| **field_index);
        for (_, param) in params {
            let _ = instructions.local_get(*param);
        }
        let _ = instructions.struct_new(struct_index).end();
        function.finish(self)
    }

    /// Like `get_function_builtin`, for a function that reads the fields of
    /// the constructor at `index` of `type_`, like its equality, hash and
    /// inspect. Its body is generated by `code_fn` when the program
    /// constructs values of the constructor (see `constructed`), until then
    /// it is unreachable.
    ///
    /// The equality of `T(Int)` in `type T(a) { T(a, List(T(#(a, a)))) }`
    /// reads its list, so it needs the equality of `List(T(#(Int, Int)))`,
    /// which reads `T(#(Int, Int))` only when the program constructs a
    /// `List(T(#(Int, Int)))` that is not empty; otherwise it would need the
    /// equality of every `T(#(…))`. This terminates because the program
    /// constructs values of a finite number of types.
    pub(super) fn get_function_constructor(
        &mut self,
        builtin: BuiltinFunction,
        type_: &Arc<Type>,
        index: usize,
        code_fn: impl FnOnce(&mut Self) -> FunctionId + 'a,
    ) -> FunctionId {
        if self.is_constructed(type_, index) {
            return self.get_function_builtin(builtin, code_fn);
        }
        if let Some(function) = self.builtins.get(&builtin) {
            return function;
        }
        let function = self.builtin_placeholder(builtin);
        let key = (qualified_type_name(&self.represent(type_)), index);
        self.constructors
            .pending
            .entry(key)
            .or_default()
            .push((function, Box::new(code_fn)));
        function
    }

    /// Records that the program constructs values of the constructor at
    /// `index` of `type_`, and generates the bodies of its functions, see
    /// `get_function_constructor`.
    pub(super) fn constructed(&mut self, type_: &Arc<Type>, index: usize) {
        let name = qualified_type_name(&self.represent(type_));
        if !self
            .constructors
            .constructed
            .entry(name.clone())
            .or_default()
            .insert(index)
        {
            return;
        }
        for (function, code_fn) in self
            .constructors
            .pending
            .remove(&(name, index))
            .unwrap_or_default()
        {
            let id = code_fn(self);
            replace_function_body(&mut self.wasm_module, function, id);
        }
    }

    /// Whether the program constructs values of the constructor at `index`
    /// of `type_`.
    fn is_constructed(&self, type_: &Arc<Type>, index: usize) -> bool {
        self.constructors
            .constructed
            .get(&qualified_type_name(&self.represent(type_)))
            .is_some_and(|indexes| indexes.contains(&index))
    }
}
