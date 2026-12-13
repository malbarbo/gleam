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

/// The value that the function of a constructor creates.
enum ConstructedValue {
    /// Null of the supertype of the union.
    Null(TypeId),
    Struct {
        type_index: TypeId,
        tag: Option<i32>,
        /// The field of each param, `None` for one that is not stored.
        fields: Vec<Option<u32>>,
    },
}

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
    /// The function of the constructor at `index` of `return_`, whose fields
    /// have the types `params`.
    pub(super) fn variant_constructor(
        &mut self,
        params: Vec<Arc<Type>>,
        return_: Arc<Type>,
        index: usize,
    ) -> FunctionId {
        self.constructed(&return_, index);
        let (custom_type, args) = self.custom_type_expect(&return_);
        let key = match &custom_type {
            CustomType::Union { custom_type } => {
                TypeKey::variant(&return_, &constructor_at(custom_type, index).name)
            }
            CustomType::External(_)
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
            s.code_variant_constructor(&return_, &custom_type, &args, index)
        })
    }

    pub(super) fn ok_variant_constructor(&mut self, ok: Arc<Type>, error: Arc<Type>) -> FunctionId {
        let result = type_::result(ok.clone(), error);
        let index = self.constructor_index(&result, "Ok");
        self.variant_constructor(vec![ok], result, index)
    }

    pub(super) fn error_variant_constructor(
        &mut self,
        ok: Arc<Type>,
        error: Arc<Type>,
    ) -> FunctionId {
        let result = type_::result(ok, error.clone());
        let index = self.constructor_index(&result, "Error");
        self.variant_constructor(vec![error], result, index)
    }

    /// The constructor of the lists of type `list_type` that are not empty:
    /// `fn(rest, first) -> List(a)`.
    pub(super) fn cons_constructor(&mut self, list_type: &Arc<Type>) -> FunctionId {
        let (_, args) = self.definition_expect(list_type);
        let item_type = args.first().expect("list item type").clone();
        self.variant_constructor(
            vec![type_::list(item_type.clone()), item_type],
            list_type.clone(),
            CONS_INDEX,
        )
    }

    fn code_variant_constructor(
        &mut self,
        return_: &Arc<Type>,
        custom_type: &CustomType,
        args: &[Arc<Type>],
        index: usize,
    ) -> FunctionId {
        let (value, types) = match custom_type {
            CustomType::External(_)
            | CustomType::Runtime { .. }
            | CustomType::Array
            | CustomType::Enum { .. } => {
                panic!("external/enum types should not reach code generation")
            }
            CustomType::Struct { custom_type } => {
                let (type_index, types) = self.mono_struct_type_index(return_, custom_type, args);
                let value = ConstructedValue::Struct {
                    type_index,
                    tag: None,
                    fields: self.field_indices(&types),
                };
                (value, types)
            }
            CustomType::Union { custom_type } => {
                let (supertype_index, type_index, types) =
                    self.mono_union_subtype_index(return_, custom_type, index, args);
                let layout = self.union_layout(return_);
                let value = if layout.null() == Some(index) {
                    ConstructedValue::Null(supertype_index)
                } else {
                    ConstructedValue::Struct {
                        type_index,
                        tag: layout.is_tagged().then_some(index as i32),
                        fields: layout.fields(index).to_vec(),
                    }
                };
                (value, types)
            }
        };
        let result_type = self.val_type(return_);
        // Params in Gleam (declaration) order — this is the function signature.
        let params = self
            .val_types(types)
            .into_iter()
            .map(|val_type| self.wasm_local(val_type))
            .collect_vec();

        let mut function = Function::new(self, "_create_variant", &params, &[result_type]);
        let mut instructions = function.extend_instructions(self);
        let _ = match value {
            ConstructedValue::Null(supertype_index) => {
                instructions.ref_null(HeapType::Concrete(supertype_index))
            }
            ConstructedValue::Struct {
                type_index,
                tag,
                fields,
            } => {
                if let Some(tag) = tag {
                    let _ = instructions.i32_const(tag);
                }
                // The params in the order of the struct fields (shared first,
                // then specific), without the ones of unit types, which are
                // not stored.
                let params = fields
                    .iter()
                    .zip(&params)
                    .filter_map(|(field, param)| Some(((*field)?, *param)))
                    .sorted_by_key(|(field, _)| *field);
                for (_, param) in params {
                    let _ = instructions.local_get(param);
                }
                instructions.struct_new(type_index)
            }
        };
        let _ = instructions.end();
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
        if self.error.is_some() {
            // The code is not used, see `val_type`.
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
