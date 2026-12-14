// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The functions of the constructors of the custom types, and which constructors
//! the program uses: a function that reads the fields of a constructor gets its
//! code only when something constructs a value of it.

use super::*;

/// A function of `function_generated_when_constructed` and the code of its body.
type PendingFunction<'a> = (
    FunctionId,
    Box<dyn FnOnce(&mut Generator<'a>) -> FunctionId + 'a>,
);

/// What a value of a constructor is, see `constructed_value`.
pub(super) enum ConstructedValue {
    Null,
    /// The struct of the record, with the fields that it stores after the tag.
    Struct {
        tag: Option<i32>,
    },
}

/// Which constructors the program uses.
#[derive(Default)]
pub(super) struct Constructors<'a> {
    /// The indexes of the constructors with values of each custom type, by
    /// the qualified name of its representation, see `record_constructed`.
    constructed: HashMap<EcoString, HashSet<usize>>,
    /// The functions of constructors without values yet, by the qualified
    /// name of the representation of their type and the index of the
    /// constructor, see `function_generated_when_constructed`.
    pending: HashMap<(EcoString, usize), Vec<PendingFunction<'a>>>,
}

impl<'a> Generator<'a> {
    /// The function of the constructor at `index` of `type_`, which takes its
    /// fields in the order of the definition.
    pub(super) fn function_variant_constructor(
        &mut self,
        type_: &Arc<Type>,
        index: usize,
    ) -> FunctionId {
        let (custom_type, args) = self.custom_type_expect(type_);
        let (definition, key) = match custom_type {
            CustomType::Union { custom_type } => {
                let name = &constructor_at(&custom_type, index).name;
                let key = TypeKey::variant(type_, name);
                (custom_type, key)
            }
            CustomType::Struct { custom_type } => (custom_type, TypeKey::new(type_)),
            CustomType::External(_)
            | CustomType::Enum { .. }
            | CustomType::Runtime { .. }
            | CustomType::Array => panic!("a type of constructors with fields: {type_:?}"),
        };
        let constructor = constructor_at(&definition, index);
        let params = Monomorphizer::variant_constructor(&definition, constructor, &args);
        let generated = GeneratedFunction::VariantConstructor(
            self.val_types(params),
            self.val_type(type_),
            key,
        );

        self.function_generated(generated, |s| s.code_variant_constructor(type_, index))
    }

    pub(super) fn function_ok_variant_constructor(
        &mut self,
        ok: Arc<Type>,
        error: Arc<Type>,
    ) -> FunctionId {
        let result = type_::result(ok, error);
        let index = self.constructor_index(&result, "Ok");
        self.function_variant_constructor(&result, index)
    }

    pub(super) fn function_error_variant_constructor(
        &mut self,
        ok: Arc<Type>,
        error: Arc<Type>,
    ) -> FunctionId {
        let result = type_::result(ok, error);
        let index = self.constructor_index(&result, "Error");
        self.function_variant_constructor(&result, index)
    }

    /// The constructor of the lists of type `list_type` that are not empty:
    /// `fn(rest, first) -> List(a)`.
    pub(super) fn function_cons_constructor(&mut self, list_type: &Arc<Type>) -> FunctionId {
        self.function_variant_constructor(list_type, CONS_INDEX)
    }

    /// What the value of the constructor at `index` of `type_` is, and its record.
    /// The caller makes the value, so it is recorded as constructed.
    pub(super) fn constructed_value(
        &mut self,
        type_: &Arc<Type>,
        index: usize,
    ) -> (ConstructedValue, Record) {
        self.record_constructed(type_, index);
        let (custom_type, args) = self.custom_type_expect(type_);
        match custom_type {
            CustomType::External(_)
            | CustomType::Runtime { .. }
            | CustomType::Array
            | CustomType::Enum { .. } => {
                panic!("external/enum types should not reach code generation")
            }
            CustomType::Struct { custom_type } => {
                let record = self.struct_record(type_, &custom_type, &args);
                (ConstructedValue::Struct { tag: None }, record)
            }
            CustomType::Union { custom_type } => {
                let record = self.variant_record(type_, &custom_type, index, &args);
                let layout = self.union_layout(type_);
                let value = if layout.null() == Some(index) {
                    ConstructedValue::Null
                } else {
                    ConstructedValue::Struct {
                        tag: layout.is_tagged().then_some(index as i32),
                    }
                };
                (value, record)
            }
        }
    }

    fn code_variant_constructor(&mut self, return_: &Arc<Type>, index: usize) -> FunctionId {
        let (value, record) = self.constructed_value(return_, index);
        let result_type = self.val_type(return_);
        // Params in Gleam (declaration) order — this is the function signature.
        let params = self.val_types(record.types().cloned());
        let params = self.wasm_locals(&params);

        let mut function = Function::new(self, "_create_variant", &params, &[result_type]);
        let mut instructions = function.extend_instructions(self);
        let _ = match value {
            ConstructedValue::Null => instructions.ref_null(HeapType::Concrete(record.type_id)),
            ConstructedValue::Struct { tag } => {
                if let Some(tag) = tag {
                    let _ = instructions.i32_const(tag);
                }
                for param in record.stored(params) {
                    let _ = instructions.local_get(param);
                }
                instructions.struct_new(record.type_id)
            }
        };
        function.finish(self)
    }

    /// Like `function_generated`, for a function that reads the fields of
    /// the constructor at `index` of `type_`, like its equality, hash and
    /// inspect. Its body is generated by `code_fn` when the program
    /// constructs values of the constructor (see `record_constructed`), until then
    /// it is unreachable.
    ///
    /// The equality of `T(Int)` in `type T(a) { T(a, List(T(#(a, a)))) }`
    /// reads its list, so it needs the equality of `List(T(#(Int, Int)))`,
    /// which reads `T(#(Int, Int))` only when the program constructs a
    /// `List(T(#(Int, Int)))` that is not empty; otherwise it would need the
    /// equality of every `T(#(…))`. This terminates because the program
    /// constructs values of a finite number of types.
    pub(super) fn function_generated_when_constructed(
        &mut self,
        generated: GeneratedFunction,
        type_: &Arc<Type>,
        index: usize,
        code_fn: impl FnOnce(&mut Self) -> FunctionId + 'a,
    ) -> FunctionId {
        if self.is_constructed(type_, index) {
            return self.function_generated(generated, code_fn);
        }
        if let Some(function) = self.builtins.get(&generated) {
            return function;
        }
        let function = self.generated_placeholder(generated);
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
    /// `function_generated_when_constructed`.
    fn record_constructed(&mut self, type_: &Arc<Type>, index: usize) {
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
