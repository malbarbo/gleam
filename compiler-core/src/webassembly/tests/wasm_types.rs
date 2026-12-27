// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The types of two programs that share Gleam types are the same types for a
//! wasm engine, which compares rec groups by their structure and the order of
//! their members.

use super::*;
use itertools::Itertools;
use pretty_assertions::assert_eq;

/// Gives the same number to the rec groups that are the same for an engine.
#[derive(Default)]
struct Groups {
    numbers: HashMap<String, usize>,
}

/// A type as an engine sees it: its rec group and its position in it.
type CanonicalType = (usize, usize);

impl Groups {
    /// The types of `wasm`, by index.
    fn types(&mut self, wasm: &[u8]) -> Vec<CanonicalType> {
        let mut types: Vec<CanonicalType> = vec![];
        for payload in wasmparser::Parser::new(0).parse_all(wasm) {
            let wasmparser::Payload::TypeSection(reader) = payload.expect("valid wasm") else {
                continue;
            };
            for group in reader {
                let group = group.expect("rec group");
                let first = types.len();
                let reference = |index: Option<u32>| {
                    let index = index.expect("module index") as usize;
                    match types.get(index) {
                        Some((group, position)) => format!("{group}.{position}"),
                        None => format!("rec.{}", index - first),
                    }
                };
                let text = group
                    .types()
                    .map(|type_| canonical_text(type_, &reference))
                    .join("\n");
                let next = self.numbers.len();
                let number = *self.numbers.entry(text).or_insert(next);
                types.extend((0..group.types().len()).map(|position| (number, position)));
            }
        }
        types
    }

    /// The types of `wasm` named `names`.
    fn named(&mut self, wasm: &[u8], names: &[&str]) -> Vec<CanonicalType> {
        let types = self.types(wasm);
        let indexes = indexed_type_names(wasm);
        names
            .iter()
            .map(|name| {
                let (index, _) = indexes
                    .iter()
                    .find(|(_, type_name)| type_name == name)
                    .unwrap_or_else(|| panic!("no type {name} in {indexes:?}"));
                *types.get(*index as usize).expect("type")
            })
            .collect()
    }
}

/// The definition of `type_`, with the types that it references written by
/// `reference`.
fn canonical_text(
    type_: &wasmparser::SubType,
    reference: &impl Fn(Option<u32>) -> String,
) -> String {
    let val_type = |val_type: &wasmparser::ValType| match val_type {
        wasmparser::ValType::Ref(ref_type) => {
            let heap_type = match ref_type.type_index() {
                Some(index) => reference(index.as_module_index()),
                None => format!("{:?}", ref_type.heap_type()),
            };
            format!("ref {} {heap_type}", ref_type.is_nullable())
        }
        wasmparser::ValType::I32
        | wasmparser::ValType::I64
        | wasmparser::ValType::F32
        | wasmparser::ValType::F64
        | wasmparser::ValType::V128 => format!("{val_type:?}"),
    };
    let field = |field: &wasmparser::FieldType| {
        let element = match &field.element_type {
            wasmparser::StorageType::Val(element) => val_type(element),
            wasmparser::StorageType::I8 | wasmparser::StorageType::I16 => {
                format!("{:?}", field.element_type)
            }
        };
        format!("{} {element}", field.mutable)
    };
    let kind = match &type_.composite_type.inner {
        wasmparser::CompositeInnerType::Struct(struct_) => {
            format!("struct({})", struct_.fields.iter().map(field).join(", "))
        }
        wasmparser::CompositeInnerType::Array(array) => format!("array({})", field(&array.0)),
        wasmparser::CompositeInnerType::Func(function) => format!(
            "func({}) -> ({})",
            function.params().iter().map(val_type).join(", "),
            function.results().iter().map(val_type).join(", ")
        ),
        wasmparser::CompositeInnerType::Cont(_) => panic!("unexpected continuation"),
    };
    let supertype = type_
        .supertype_idx
        .map(|index| reference(index.as_module_index()));
    format!("{} {supertype:?} {kind}", type_.is_final)
}

const TYPES: &str = "
pub type A { A(b: B, c: C) }
pub type B { B(f: fn() -> A) }
pub type C { C(f: fn() -> A) }

pub type P { P(is: fn(P) -> Bool, run: fn(P) -> Nil) }

pub type Outer { Outer(p: P, n: Int) }

pub type Rose { Rose(pair: #(Int, Forest)) Leaf(pair: #(Int, Forest), n: Int) }
pub type Forest { Forest(next: fn(Rose) -> Forest) }

fn a() { A(b(), c()) }
fn b() { B(a) }
fn c() { C(a) }
fn p() { P(fn(_) { True }, fn(_) { Nil }) }
fn outer() { Outer(p(), 1) }
fn forest() { Forest(fn(_) { forest() }) }
";

/// The canonical types named `names` of the program with the types of `TYPES`
/// and the body `body`.
fn types_of(groups: &mut Groups, body: &str, names: &[&str]) -> Vec<CanonicalType> {
    let wasm = compile_wasm(&format!("{TYPES}\npub fn main() {{\n{body}\n}}"), vec![]);
    validate_wasm(&wasm);
    groups.named(&wasm, names)
}

fn group_of(type_: Option<&CanonicalType>) -> usize {
    type_.expect("type").0
}

#[test]
fn recursive_types_do_not_depend_on_the_order_of_use() {
    let names = ["A", "B", "C"];
    let mut groups = Groups::default();
    let from_a = types_of(&mut groups, "let a = a() let _ = a.b.f() a.c.f()", &names);
    let from_b = types_of(&mut groups, "let b = b() b.f().c.f()", &names);
    let from_c = types_of(&mut groups, "let c = c() c.f().b.f()", &names);
    assert_eq!(from_a, from_b);
    assert_eq!(from_a, from_c);
    // `B` and `C` have the same fields, and are two types.
    assert!(from_a.iter().all_unique());
    assert!(from_a.iter().map(|(group, _)| group).all_equal());
}

#[test]
fn recursive_types_of_functions_with_the_same_signature() {
    let names = ["P", "fn(my/mod.P)->Bool", "fn(my/mod.P)->Nil"];
    let mut groups = Groups::default();
    let is_first = types_of(&mut groups, "let p = p() let _ = p.is(p) p.run(p)", &names);
    let run_first = types_of(
        &mut groups,
        "let run: fn(P) -> Nil = fn(_) { Nil }
         let p = P(fn(_) { False }, run)
         p.run(p)
         p.is(p)",
        &names,
    );
    assert_eq!(is_first, run_first);
    assert!(is_first.iter().all_unique());
    assert!(is_first.iter().map(|(group, _)| group).all_equal());
}

#[test]
fn type_that_references_a_recursive_type_is_not_in_its_group() {
    let names = ["P", "Outer"];
    let mut groups = Groups::default();
    let outer_first = types_of(&mut groups, "let o = outer() o.p.is(o.p)", &names);
    let p_first = types_of(&mut groups, "let p = p() p.run(p) Outer(p, 1).n", &names);
    assert_eq!(outer_first, p_first);
    assert_ne!(group_of(outer_first.first()), group_of(outer_first.last()));
}

#[test]
fn recursive_types_with_unions_and_tuples() {
    let names = ["Rose", "Forest", "Tuple(Int, Forest)"];
    let mut groups = Groups::default();
    let rose_first = types_of(
        &mut groups,
        "let r = Rose(#(1, forest())) let _ = r.pair.1.next(r) 0",
        &names,
    );
    let forest_first = types_of(
        &mut groups,
        "let f = forest() f.next(Leaf(#(1, f), 2)).next(Rose(#(1, f)))",
        &names,
    );
    assert_eq!(rose_first, forest_first);
    assert!(rose_first.iter().map(|(group, _)| group).all_equal());
}

/// `BitArray` is represented by a type of the runtime, so the function type
/// has two names.
#[test]
fn recursive_type_with_a_type_represented_by_the_runtime() {
    run_ok(
        r#"
type R { R(next: fn(BitArray) -> R, size: Int) }

fn next(bits: BitArray) -> R {
  case bits {
    <<_, rest:bytes>> -> R(fn(_) { next(rest) }, 1)
    _ -> R(next, 0)
  }
}

pub fn main() {
  let r = next(<<1, 2>>)
  assert r.size == 1
  assert r.next(<<>>).next(<<>>).size == 0
}
"#,
    );
}
