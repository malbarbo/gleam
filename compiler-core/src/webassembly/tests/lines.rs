// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! `call_lines = true`, see `lines`.

use std::collections::HashSet;

use super::{TEST_PACKAGE, compile_wasm_in};
use crate::config::{WasmOptLevel, WebAssemblyConfig};
use crate::webassembly::{Lines, LinesError, LinesFunction};

const SRC: &str = "pub fn main() {
  f(1) + 0
}

fn f(n: Int) -> Int {
  1 + g(n)
}

fn g(n: Int) -> Int {
  let h = fn(x) {
    f(x) + 0
  }
  1 + h(n)
}
";

fn lines(src: &str, config: WebAssemblyConfig) -> Option<Lines> {
    Lines::of(&compile_wasm_in(TEST_PACKAGE, src, vec![], config)).expect("valid section")
}

fn with_lines() -> WebAssemblyConfig {
    WebAssemblyConfig {
        call_lines: true,
        ..WebAssemblyConfig::default()
    }
}

/// The calls of the function named `name`, by their lines.
fn call_lines_of(lines: &Lines, name: &str) -> Vec<u32> {
    let indexes: HashSet<u32> = lines
        .functions
        .iter()
        .filter(|(_, function)| function.name == name)
        .map(|(index, _)| *index)
        .collect();
    let mut found: Vec<u32> = lines
        .calls
        .iter()
        .filter(|((index, _), _)| indexes.contains(index))
        .map(|(_, line)| *line)
        .collect();
    found.sort_unstable();
    found.dedup();
    found
}

#[test]
fn no_section_by_default() {
    assert_eq!(lines(SRC, WebAssemblyConfig::default()), None);
}

/// `wasm-opt` moves the code, so the offsets would be wrong.
#[test]
fn no_section_with_opt_level() {
    let config = WebAssemblyConfig {
        opt_level: WasmOptLevel::O2,
        ..with_lines()
    };
    assert_eq!(lines(SRC, config), None);
}

#[test]
fn functions_and_calls() {
    let lines = lines(SRC, with_lines()).expect("section");
    let file = "src/my/mod.gleam".to_string();
    for name in ["main", "f", "g", "<anonymous>"] {
        assert!(
            lines.functions.values().any(|function| *function
                == LinesFunction {
                    name: name.into(),
                    file: file.clone()
                }),
            "{name} in {:?}",
            lines.functions
        );
    }
    assert_eq!(call_lines_of(&lines, "main"), vec![2]);
    assert_eq!(call_lines_of(&lines, "f"), vec![6]);
    assert_eq!(call_lines_of(&lines, "g"), vec![13]);
    assert_eq!(call_lines_of(&lines, "<anonymous>"), vec![11]);
}

/// Each call of the section is a `call` or a `call_ref` at its offset in
/// the body of its function, which counts from the declarations of the
/// locals.
#[test]
fn offsets_are_calls() {
    let wasm = compile_wasm_in(TEST_PACKAGE, SRC, vec![], with_lines());
    let lines = Lines::of(&wasm).expect("valid section").expect("section");
    let mut calls = HashSet::new();
    let mut index = super::wasm_function_imports(&wasm).len() as u32;
    for payload in wasmparser::Parser::new(0).parse_all(&wasm) {
        if let wasmparser::Payload::CodeSectionEntry(body) = payload.expect("valid wasm") {
            let start = body.range().start;
            let mut reader = body.get_operators_reader().expect("valid wasm");
            while !reader.eof() {
                let (operator, offset) = reader.read_with_offset().expect("valid wasm");
                if matches!(
                    operator,
                    wasmparser::Operator::Call { .. } | wasmparser::Operator::CallRef { .. }
                ) {
                    let _ = calls.insert((index, (offset - start) as u32));
                }
            }
            index += 1;
        }
    }
    assert!(!lines.calls.is_empty());
    for call in lines.calls.keys() {
        assert!(calls.contains(call), "{call:?} is not a call");
    }
}

/// The functions that the compiler writes, such as an equality, have no
/// lines, so their calls get none, even when they are generated while a call
/// of the program is.
#[test]
fn generated_functions_have_no_calls() {
    let src = r#"pub type T {
  T(name: String, next: List(T))
}

pub fn main() {
  T("a", []) == T("b", [])
}
"#;
    let lines = lines(src, with_lines()).expect("section");
    for (index, _) in lines.calls.keys() {
        assert!(
            lines.functions.contains_key(index),
            "a call of the function {index}, which has no lines"
        );
    }
}

/// A module with the section `gleam.lines` of bytes `data`.
fn module_with_section(data: &[u8]) -> Vec<u8> {
    let mut module = wasm_encoder::Module::new();
    let _ = module.section(&wasm_encoder::CustomSection {
        name: crate::webassembly::lines::SECTION.into(),
        data: data.into(),
    });
    module.finish()
}

/// One string, `"a"`, one function, 0, named and filed by the strings
/// `name` and `file`, and no calls.
fn section(name: u8, file: u8) -> Vec<u8> {
    vec![1, 1, b'a', 1, 0, name, file, 0]
}

#[test]
fn valid_section() {
    let lines = Lines::of(&module_with_section(&section(0, 0)))
        .expect("valid section")
        .expect("section");
    assert_eq!(
        lines.functions.get(&0),
        Some(&LinesFunction {
            name: "a".into(),
            file: "a".into()
        })
    );
}

#[test]
fn string_index_past_the_strings() {
    let result = Lines::of(&module_with_section(&section(0, 5)));
    assert!(
        matches!(result, Err(LinesError::StringIndex(5))),
        "{result:?}"
    );
}

#[test]
fn truncated_section() {
    let mut data = section(0, 0);
    let _ = data.pop();
    let result = Lines::of(&module_with_section(&data));
    assert!(matches!(result, Err(LinesError::Parse(_))), "{result:?}");
}

#[test]
fn bytes_after_the_section() {
    let mut data = section(0, 0);
    data.push(0);
    let result = Lines::of(&module_with_section(&data));
    assert!(
        matches!(result, Err(LinesError::TrailingBytes)),
        "{result:?}"
    );
}

/// A module cut in the middle of a section, before the section of lines
/// could be found.
#[test]
fn truncated_module() {
    let mut wasm = module_with_section(&section(0, 0));
    wasm.truncate(wasm.len() - 2);
    let result = Lines::of(&wasm);
    assert!(matches!(result, Err(LinesError::Parse(_))), "{result:?}");
}
