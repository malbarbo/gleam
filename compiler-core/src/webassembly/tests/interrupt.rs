// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! `check_interrupt = true`, see `interrupt`. The host is the one of `session`,
//! which asks for a Stop in the third time that a program asks.

use super::session::{VALUES, config, program_with, run_programs, values};
use super::{WasmOutput, for_each_operator, indexed_function_names, wasm_function_imports};
use crate::config::WebAssemblyConfig;
use crate::webassembly::{Place, Session};
use pretty_assertions::assert_eq;

/// The value that the first program computes, with a function that does not
/// end.
const VALUES_SOURCE: &str = r#"
pub fn values() { #(fn() { forever(0) }) }

fn forever(n: Int) -> Int { forever(n + 1) }
"#;

/// What the programs after the first one can call.
const HELPERS: &str = r#"
import failure
import values

@external(webassembly, "builtins", "stack_overflow_try")
fn try_(run: fn() -> a) -> Result(a, Nil)

@external(webassembly, "builtins", "io_print")
fn print(descriptor: Int, text: String) -> Nil

fn forever(n: Int) -> Int { forever(n + 1) }

fn ping(n: Int) -> Int { pong(n + 1) }

fn pong(n: Int) -> Int { ping(n + 1) }

fn count(n: Int) -> Int {
  case n {
    0 -> 0
    _ -> count(n - 1)
  }
}
"#;

fn programs(config: &WebAssemblyConfig, bodies: &[&str]) -> Vec<Vec<u8>> {
    let once = values();
    let computed = std::slice::from_ref(&once);
    let first = Session {
        place: Place::First,
        shared: &[],
        computes: Some(&once),
    };
    let later = Session {
        place: Place::Later { computed },
        shared: &[],
        computes: None,
    };
    let mains = bodies
        .iter()
        .map(|body| (format!("{HELPERS}\npub fn main() {{ {body} }}"), &later));
    let main = "import values pub fn main() { values.values() }";
    std::iter::once((main.to_string(), &first))
        .chain(mains)
        .map(|(main, session)| {
            program_with(config, (VALUES, VALUES_SOURCE), &main, session)
                .expect("wasm codegen failed")
        })
        .collect()
}

fn checks() -> WebAssemblyConfig {
    WebAssemblyConfig {
        check_interrupt: true,
        ..config()
    }
}

/// Runs a program with each of `bodies`, after a first one.
fn run(bodies: &[&str]) -> WasmOutput {
    let output = run_programs(programs(&checks(), bodies));
    assert!(output.status.success(), "{}", output.stderr);
    output
}

/// Nothing after the call runs, and nothing catches the Stop.
#[test]
fn a_stop_ends_the_program_and_not_the_session() {
    let calls = [
        "forever(0)",
        "ping(0)",
        "values.values().0()",
        "failure.catch(fn() { forever(0) })",
        "try_(fn() { forever(0) })",
        "try_(fn() { failure.catch(values.values().0) })",
    ];
    let bodies: Vec<_> = calls
        .iter()
        .flat_map(|call| {
            [
                format!("print(1, \"{call}\") let _ = {call} print(1, \"no\")"),
                "print(1, \", after\n\")".into(),
            ]
        })
        .collect();
    let output = run(&bodies.iter().map(String::as_str).collect::<Vec<_>>());
    let expected: String = calls.map(|call| format!("{call}, after\n")).concat();
    assert_eq!(output.stdout, expected);
    assert_eq!(output.stderr, "stopped\n".repeat(calls.len()));
}

/// The host answers twice that there is no Stop.
#[test]
fn a_program_goes_on_without_a_stop() {
    let output = run(&[
        "assert count(3500) == 0 print(1, \"stopped\")",
        "assert count(2500) == 0 print(1, \"end\")",
    ]);
    assert_eq!(output.stdout, "end");
    assert_eq!(output.stderr, "stopped\n");
}

/// The names of the functions of `wasm` that call the function `name`.
fn callers(wasm: &[u8], name: &str) -> Vec<String> {
    let names = indexed_function_names(wasm);
    let called = names.iter().find(|(_, other)| other == name);
    let mut callers = vec![];
    for_each_operator(wasm, |caller, operator| {
        if let wasmparser::Operator::Call { function_index } = operator
            && called.is_some_and(|(index, _)| *index == function_index)
        {
            callers.push(caller.to_string());
        }
    });
    callers.sort();
    callers
}

/// The runtime and the functions that the compiler writes, as the equality,
/// do not ask.
#[test]
fn only_the_functions_of_the_program_ask() {
    let body = "assert #(count(1), [1.5]) == #(0, [1.5])";
    let program = |config: &WebAssemblyConfig| programs(config, &[body]).pop().expect("a program");
    let wasm = program(&checks());
    assert_eq!(callers(&wasm, "_check_interrupt"), ["count", "main"]);
    let import = ("env".to_string(), "check_interrupt".to_string());
    assert!(wasm_function_imports(&wasm).contains(&import));
    let wasm = program(&config());
    assert!(!wasm_function_imports(&wasm).contains(&import));
}
