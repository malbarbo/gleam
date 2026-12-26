// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2018 The Gleam contributors

use camino::Utf8Path;
use std::process::Command;

const BUILTINS: &str = "builtins-wasm";

fn main() {
    println!("cargo:rerun-if-changed=../{BUILTINS}/src");
    println!("cargo:rerun-if-changed=../{BUILTINS}/Cargo.toml");
    println!("cargo:rerun-if-changed=../{BUILTINS}/Cargo.lock");
    println!("cargo:rerun-if-env-changed=CARGO_HOME");

    // The messages of the panics have the paths of the sources of the
    // crates, which go into each program: they must not tell the home
    // directory of the machine. The flags are separated by `\x1f`, so a path
    // with a space stays one flag.
    let cargo_home = std::env::var_os("CARGO_HOME")
        .map(std::path::PathBuf::from)
        .or_else(|| std::env::home_dir().map(|home| home.join(".cargo")))
        .expect("the directory of cargo, from CARGO_HOME or the home directory");
    let cargo_home = cargo_home
        .to_str()
        .expect("the directory of cargo in UTF-8");
    let rustflags =
        format!("-Clink-arg=--no-merge-data-segments\x1f--remap-path-prefix={cargo_home}=/cargo");

    // The target directory is the one of this build, so a build of the
    // builtins by hand, without these flags, does not change the module
    // that the compiler includes (see `link.rs`).
    let out_dir = std::env::var("OUT_DIR").expect("OUT_DIR, which cargo sets");
    assert!(
        Command::new("cargo")
            .args(["build", "--release", "--target", "wasm32-unknown-unknown"])
            .args(["--target-dir", &out_dir])
            // The flags of the outer build (for example, the instrumentation
            // of a coverage build) are not for the builtins.
            .env("CARGO_ENCODED_RUSTFLAGS", rustflags)
            .env_remove("RUSTFLAGS")
            // `cargo clippy` sets it, and the builtins it builds have other
            // code, which stays in the compiler.
            .env_remove("RUSTC_WORKSPACE_WRAPPER")
            .current_dir(Utf8Path::new("..").join(BUILTINS))
            .status()
            .unwrap_or_else(|_| panic!("Building {BUILTINS}"))
            .success()
    );
}
