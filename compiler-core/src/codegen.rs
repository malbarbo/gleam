// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2020 The Gleam contributors

use crate::{
    Result,
    ast::TypedModule,
    build::{
        ErlangAppCodegenConfiguration, ErlangOutput, Module, module_erlang_name,
        package_compiler::StdlibPackage,
    },
    config::PackageConfig,
    erlang,
    error::ShellCommandFailureReason,
    io::{Command, CommandExecutor, FileSystemWriter, Stdio},
    javascript::{self, ModuleConfig},
    webassembly,
};
use ecow::EcoString;
use erlang::escape_atom_string;
use erlang_generation::{ErlangBinaryBuilder, ErlangSourceBuilder};
use itertools::Itertools;
use src_span::LineNumbers;
use std::collections::HashMap;
use std::fmt::Debug;

use camino::Utf8Path;

/// A code generator that creates a .erl Erlang module and record header files
/// for each Gleam module in the package.
#[derive(Debug)]
pub struct Erlang<'a> {
    build_directory: &'a Utf8Path,
    include_directory: &'a Utf8Path,
}

impl<'a> Erlang<'a> {
    pub fn new(build_directory: &'a Utf8Path, include_directory: &'a Utf8Path) -> Self {
        Self {
            build_directory,
            include_directory,
        }
    }

    pub fn render<Writer: FileSystemWriter>(
        &self,
        output: ErlangOutput,
        writer: Writer,
        modules: &[Module],
        root: &Utf8Path,
    ) -> Result<()> {
        for module in modules {
            let erl_name = module.erlang_name();
            self.erlang_module(output, &writer, module, &erl_name, root)?;
            self.erlang_record_headers(&writer, module, &erl_name)?;
        }
        Ok(())
    }

    fn erlang_module<Writer: FileSystemWriter>(
        &self,
        output: ErlangOutput,
        writer: &Writer,
        module: &Module,
        erl_name: &str,
        root: &Utf8Path,
    ) -> Result<()> {
        let line_numbers = LineNumbers::new(&module.code);

        match output {
            ErlangOutput::Binary => {
                let name = format!("{erl_name}.abstr");
                let path = self.build_directory.join(&name);

                let builder = ErlangBinaryBuilder::new(Some(&line_numbers));
                let output = erlang::module(builder, &module.ast, &line_numbers, root);
                tracing::debug!(name = ?name, "Generated Erlang module");
                writer.write_bytes(&path, &output)
            }
            ErlangOutput::Textual => {
                let name = format!("{erl_name}.erl");
                let path = self.build_directory.join(&name);

                let builder = ErlangSourceBuilder::default();
                let output = erlang::module(builder, &module.ast, &line_numbers, root);
                tracing::debug!(name = ?name, "Generated Erlang module");
                writer.write(&path, &output)
            }
        }
    }

    fn erlang_record_headers<Writer: FileSystemWriter>(
        &self,
        writer: &Writer,
        module: &Module,
        erl_name: &str,
    ) -> Result<()> {
        for (name, text) in erlang::records(&module.ast) {
            let name = format!("{erl_name}_{name}.hrl");
            tracing::debug!(name = ?name, "Generated Erlang header");
            writer.write(&self.include_directory.join(name), &text)?;
        }
        Ok(())
    }
}

/// A code generator that creates a .app Erlang application file for the package
#[derive(Debug)]
pub struct ErlangApp<'a> {
    output_directory: &'a Utf8Path,
    config: &'a ErlangAppCodegenConfiguration,
}

impl<'a> ErlangApp<'a> {
    pub fn new(output_directory: &'a Utf8Path, config: &'a ErlangAppCodegenConfiguration) -> Self {
        Self {
            output_directory,
            config,
        }
    }

    pub fn render<Writer: FileSystemWriter>(
        &self,
        writer: Writer,
        config: &PackageConfig,
        compiled_modules: Vec<EcoString>,
    ) -> Result<()> {
        fn tuple(key: &str, value: &str) -> String {
            format!("    {{{key}, {value}}},\n")
        }

        let path = self.output_directory.join(format!("{}.app", config.name));

        let start_module = match config.erlang.application_start_module.as_ref() {
            None => "".into(),
            Some(module) => {
                let module = module_erlang_name(module);
                let argument = match config.erlang.application_start_argument.as_ref() {
                    Some(argument) => argument.as_str(),
                    None => "[]",
                };
                tuple("mod", &format!("{{'{module}', {argument}}}"))
            }
        };

        let modules = compiled_modules
            .into_iter()
            .sorted()
            .map(escape_atom_string)
            .join(",\n               ");

        // TODO: When precompiling for production (i.e. as a precompiled hex
        // package) we will need to exclude the dev deps.
        let applications = config
            .dependencies
            .keys()
            .chain(
                config
                    .dev_dependencies
                    .keys()
                    .take_while(|_| self.config.include_dev_deps),
            )
            // TODO: test this!
            .map(|name| self.config.package_name_overrides.get(name).unwrap_or(name))
            .chain(config.erlang.extra_applications.iter())
            .sorted()
            .join(",\n                    ");

        let text = format!(
            r#"{{application, {package}, [
{start_module}    {{vsn, "{version}"}},
    {{applications, [{applications}]}},
    {{description, "{description}"}},
    {{modules, [{modules}]}},
    {{registered, []}}
]}}.
"#,
            applications = applications,
            description = config.description,
            modules = modules,
            package = config.name,
            start_module = start_module,
            version = config.version,
        );

        writer.write(&path, &text)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TypeScriptDeclarations {
    None,
    Emit,
}

#[derive(Debug)]
pub struct JavaScript<'a> {
    output_directory: &'a Utf8Path,
    prelude_location: &'a Utf8Path,
    project_root: &'a Utf8Path,
    typescript: TypeScriptDeclarations,
    source_map: bool,
}

impl<'a> JavaScript<'a> {
    pub fn new(
        output_directory: &'a Utf8Path,
        typescript: TypeScriptDeclarations,
        source_map: bool,
        prelude_location: &'a Utf8Path,
        project_root: &'a Utf8Path,
    ) -> Self {
        Self {
            prelude_location,
            output_directory,
            project_root,
            typescript,
            source_map,
        }
    }

    pub fn render(
        &self,
        writer: &impl FileSystemWriter,
        modules: &[Module],
        stdlib_package: StdlibPackage,
    ) -> Result<()> {
        for module in modules {
            let js_name = module.name.clone();
            if self.typescript == TypeScriptDeclarations::Emit {
                self.ts_declaration(writer, module, &js_name)?;
            }
            self.js_module(writer, module, &js_name, stdlib_package)?;
        }
        self.write_prelude(writer)?;
        Ok(())
    }

    fn write_prelude(&self, writer: &impl FileSystemWriter) -> Result<()> {
        let rexport = format!("export * from \"{}\";\n", self.prelude_location);
        let prelude_path = &self.output_directory.join("gleam.mjs");

        // This check skips unnecessary `gleam.mjs` writes which confuse
        // watchers and HMR build tools
        if !writer.exists(prelude_path) {
            writer.write(prelude_path, &rexport)?;
        }

        if self.typescript == TypeScriptDeclarations::Emit {
            let rexport = format!(
                "export * from \"{}\";\nexport type * from \"{}\";\n",
                self.prelude_location,
                self.prelude_location.as_str().replace(".mjs", ".d.mts")
            );
            let prelude_declaration_path = &self.output_directory.join("gleam.d.mts");

            // Type declaration may trigger badly configured watchers
            if !writer.exists(prelude_declaration_path) {
                writer.write(prelude_declaration_path, &rexport)?;
            }
        }

        Ok(())
    }

    fn ts_declaration(
        &self,
        writer: &impl FileSystemWriter,
        module: &Module,
        js_name: &str,
    ) -> Result<()> {
        let name = format!("{js_name}.d.mts");
        let path = self.output_directory.join(name);
        let output = javascript::ts_declaration(&module.ast);
        tracing::debug!(name = ?js_name, "Generated TS declaration");
        writer.write(&path, &output)
    }

    fn js_module(
        &self,
        writer: &impl FileSystemWriter,
        module: &Module,
        js_name: &str,
        stdlib_package: StdlibPackage,
    ) -> Result<()> {
        let name = format!("{js_name}.mjs");
        let path = self.output_directory.join(name);
        let line_numbers = LineNumbers::new(&module.code);
        let (output, source_map) = javascript::module(ModuleConfig {
            module: &module.ast,
            line_numbers: &line_numbers,
            path: &module.input_path,
            project_root: self.project_root,
            src: &module.code,
            typescript: self.typescript,
            source_map: self.source_map,
            stdlib_package,
        });
        tracing::debug!(name = ?js_name, "Generated js module");
        writer.write(&path, &output)?;

        if let Some(source_map) = source_map {
            let mut output = Vec::new();
            // We first write to a vector then build a string, hoping that
            // the `sourcemap` crate generated a valid sourcemap. If it
            // did not, it is a bug that should be reported.
            //
            // SourceMap currently does not support being written directly
            // to a string.
            source_map
                .to_writer(&mut output)
                .expect("Failed to write sourcemap to memory.");
            let content =
                String::from_utf8(output).expect("Sourcemap did not generate valid UTF-8.");
            let source_map_path = self.output_directory.join(format!("{js_name}.mjs.map"));
            tracing::debug!(path = ?source_map_path, name = ?js_name, "Emitting sourcemap for module");
            writer.write(&source_map_path, &content)?;
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::io::{FileSystemReader, memory::InMemoryFileSystem};
    use std::collections::HashMap;

    #[test]
    fn app_file_includes_cached_modules() {
        // A warm rebuild recompiles nothing, so every module comes from the
        // `ebin` scan rather than being freshly compiled; they must still be
        // listed in the .app (https://github.com/gleam-lang/gleam/issues/5834).
        let fs = InMemoryFileSystem::new();
        let mut config = PackageConfig::default();
        config.name = "my_app".into();
        let codegen_config = ErlangAppCodegenConfiguration {
            include_dev_deps: false,
            package_name_overrides: HashMap::new(),
        };

        // Module names here are already in Erlang atom form (`@`, not `/`),
        // matching what a real `ebin` scan of `.beam` filenames would yield.
        ErlangApp::new(Utf8Path::new("/ebin"), &codegen_config)
            .render(
                fs.clone(),
                &config,
                vec!["my_app@one".into(), "my_app@two".into()],
            )
            .expect("render .app");

        let app = fs
            .read(Utf8Path::new("/ebin/my_app.app"))
            .expect("read .app");
        insta::assert_snapshot!(app);
    }
}

/// The optimiser of Binaryen.
const WASM_OPT: &str = "wasm-opt";

#[derive(Debug)]
pub struct WebAssembly<'a, Executor> {
    output_directory: &'a Utf8Path,
    config: crate::config::WebAssemblyConfig,
    /// Runs `wasm-opt`, when the configuration has an `opt_level`.
    executor: &'a Executor,
    stdio: Stdio,
}

impl<'a, Executor: CommandExecutor> WebAssembly<'a, Executor> {
    pub fn new(
        output_directory: &'a Utf8Path,
        config: crate::config::WebAssemblyConfig,
        executor: &'a Executor,
        stdio: Stdio,
    ) -> Self {
        Self {
            output_directory,
            config,
            executor,
            stdio,
        }
    }

    /// Writes the JavaScript module of the custom types of each of `modules`
    /// and, when `programs`, generates a WebAssembly module for each one. Each
    /// one is a whole program, so the modules it imports from other packages
    /// must be in `dependencies`.
    pub fn render(
        &self,
        writer: &impl FileSystemWriter,
        modules: &[Module],
        dependencies: &[Module],
        programs: bool,
    ) -> Result<()> {
        for module in modules {
            self.types_module(writer, module)?;
        }
        if programs {
            self.programs(writer, modules, dependencies.iter())?;
        }
        self.write_prelude(writer)
    }

    /// Generates a WebAssembly module for each one of `modules`, a whole
    /// program, with the modules it imports from other packages in
    /// `dependencies`. The last one of two with the same name is the one that
    /// the program has.
    pub fn programs<'m>(
        &self,
        writer: &impl FileSystemWriter,
        modules: &'m [Module],
        dependencies: impl Iterator<Item = &'m Module> + Clone,
    ) -> Result<()> {
        let all = || dependencies.clone().chain(modules);
        let all_modules: HashMap<_, _> = all().map(|m| (m.name.clone(), &m.ast)).collect();
        let all_line_numbers: HashMap<_, _> = all()
            .map(|m| (m.name.clone(), LineNumbers::new(&m.code)))
            .collect();
        let sources: HashMap<_, _> = all().map(|m| (m.name.clone(), m)).collect();
        let runtime = webassembly::runtime_modules();
        for module in modules {
            self.wasm_module(
                writer,
                module,
                &all_modules,
                &all_line_numbers,
                &runtime,
                &sources,
            )?
        }
        Ok(())
    }

    /// Writes the JavaScript module of the custom types of `module`, whose
    /// classes are the values of the custom types that the functions of the
    /// host receive and return.
    fn types_module(&self, writer: &impl FileSystemWriter, module: &Module) -> Result<()> {
        let path = self.output_directory.join(format!("{}.mjs", module.name));
        let line_numbers = LineNumbers::new(&module.code);
        writer.write(&path, &javascript::types_module(&module.ast, &line_numbers))
    }

    /// Writes the `gleam.mjs` of the package, which gives its FFI modules the
    /// JavaScript prelude, with the classes of the values they receive and
    /// return, and the host.
    fn write_prelude(&self, writer: &impl FileSystemWriter) -> Result<()> {
        let path = self.output_directory.join("gleam.mjs");
        if !writer.exists(&path) {
            writer.write(&path, webassembly::PACKAGE_PRELUDE)?;
        }
        Ok(())
    }

    fn wasm_module<Writer: FileSystemWriter>(
        &self,
        writer: &Writer,
        module: &Module,
        all_modules: &HashMap<EcoString, &TypedModule>,
        all_line_numbers: &HashMap<EcoString, LineNumbers>,
        runtime: &[webassembly::RuntimeModule],
        sources: &HashMap<EcoString, &Module>,
    ) -> Result<()> {
        let name = format!("{}.wasm", module.name);
        let path = self.output_directory.join(&name);
        let generated = webassembly::module(
            &module.ast,
            all_modules,
            all_line_numbers,
            runtime,
            &self.config,
            None,
        )
        .map_err(|error| {
            // The location of the error may be in another module.
            let module = error
                .module()
                .and_then(|name| sources.get(name).copied())
                .unwrap_or(module);
            crate::Error::WebAssembly {
                path: module.input_path.clone(),
                src: module.code.clone(),
                error,
            }
        })?;
        tracing::debug!(name = ?name, "Generated WebAssembly module");
        writer.write_bytes(&path, &generated.wasm)?;

        if self.config.opt_level.is_enabled() {
            self.run_wasm_opt(writer, &path)?;
        }

        Ok(())
    }

    /// Optimises the module at `path`. `wasm-opt` writes to another file, which
    /// then replaces the module, so an executor that runs nothing is an error.
    fn run_wasm_opt(&self, writer: &impl FileSystemWriter, path: &Utf8Path) -> Result<()> {
        let optimised = path.with_extension("opt.wasm");
        let status = self.executor.exec(Command {
            program: WASM_OPT.into(),
            args: vec![
                self.config.opt_level.as_flag().into(),
                "--enable-gc".into(),
                "--enable-reference-types".into(),
                "--enable-tail-call".into(),
                "--enable-exception-handling".into(),
                "-o".into(),
                optimised.to_string(),
                path.to_string(),
            ],
            env: vec![],
            cwd: None,
            stdio: self.stdio,
        })?;

        if status != 0 || !writer.exists(&optimised) {
            return Err(crate::Error::ShellCommand {
                program: WASM_OPT.into(),
                reason: ShellCommandFailureReason::Unknown,
            });
        }
        writer.copy(&optimised, path)?;
        writer.delete_file(&optimised)
    }
}

#[cfg(test)]
mod wasm_opt_tests {
    use super::*;
    use crate::{
        config::{WasmOptLevel, WebAssemblyConfig},
        io::{FileSystemReader, memory::InMemoryFileSystem},
    };
    use std::cell::RefCell;

    /// A `wasm-opt` that writes `output`, when there is one, and ends with
    /// `status`.
    struct WasmOpt {
        files: InMemoryFileSystem,
        output: Option<&'static str>,
        status: i32,
        commands: RefCell<Vec<Command>>,
    }

    impl CommandExecutor for WasmOpt {
        fn exec(&self, command: Command) -> Result<i32> {
            if let Some(output) = self.output {
                self.files
                    .write(Utf8Path::new("/out/main.opt.wasm"), output)?;
            }
            self.commands.borrow_mut().push(command);
            Ok(self.status)
        }
    }

    /// The result of `run_wasm_opt` on a module, the module after it, and the
    /// command that it ran.
    fn run(output: Option<&'static str>, status: i32) -> (Result<()>, String, Command) {
        let files = InMemoryFileSystem::new();
        let path = Utf8Path::new("/out/main.wasm");
        files.write(path, "module").expect("write the module");
        let executor = WasmOpt {
            files: files.clone(),
            output,
            status,
            commands: RefCell::default(),
        };
        let config = WebAssemblyConfig {
            opt_level: WasmOptLevel::O2,
            ..WebAssemblyConfig::default()
        };
        let result = WebAssembly::new(Utf8Path::new("/out"), config, &executor, Stdio::Null)
            .run_wasm_opt(&files, path);
        let command = executor.commands.into_inner().pop().expect("a command");
        (result, files.read(path).expect("read the module"), command)
    }

    fn failure() -> Result<()> {
        Err(crate::Error::ShellCommand {
            program: "wasm-opt".into(),
            reason: ShellCommandFailureReason::Unknown,
        })
    }

    #[test]
    fn wasm_opt_replaces_the_module() {
        let (result, module, command) = run(Some("optimised"), 0);
        assert_eq!(result, Ok(()));
        assert_eq!(module, "optimised");
        assert_eq!(command.program, "wasm-opt");
        assert_eq!(command.args.first().map(String::as_str), Some("-O2"));
        assert_eq!(command.stdio, Stdio::Null);
    }

    #[test]
    fn wasm_opt_that_fails_keeps_the_module() {
        let (result, module, _) = run(Some("partial"), 1);
        assert_eq!(result, failure());
        assert_eq!(module, "module");
    }

    #[test]
    fn wasm_opt_that_writes_nothing_is_an_error() {
        let (result, module, _) = run(None, 0);
        assert_eq!(result, failure());
        assert_eq!(module, "module");
    }
}
