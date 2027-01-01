// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2024 The Gleam contributors

use super::*;
use insta::assert_debug_snapshot;
use insta::assert_snapshot;

#[test]
fn test_shell_program_not_found_error() {
    let cmds = vec!["erlc", "rebar3", "deno", "elixir", "node", "bun", "git"];
    let oses = vec!["macos", "linux"];
    let distros = vec!["ubuntu", "other"];

    for cmd in &cmds {
        for os in &oses {
            if os != &"linux" {
                let err = Error::ShellProgramNotFound {
                    program: cmd.to_string(),
                    os: parse_os(os, "other"),
                }
                .to_diagnostics();
                assert_snapshot!(
                    format!("shell_program_not_found_{cmd}_{os}_other"),
                    err[0].text
                );
            } else {
                for distro in &distros {
                    let err = Error::ShellProgramNotFound {
                        program: cmd.to_string(),
                        os: parse_os(os, distro),
                    }
                    .to_diagnostics();
                    assert_snapshot!(
                        format!("shell_program_not_found_{cmd}_{os}_{distro}"),
                        err[0].text
                    );
                }
            }
        }
    }
}

#[test]
fn hex_session_revoked() {
    let err = Error::HexSessionRevoked.to_diagnostics();
    assert_debug_snapshot!(err[0]);
}

#[test]
fn hex_error_conversion() {
    assert_eq!(
        Error::hex(hexpm::ApiError::OAuthRefreshTokenRejected),
        Error::HexSessionRevoked
    );
}

#[test]
fn test_output_files_already_exist() {
    let file_names = vec![
        ("singular", vec![Utf8PathBuf::from("wibble")]),
        (
            "multiple",
            vec![Utf8PathBuf::from("wibble"), Utf8PathBuf::from("wobble")],
        ),
    ];
    for (group, file_names) in file_names {
        let err = Error::OutputFilesAlreadyExist { file_names };
        assert_snapshot!(
            format!("output_files_already_exist_{group}"),
            err.pretty_string(),
        );
    }
}

#[test]
fn removed_package_names_invalid_with_suggestion() {
    let error = Error::RemovedPackageNamesInvalid {
        packages: vec!["gleam_otp@1".to_string()],
        dependencies: vec!["gleam_stdlib".into(), "gleam_otp".into(), "lustre".into()],
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[test]
fn removed_package_names_invalid_with_multiple_suggestions() {
    let error = Error::RemovedPackageNamesInvalid {
        packages: vec![
            "gleam_otp@1".to_string(),
            "lustre@4".to_string(),
            "Wibble".to_string(),
        ],
        dependencies: vec!["gleam_stdlib".into(), "gleam_otp".into(), "lustre".into()],
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[test]
fn removed_package_names_invalid_without_suggestions() {
    let error = Error::RemovedPackageNamesInvalid {
        packages: vec!["Wibble".to_string()],
        dependencies: vec!["gleam_stdlib".into(), "gleam_otp".into(), "lustre".into()],
    }
    .pretty_string();
    assert_snapshot!(error);
}

// There are 2 separate tests for Windows and for Unix, because on Windows note
// about inability to create symlinks without Developer Mode is shown, so
// snapshots differ.

#[cfg(windows)]
#[test]
fn io_link_file_error_windows() {
    let error = Error::FileIo {
        kind: FileKind::File,
        action: FileIoAction::Link("/dest".into()),
        path: "/src".into(),
        cause: FileIoCause::Other("Critical error!".to_owned()),
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[cfg(windows)]
#[test]
fn io_link_file_error_not_found_windows() {
    let error = Error::FileIo {
        kind: FileKind::File,
        action: FileIoAction::Link("/dest".into()),
        path: "/src".into(),
        cause: FileIoCause::NotFound,
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[cfg(not(windows))]
#[test]
fn io_link_file_error_not_windows() {
    let error = Error::FileIo {
        kind: FileKind::File,
        action: FileIoAction::Link("/dest".into()),
        path: "/src".into(),
        cause: FileIoCause::Other("Critical error!".to_owned()),
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[cfg(not(windows))]
#[test]
fn io_link_file_error_not_found_not_windows() {
    let error = Error::FileIo {
        kind: FileKind::File,
        action: FileIoAction::Link("/dest".into()),
        path: "/src".into(),
        cause: FileIoCause::NotFound,
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[test]
fn io_copy_directory_error() {
    let error = Error::FileIo {
        kind: FileKind::Directory,
        action: FileIoAction::Copy(Some("/dest".into())),
        path: "/src".into(),
        cause: FileIoCause::Other("Critical error!".to_owned()),
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[test]
fn io_copy_directory_not_found_error() {
    let error = Error::FileIo {
        kind: FileKind::Directory,
        action: FileIoAction::Copy(Some("/dest".into())),
        path: "/src".into(),
        cause: FileIoCause::NotFound,
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[test]
fn io_delete_file_error() {
    let error = Error::FileIo {
        kind: FileKind::File,
        action: FileIoAction::Delete,
        path: "/file".into(),
        cause: FileIoCause::Other("Critical error!".to_owned()),
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[test]
fn io_delete_file_not_found_error() {
    let error = Error::FileIo {
        kind: FileKind::File,
        action: FileIoAction::Delete,
        path: "/file".into(),
        cause: FileIoCause::NotFound,
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[test]
fn io_open_file_error() {
    let error = Error::FileIo {
        kind: FileKind::File,
        action: FileIoAction::Open,
        path: "/file".into(),
        cause: FileIoCause::Other("Critical error!".to_owned()),
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[test]
fn io_open_file_not_found_error() {
    let error = Error::FileIo {
        kind: FileKind::File,
        action: FileIoAction::Open,
        path: "/file".into(),
        cause: FileIoCause::NotFound,
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[test]
fn io_parse_file_error() {
    let error = Error::FileIo {
        kind: FileKind::File,
        action: FileIoAction::Parse,
        path: "/file".into(),
        cause: FileIoCause::Other("Critical error!".to_owned()),
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[test]
fn io_parse_file_not_found_error() {
    let error = Error::FileIo {
        kind: FileKind::File,
        action: FileIoAction::Parse,
        path: "/file".into(),
        cause: FileIoCause::NotFound,
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[test]
fn io_read_file_error() {
    let error = Error::FileIo {
        kind: FileKind::File,
        action: FileIoAction::Read,
        path: "/file".into(),
        cause: FileIoCause::Other("Critical error!".to_owned()),
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[test]
fn io_read_file_not_found_error() {
    let error = Error::FileIo {
        kind: FileKind::File,
        action: FileIoAction::Read,
        path: "/file".into(),
        cause: FileIoCause::NotFound,
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[test]
fn io_create_directory_error() {
    let error = Error::FileIo {
        kind: FileKind::Directory,
        action: FileIoAction::Create,
        path: "/dir".into(),
        cause: FileIoCause::Other("Critical error!".to_owned()),
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[test]
fn io_create_directory_not_found_error() {
    let error = Error::FileIo {
        kind: FileKind::Directory,
        action: FileIoAction::Create,
        path: "/dir".into(),
        cause: FileIoCause::NotFound,
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[test]
fn io_write_to_file_error() {
    let error = Error::FileIo {
        kind: FileKind::File,
        action: FileIoAction::WriteTo,
        path: "/file".into(),
        cause: FileIoCause::Other("Critical error!".to_owned()),
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[test]
fn io_write_to_file_not_found_error() {
    let error = Error::FileIo {
        kind: FileKind::File,
        action: FileIoAction::WriteTo,
        path: "/file".into(),
        cause: FileIoCause::NotFound,
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[test]
fn io_find_parent_of_directory_error() {
    let error = Error::FileIo {
        kind: FileKind::Directory,
        action: FileIoAction::FindParent,
        path: "/dir".into(),
        cause: FileIoCause::Other("Critical error!".to_owned()),
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[test]
fn io_find_parent_of_directory_not_found_error() {
    let error = Error::FileIo {
        kind: FileKind::Directory,
        action: FileIoAction::FindParent,
        path: "/dir".into(),
        cause: FileIoCause::NotFound,
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[test]
fn io_canonicalise_file_error() {
    let error = Error::FileIo {
        kind: FileKind::File,
        action: FileIoAction::Canonicalise,
        path: "/file".into(),
        cause: FileIoCause::Other("Critical error!".to_owned()),
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[test]
fn io_canonicalise_file_not_found_error() {
    let error = Error::FileIo {
        kind: FileKind::File,
        action: FileIoAction::Canonicalise,
        path: "/file".into(),
        cause: FileIoCause::NotFound,
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[test]
fn io_update_file_permissions_error() {
    let error = Error::FileIo {
        kind: FileKind::File,
        action: FileIoAction::UpdatePermissions,
        path: "/file".into(),
        cause: FileIoCause::Other("Critical error!".to_owned()),
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[test]
fn io_update_file_permissions_not_found_error() {
    let error = Error::FileIo {
        kind: FileKind::File,
        action: FileIoAction::UpdatePermissions,
        path: "/file".into(),
        cause: FileIoCause::NotFound,
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[test]
fn io_read_metadata_of_file_error() {
    let error = Error::FileIo {
        kind: FileKind::File,
        action: FileIoAction::ReadMetadata,
        path: "/file".into(),
        cause: FileIoCause::Other("Critical error!".to_owned()),
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[test]
fn io_read_metadata_of_file_not_found_error() {
    let error = Error::FileIo {
        kind: FileKind::File,
        action: FileIoAction::ReadMetadata,
        path: "/file".into(),
        cause: FileIoCause::NotFound,
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[test]
fn wrap_with_multibyte_char_at_width_boundary() {
    let input = format!("{}é", "a".repeat(74));
    let wrapped = wrap(&input);
    assert_eq!(wrapped.replace('\n', ""), input);
}

#[test]
fn lsp_message_send_failed() {
    let error = Error::LspMessageSendFailed {
        error: "sending on a disconnected channel".into(),
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[test]
fn lsp_message_receive_failed() {
    let error = Error::LspMessageReceiveFailed {
        error: "disconnected channel".into(),
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[test]
fn added_dependencies_are_already_dev_dependencies() {
    let error = Error::AddedDependenciesAreAlreadyDevDependencies {
        packages: vec!["wibble".into(), "wobble".into(), "woo".into()],
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[test]
fn added_dev_dependencies_are_already_dependencies() {
    let error = Error::AddedDevDependenciesAreAlreadyDependencies {
        packages: vec!["wibble".into(), "wobble".into(), "woo".into()],
    }
    .pretty_string();
    assert_snapshot!(error);
}

#[test]
fn io_metadata_cache_error() {
    let error = Error::FileIo {
        kind: FileKind::File,
        action: FileIoAction::Parse,
        path: "wibble/wobble.cache_meta".into(),
        cause: FileIoCause::CacheMetadataFormatIncorrect,
    }
    .pretty_string();
    assert_snapshot!(error);
}

/// One error of the WebAssembly backend of each kind, with a name.
fn webassembly_errors() -> Vec<(&'static str, crate::webassembly::Error)> {
    use crate::webassembly::Error;
    let location = SrcSpan::new(4, 8);
    let module = EcoString::from("my/mod");
    let definition = Some((module.clone(), location));
    vec![
        (
            "unknown_external_type",
            Error::UnknownExternalType {
                location,
                name: "I31".into(),
            },
        ),
        (
            "unknown_builtin_function",
            Error::UnknownBuiltinFunction {
                location,
                name: "inspekt".into(),
            },
        ),
        (
            "wrong_builtin_function_signature",
            Error::WrongBuiltinFunctionSignature {
                location,
                name: "inspect".into(),
                expected: "fn(a) -> String".into(),
                got: "fn(a) -> Int".into(),
            },
        ),
        (
            "unknown_external_module",
            Error::UnknownExternalModule {
                location,
                module: "wibble".into(),
            },
        ),
        (
            "wrong_wasi_function_signature",
            Error::WrongWasiFunctionSignature {
                location,
                name: "proc_exit".into(),
                expected: "fn(I32) -> Nil".into(),
                got: "fn(F64) -> Nil".into(),
            },
        ),
        (
            "external_outside_stdlib",
            Error::ExternalOutsideStdlib {
                module: module.clone(),
                location,
            },
        ),
        (
            "reserved_module_name",
            Error::ReservedModuleName {
                name: "builtins/dict".into(),
            },
        ),
        (
            "reserved_export_name",
            Error::ReservedExportName {
                module: module.clone(),
                location,
                name: "memory".into(),
            },
        ),
        (
            "wrong_external_type_arity",
            Error::WrongExternalTypeArity {
                location,
                name: "Array".into(),
                expected: 1,
                got: 2,
            },
        ),
        (
            "unsupported_feature",
            Error::UnsupportedFeature {
                location,
                feature: "the type fn(List(Int)) -> Int in a Rust builtin".into(),
            },
        ),
        (
            "int_literal_out_of_range",
            Error::IntLiteralOutOfRange {
                module: module.clone(),
                location,
                value: "2147483648".into(),
                target: "I32".into(),
            },
        ),
        (
            "float_literal_out_of_range",
            Error::FloatLiteralOutOfRange {
                module: module.clone(),
                location,
                value: "3.5e38".into(),
                target: "F32".into(),
            },
        ),
        (
            "type_too_large",
            Error::TypeTooLarge {
                type_: "Tree(#(Int, Int))".into(),
                definition: definition.clone(),
            },
        ),
        (
            "external_type_without_representation",
            Error::ExternalTypeWithoutRepresentation {
                type_: "Pid".into(),
                definition,
            },
        ),
        (
            "catch_without_exception",
            Error::CatchWithoutException {
                module: module.clone(),
                location,
            },
        ),
        (
            "unsupported_unsafe_cast",
            Error::UnsupportedUnsafeCast {
                module: module.clone(),
                location,
                type_: "List(Int)".into(),
            },
        ),
        (
            "generic_local_variable",
            Error::GenericLocalVariable {
                module: module.clone(),
                location,
                name: "identity".into(),
            },
        ),
        ("assert_without_exception", Error::AssertWithoutException),
        ("session_without_exception", Error::SessionWithoutException),
        (
            "session_with_stack_overflow_fail",
            Error::SessionWithStackOverflowFail,
        ),
        (
            "unknown_shared_function",
            Error::UnknownSharedFunction {
                module: module.clone(),
                function: "show".into(),
            },
        ),
        (
            "wrong_shared_function",
            Error::WrongSharedFunction {
                module: module.clone(),
                function: "show".into(),
                location,
            },
        ),
        (
            "repeated_shared_function",
            Error::RepeatedSharedFunction {
                module: module.clone(),
                function: "show".into(),
            },
        ),
        (
            "wrong_once_function",
            Error::WrongOnceFunction {
                module: module.clone(),
                function: "vals".into(),
                location,
            },
        ),
        (
            "open_function_in_once",
            Error::OpenFunctionInOnce {
                module: module.clone(),
                location,
            },
        ),
        (
            "unknown_hook_function",
            Error::UnknownHookFunction {
                option: "start".into(),
                module: module.clone(),
                function: "begin".into(),
            },
        ),
        (
            "unknown_check_module",
            Error::UnknownCheckModule {
                module: module.clone(),
            },
        ),
        (
            "hook_function_without_webassembly",
            Error::HookFunctionWithoutWebAssembly {
                option: "inspect".into(),
                module: module.clone(),
                function: "show".into(),
                location,
            },
        ),
        (
            "wrong_hook_function_signature",
            Error::WrongHookFunctionSignature {
                option: "start".into(),
                module,
                function: "begin".into(),
                location,
                expected: "fn(fn() -> a) -> Nil".into(),
                got: "fn() -> Nil".into(),
            },
        ),
    ]
}

#[test]
fn webassembly_error_messages() {
    for (name, error) in webassembly_errors() {
        let error = Error::WebAssembly {
            path: "src/my/mod.gleam".into(),
            src: "pub fn main() {}\n".into(),
            error,
        };
        assert_snapshot!(format!("webassembly_{name}"), error.pretty_string());
    }
}
