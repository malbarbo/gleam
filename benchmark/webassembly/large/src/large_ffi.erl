%% SPDX-License-Identifier: Apache-2.0
%% SPDX-FileCopyrightText: 2026 The Gleam contributors
-module(large_ffi).
-export([now/0]).

now() -> erlang:monotonic_time(nanosecond) / 1.0e6.
