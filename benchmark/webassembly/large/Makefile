# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2026 The Gleam contributors

GLEAM = cargo run --quiet --release --package gleam --

.PHONY: default
default:
	mkdir -p build
	$(GLEAM) run --no-print-progress --target erlang > build/erlang.tsv
	$(GLEAM) run --no-print-progress --target webassembly > build/webassembly.tsv
	@$(MAKE) --no-print-directory -C .. compare BEFORE=large/build/erlang.tsv AFTER=large/build/webassembly.tsv
