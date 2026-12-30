# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2026 The Gleam contributors

GLEAM = cargo run --quiet --package gleam --

# Runs a copy of the project in build/$@, with the options $(1) in the place of
# `int`.
define run_with
	rm -rf build/$@
	mkdir -p build/$@
	cp -R src build/$@
	sed -e 's|"\.\./\.\./\.\./|"../../../../../|' -e 's|^int = .*|$(1)|' gleam.toml > build/$@/gleam.toml
	cd build/$@ && $(GLEAM) run --no-print-progress
endef

.PHONY: default
default:
	$(GLEAM) run --no-print-progress

# The options that sgleam uses, which apply to the standard library and not to
# the runtime.
.PHONY: checked
checked:
	$(call run_with,int = "i64"\nint_overflow = "fail"\ncall_lines = true\nfailure = "exception")

# An Int of any size.
.PHONY: big
big:
	$(call run_with,int = "big")

# The lines of $(BEFORE) with the time of $(AFTER) and how many times slower it
# is, from the most to the least.
.PHONY: compare
compare:
	@awk -F '\t' 'NR == FNR { time[$$1] = $$2; next } \
		$$1 in time { printf "%.2f\t%s\t%s\t%s\n", $$2 / time[$$1], time[$$1], $$2, $$1 }' \
		$(BEFORE) $(AFTER) | sort -rn
