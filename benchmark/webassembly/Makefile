# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2026 The Gleam contributors

GLEAM = cargo run --quiet --package gleam --

# The options that sgleam uses, which apply to the standard library and not to
# the runtime.
CHECKED = build/checked

.PHONY: default
default:
	$(GLEAM) run --no-print-progress

.PHONY: checked
checked:
	rm -rf $(CHECKED)
	mkdir -p $(CHECKED)
	cp -R src $(CHECKED)
	sed -e 's|"\.\./\.\./\.\./|"../../../../../|' gleam.toml > $(CHECKED)/gleam.toml
	printf 'int_overflow = "fail"\ncall_lines = true\nfailure = "exception"\n' >> $(CHECKED)/gleam.toml
	cd $(CHECKED) && $(GLEAM) run --no-print-progress

# An Int of any size.
.PHONY: big
big:
	rm -rf build/big
	mkdir -p build/big
	cp -R src build/big
	sed -e 's|"\.\./\.\./\.\./|"../../../../../|' -e 's|^int = .*|int = "big"|' gleam.toml > build/big/gleam.toml
	cd build/big && $(GLEAM) run --no-print-progress

# The lines of $(BEFORE) with the time of $(AFTER) and how many times slower it
# is, from the most to the least.
.PHONY: compare
compare:
	@awk -F '\t' 'NR == FNR { time[$$1] = $$2; next } \
		$$1 in time { printf "%.2f\t%s\t%s\t%s\n", $$2 / time[$$1], time[$$1], $$2, $$1 }' \
		$(BEFORE) $(AFTER) | sort -rn
