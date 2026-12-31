<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# builtins-wasm ABI

Contract between the WebAssembly code generator (`compiler-core/src/webassembly.rs` and `compiler-core/src/webassembly/`),
the Rust runtime in this crate and the `@external(webassembly, ...)` annotations of
the standard library. This file fixes their names, types and memory layout.

A function that the standard library can declare has no `_` at the start of its
name; one that only the generated code calls has it. The name is the type that
the function works on and the operation (`string_find`), or `origin_to_destination`
for a conversion. A test of the compiler compares the first column of the
tables of functions below with the table of `externals.rs`.

Every external function and type lives in the `"builtins"` module. The table in
`compiler-core/src/webassembly/externals.rs` says who implements each function:

- a public function of the runtime written in Gleam (section *Runtime in
  Gleam*).
- a function exported by this crate. The compiler generates the glue that
  copies Gleam values into linear memory and back, from the Gleam type of the
  external function (section *Glue*). One that takes and returns only external
  types of numbers is called without glue.
- the compiler itself, as wasm code that works directly on GC values (section
  *Compiler builtins*).

The standard library does not depend on the choice: a builtin can move between
Rust, Gleam and generated code without changing its name.

The external types are `I32`, `I64`, `F32` and `F64` (numbers), the types of
the runtime written in Gleam and, only for the runtime, `AnyRef` (a value of
any type), `Array(a)` (an immutable array, section *Array*), `Words` and
`Cell`. Outside the standard library, which is the only one that can use
`@external(webassembly, ...)` on a type, a type without constructors whose
name is `I32`, `I64`, `F32` or `F64` is that external type; a value of any
other type without constructors has no representation and is a compile error.

## Glue

### Configuration

The start function calls `_config(float_bits: i32)` once, before anything
else, with 32 or 64. Rust uses it to format/parse `Float` as `f32` when it is
32.

### Memory

Rust owns a bump arena in linear memory, which is also its global allocator.

| Export | Signature | Meaning |
|---|---|---|
| `cabi_realloc` | `(old_ptr: i32, old_size: i32, align: i32, new_size: i32) -> i32` | allocate in the arena (grows memory as needed, traps when it cannot) |
| `arena_mark` | `() -> i32` | current top of the arena |
| `arena_release` | `(mark: i32)` | reset the top to `mark`, or to the start of the arena when it is 0 |

A glue call that lowers a `String` or lifts a `String` or a `Result` does:
`mark = arena_mark()`, lower the arguments (allocating with `cabi_realloc`),
allocate the return area, call, lift the result, then `arena_release(mark)`.
One of numbers leaves the arena alone. Calls may nest (a repr calls Gleam code that calls Rust),
so the arena is never reset to zero in the middle of a program.

The programs of a session share the memory, whose data segments only the first
one writes. Each one starts with an empty arena.

A text whose size is not known before it is written, as the one of `inspect`
and of `echo`, is written from `arena_mark()` on, and so are the bytes that
cross to a JavaScript host. They are not allocated: the code that writes grows
the memory, and reserves what it wrote before it calls anything that allocates
in the arena.

### Layout of values in memory

All sizes are multiples of 8 and every value is 8-aligned. Little endian.

| Gleam type | Size | Layout |
|---|---|---|
| `Int` | 8 | `i64` (sign-extended from `i32` when `Int` is 32 bits; one of any size that does not fit fails with "Int overflow.") |
| `Float` | 8 | `f64` (widened from `f32` when `Float` is 32 bits) |
| `Nil` | 0 | — |
| `String` | 8 | `ptr: u32` at +0, `len: u32` at +4 (bytes, valid UTF-8) |
| `Result(T, E)` | `8 + max(size T, size E)` | `u32` tag at +0 (0 = Ok, 1 = Error), payload at +8 |

A pointer returned by Rust may point anywhere in the arena. The pointer of an
empty `String` may be any value.

### Parameters and results

Parameters are flattened into wasm values:

| Gleam type | wasm params |
|---|---|
| `Int` | `i64` |
| `Float` | `f64` |
| `String` | `ptr: i32, len: i32` |
| an external type of a wasm number, such as `I32` | its wasm type |

Any other parameter type is a compile error.

Results of type `Int` and `Float` are returned directly as `i64` and `f64`,
and one of an external type of a wasm number as its wasm type; `Nil` returns
nothing. `String` and `Result` add a last parameter `ret: i32`, pointing to an
8-aligned area of `size(T)` bytes that Rust fills with the layout above, and
neither holds an external type. Any other result type is a compile error.

When every value crosses as it is, the program calls the function without
glue: an external type of a number, an `Int` of 64 bits and a `Float` of 64
bits.

### Panics

A Rust panic writes `panic: <message>\n` to stderr and traps (`unreachable`).
Only literal messages are printed (`panic!("invalid code point")`); for a
message with arguments the source location is printed instead, because
formatting would bring `core::fmt` into the module.

### Functions

`Int`/`Float` below are the Gleam types.

**int**

| Export | Gleam type | Notes |
|---|---|---|
| `int_to_string` | `fn(Int) -> String` | |

**float**

| Export | Gleam type | Notes |
|---|---|---|
| `float_parse` | `fn(String) -> Result(Float, Nil)` | grammar `[+-]?[0-9]+\.[0-9]+([eE][+-]?[0-9]+)?`; overflow to infinity is `Error` |
| `float_to_string` | `fn(Float) -> String` | shortest round-trip digits (ryu; of the `f32` value when `Float` is 32 bits); same text as `float_to_string` in `gleam_stdlib.mjs`: ECMAScript `Number#toString` layout (exponent form when the decimal exponent is `>= 21` or `< -6`), `+` of the exponent removed, `.0` added before the `e` or at the end when there is no `.` (`1.0e21`, `1.0e-7`, `100.0`); `-0.0` gives `"0.0"`, as in JavaScript; NaN and infinities, which Gleam cannot build but a value of the host can be, give `NaN.0`, `Infinity.0`, `-Infinity.0`, not the `//js(...)` of `gleam_stdlib.mjs` |
| `float_power` | `fn(Float, Float) -> Float` | `pow` of Arm's optimized-routines (`src/pow.rs`), as in glibc and musl |
| `float_logarithm` | `fn(Float) -> Float` | `libm::log` |
| `float_exponential` | `fn(Float) -> Float` | `libm::exp` |
| `float_sin` / `float_cos` | `fn(Float) -> Float` | `libm::sin`, `libm::cos` |
| `float_atan2` / `float_hypot` | `fn(Float, Float) -> Float` | `libm::atan2`, `libm::hypot` |
| `float_random` | `fn() -> Float` | xoshiro256++ seeded once from WASI `random_get`; `[0, 1)` with 53 random bits |

**string** (all indices and lengths in graphemes unless said otherwise)

| Export | Gleam type | Notes |
|---|---|---|
| `string_length` | `fn(String) -> Int` | extended grapheme clusters |
| `grapheme_break` | `fn(Int, Int) -> Int` | whether a grapheme ends between two neighbor code points: 0 never, 1 always, 2 when it depends on the code points before them (flags, emoji sequences, Indic conjuncts); a value that is not a code point counts as U+FFFD |
| `string_lowercase` | `fn(String) -> String` | `str::to_lowercase` (final sigma) |
| `string_uppercase` | `fn(String) -> String` | `str::to_uppercase` |

**io**

| Export | Gleam type | Notes |
|---|---|---|
| `io_print` | `fn(Int, String) -> Nil` | writes the string to a file descriptor, 1 for stdout and 2 for stderr; loops on partial writes, and an error ends the write in silence |

### Raw exports used by compiler builtins

Not callable from Gleam; the compiler calls them from generated code.

| Export | Signature | Meaning |
|---|---|---|
| `_utf_codepoint_repr` | `(codepoint: i32, ptr: i32) -> i32` | writes `//utfcodepoint(c)` at `ptr`, as on JavaScript, returns the length (used by `inspect`) |
| `_print` | `(fd: i32, ptr: i32, len: u32) -> i32` | writes the `len` bytes at `ptr` to `fd`, looping on partial writes like `io_print`; returns the WASI errno (used by `echo` and the failures) |
| `_exit` | `(code: i32) -> !` | ends the program with `code`, by `proc_exit` |
| `_i32_to_str` / `_i64_to_str` | `(n, ptr: i32) -> u32` | writes the decimal text of `n` at `ptr`, returns the length |
| `_f32_to_str` / `_f64_to_str` | `(f, ptr: i32) -> u32` | writes the text of `float_to_string` for `f` at `ptr`, returns the length |

### Memory of `gleam/wasm/memory`

`gleam/wasm/memory` checks that an address and a size are inside the arena
before it calls these.

| Export | Signature | Meaning |
|---|---|---|
| `arena_base` | `() -> u32` | the start of the arena, `__heap_base` aligned to 8 |
| `arena_alloc` | `(size: u32) -> u32` | `size` bytes aligned to 8 in the arena, or `0` when the memory does not grow |

`arena_mark` and `arena_release` are for it too. A function without a result
is `Nil` in Gleam. The loads and the stores are instructions, see "Compiler
builtins".

The runtime has `memory_write_bits(bits: Bits, address: Int) -> Nil`, which
copies a bit array of whole bytes to the memory, and
`memory_read_bits(address: Int, size: Int) -> Bits`.

Indirect calls are fine: the code generator keeps the active element segments
that fill the table. The panic handler still avoids
`core::fmt`, which would bring a lot of code into every program that can panic.

The code generator finds the exports by their names in the export section, so
every export must stay a distinct function: the compiler fails when LTO merges
two with the same body into one.

The module imports `fd_write`, `proc_exit` and `random_get` from
`wasi_snapshot_preview1`.

## Compiler builtins

Generated wasm. `Int` and `Float` follow the configured width. With
`int = "big"` an `Int` has no width: a function whose result is an `Int` gives
the exact one, and one of more than 4194240 bits fails with "Int overflow.".

**Int**

| Name | Gleam type | Semantics |
|---|---|---|
| `int_bitwise_and` / `int_bitwise_or` / `int_bitwise_exclusive_or` | `fn(Int, Int) -> Int` | one instruction; with any size, on the infinite two's complement |
| `int_bitwise_shift_left` | `fn(Int, Int) -> Int` | shift ≥ width gives 0; negative shift is a right shift |
| `int_bitwise_shift_right` | `fn(Int, Int) -> Int` | arithmetic; shift ≥ width gives 0 or -1; negative shift is a left shift |
| `int_to_float` | `fn(Int) -> Float` | `convert_s`; with any size, the nearest one, a tie to the even, or an infinity |
| `int_popcount` | `fn(Int) -> Int` | `popcnt`: the bits set in the width of `Int`; a compile error with any size |

**I32 and I64**

The operations of the wasm numbers, which wrap at their width with any
`Int` and with `int_overflow = "fail"`. In the types, `N` is `I32` or `I64`.

| Name | Gleam type | Semantics |
|---|---|---|
| `i32_add` / `i32_sub` / `i32_mul` / `i64_add` / `i64_sub` / `i64_mul` | `fn(N, N) -> N` | one instruction, modulo 2^32 or 2^64 |
| `i32_and` / `i32_or` / `i32_xor` / `i64_and` / `i64_or` / `i64_xor` | `fn(N, N) -> N` | one instruction |
| `i32_shift_left` / `i64_shift_left` | `fn(N, Int) -> N` | `shl`; the amount is modulo the width |
| `i32_shift_right` / `i64_shift_right` | `fn(N, Int) -> N` | `shr_s`; the amount is modulo the width |
| `i32_shift_right_unsigned` / `i64_shift_right_unsigned` | `fn(N, Int) -> N` | `shr_u`; the amount is modulo the width |

**Conversions of numbers**

| Name | Gleam type | Semantics |
|---|---|---|
| `i32_to_int` / `i64_to_int` | `fn(I32) -> Int` / `fn(I64) -> Int` | sign-extended or wrapped to the width of `Int` |
| `int_to_i32` / `int_to_i64` | `fn(Int) -> I32` / `fn(Int) -> I64` | wrapped or sign-extended; with any size, the low bits |
| `int_to_integer` / `integer_to_int` | `fn(Int) -> Integer` / `fn(Integer) -> Int` | only for the runtime, whose `Int` is a machine integer: between it and `Integer`, the `Int` of the program, section *Runtime in Gleam* |
| `f32_to_float` / `f64_to_float` | `fn(F32) -> Float` / `fn(F64) -> Float` | to the nearest `Float` |
| `float_to_f32` / `float_to_f64` | `fn(Float) -> F32` / `fn(Float) -> F64` | to the nearest number |

**Memory** (the caller checks that the bytes are in the arena)

| Name | Gleam type | Semantics |
|---|---|---|
| `memory_load_u32` / `memory_load_i64` | `fn(I32) -> I32` / `-> I64` | one instruction, at any address |
| `memory_store_u32` / `memory_store_i64` | `fn(I32, I32) -> Nil` / `fn(I32, I64) -> Nil` | one instruction, at any address |
| `string_to_memory` | `fn(String, I32) -> I32` | `(string, address)`: writes the UTF-8 bytes at any address, growing the memory, and returns their number |
| `memory_to_string` | `fn(I32, I32) -> String` | `(address, size)`: the string of the bytes, which are UTF-8 |

**Float**

| Name | Gleam type | Semantics |
|---|---|---|
| `float_floor` / `float_ceiling` | `fn(Float) -> Float` | native |
| `float_truncate` | `fn(Float) -> Int` | `trunc_sat_s`; with any size, exact, 0 for NaN, and an infinity fails with "Int overflow." |
| `float_round` | `fn(Float) -> Int` | half away from zero: `t = trunc(|x|); r = t + (|x| - t >= 0.5)`, sign restored, then as `float_truncate` |
| `float_square_root` | `fn(Float) -> Float` | native |

**String** (bytes; `String` is a view `{ bytes, off, len }`, so slices are `O(1)`)

A slice of up to 64 bytes, or smaller than a quarter of the byte array it
comes from, is copied; a bigger one shares the array.

| Name | Gleam type | Semantics |
|---|---|---|
| `string_byte_size` | `fn(String) -> Int` | |
| `string_codeunit_slice` | `fn(String, Int, Int) -> String` | `(start, length)` in code units (bytes, or UTF-16 units with `string = "js_string"`), caller guarantees bounds at boundaries of code points |
| `string_codeunit_size` | `fn(String) -> Int` | in code units |
| `string_codeunit_at` | `fn(String, Int) -> Int` | the code unit at an index, or -1 out of range |
| `string_codepoint_at` | `fn(String, Int) -> Int` | the code point that starts at an index in code units, or -1 out of range; U+FFFD for a lone surrogate and for a byte in the middle of a code point |
| `string_codepoint_start` | `fn(String, Int) -> Int` | the index of the code point that ends at an index, both in code units, or -1 when there is none |
| `string_codepoint_size` | `fn(Int) -> Int` | the number of code units of a code point, 0 for a negative number |
| `string_find` | `fn(String, String, Int) -> Int` | index of the first match of the second string from the given index, or -1, in code units; caller guarantees the index is in bounds; an empty string matches at the index |
| `string_starts_with` / `string_ends_with` | `fn(String, String) -> Bool` | |
| `string_less_than` | `fn(String, String) -> Bool` | byte-wise, so in the order of the code points (also with `string = "js_string"`, where a lone surrogate from the host is ordered as itself, not as the U+FFFD of its UTF-8 bytes) |
| `string_join` | `fn(List(String), String) -> String` | one allocation; with `""` it concatenates |
| `utf_codepoint_to_int` | `fn(UtfCodepoint) -> Int` | identity |
| `unsafe_int_to_utf_codepoint` | `fn(Int) -> UtfCodepoint` | identity |
| `inspect` | `fn(a) -> String` | existing |
| `hash` | `fn(a) -> Int` | structural hash generated for each type, consistent with `==`: string views hash like copies, `-0.0` like `0.0`, functions all hash the same |
| `dynamic_cast` | `fn(a) -> Dynamic` | generated for each type: ints, floats, strings, booleans, `Nil`, codepoints, lists, tuples and arrays (as arrays) and dicts go to their variant of `Dynamic`, with their items cast too; a `StringTree` is a string, as on JavaScript; a codepoint is an int for `decode`, `==` and `hash`, as on Erlang; any other value is boxed in `DOther` with a table of functions generated for its type |
| `dynamic_unsafe_cast` | `fn(Dynamic) -> a` | generated for each type, for the decoders, which check the variant first: an `Int` (of `DInt` or `DUtfCodepoint`), a `Float`, a `String`, a `Bool` or a `BitArray` from its variant; another variant fails; another type is a compile error |

**Array** (`@external(webassembly, "builtins", "Array") type Array(a)`, a wasm
GC array of the representation of `a`)

The functions that change an array return a copy, or the same array when the
index is out of range. Arrays are compared, hashed and inspected like tuples (`#(1, 2)`), as
tuples on Erlang and arrays on JavaScript. The runtime declares them in
`builtins/array` and uses them for the nodes of `Dict` and the tuples and
arrays of `Dynamic`.

| Name | Gleam type | Semantics |
|---|---|---|
| `array_size` | `fn(Array(a)) -> Int` | `array.len` |
| `array_get` | `fn(Array(a), Int) -> a` | `array.get`, which traps when the index is out of range |
| `array_set` | `fn(Array(a), Int, a) -> Array(a)` | a copy with the element replaced |
| `array_insert` | `fn(Array(a), Int, a) -> Array(a)` | a copy with the element inserted at the index, which may be the size |
| `array_remove` | `fn(Array(a), Int) -> Array(a)` | a copy without the element |
| `array_from_list` | `fn(List(a)) -> Array(a)` | |

**Words** (`@external(webassembly, "builtins", "Words") type Words`, the bytes
of bit arrays, 8 in each `i64` of an `(array (mut i64))` from the most
significant one, only for the runtime). The functions take the index of a byte.

The runtime changes only the bytes it has just created, before it returns the
value that holds them, or the bytes after the bits written to them (see
`BitArray` below), so bit arrays share their bytes. These builtins are
emitted in place of their calls or generated by the compiler.

| Name | Gleam type | Semantics |
|---|---|---|
| `bytes_new` | `fn(Int) -> Words` | `size` zero bytes, rounded up to a word |
| `bytes_size` | `fn(Words) -> Int` | the number of bytes, 8 per word |
| `bytes_get` | `fn(Words, Int) -> Int` | the byte at the index, traps out of range |
| `bytes_set` | `fn(Words, Int, Int) -> Nil` | sets the byte at the index to the low 8 bits |
| `bytes_is_utf8` | `fn(Words, Int, Int) -> Bool` | `(start, size)`: whether the bytes are UTF-8, without overlong encodings, surrogates or code points after U+10FFFF |
| `bits_copy` | `fn(Words, Int, Words, Int, Int) -> Nil` | `(dst, at, src, from, count)`: `count` bits of `src` from the bit `from` to `dst` from the bit `at`, whose bits from `at` on are zero |
| `bytes_write_string` | `fn(Words, Int, String) -> Nil` | writes the UTF-8 bytes of the string from the byte `at` |
| `string_to_bits` | `fn(String) -> Bits` | the bit array of the UTF-8 bytes of the string |
| `bytes_to_string` | `fn(Words, Int, Int) -> String` | `(start, size)`: the string of the bytes, which are UTF-8 |
| `bytes_to_memory` | `fn(Words, Int, Int, I32) -> Nil` | `(start, size, address)`: writes the bytes at `address` of the linear memory |
| `bytes_from_memory` | `fn(I32, Int) -> Words` | `(address, size)`: the `size` bytes at `address` of the linear memory |
| `float64_byte` | `fn(Float, Int) -> Int` | the byte of the bits of the float as `f64` from the bit `shift` |
| `float32_byte` | `fn(Float, Int) -> Int` | the byte of the bits of the float as `f32` from the bit `shift` |
| `float64_from_bits` | `fn(Int, Int) -> Float` | the `f64` of the high and the low 32 bits |
| `float32_from_bits` | `fn(Int) -> Float` | the `f32` of the 32 bits |

**Cell** (`@external(webassembly, "builtins", "Cell") type Cell`, an `Int`
that can be changed, `(struct (field (mut i64)))`, only for the runtime)

| Name | Gleam type | Semantics |
|---|---|---|
| `cell_new` | `fn(Int) -> Cell` | `struct.new` |
| `cell_get` | `fn(Cell) -> Int` | `struct.get` |
| `cell_set` | `fn(Cell, Int) -> Nil` | `struct.set` |

**Global** (one mutable global of the program, a nullable `Dynamic`, where
`gleam/wasm/global` keeps its state)

| Name | Gleam type | Semantics |
|---|---|---|
| `global_get` | `fn() -> Dynamic` | the value of the global, or `Nil` before the first `global_set` |
| `global_set` | `fn(Dynamic) -> Nil` | sets the global |

## Runtime in Gleam

The types that wasm does not have are written in Gleam, in
`compiler-core/src/webassembly/runtime/`, and analysed with each program. They
play the role of `prelude.mjs` on JavaScript. An external type of `"builtins"`
with the name of a public type of the runtime is represented by it, with the
same arguments; an external function with the name of a public function of the
runtime is that function, and its type must be an instance of the type of the
function once the external types are replaced by their representation.

| Type | Module | Representation |
|---|---|---|
| `Dict(k, v)` | `builtins/dict` | a CHAMP (hash trie) with `Array` nodes, with the hash of `hash` |
| `StringTree` | `builtins/string_tree` | a rope that stores the size of each node |
| `BitArray` (of the prelude) | `builtins/bit_array` | `Bits(bytes, start, end, written)`: the bits of a `Words` from `start` to `end` (not included), shared by slices and with the strings they come from, and a `Cell` with the end of the bits written to the bytes, shared by the bit arrays of the same bytes; `<<bits:bits, ...>>` writes after `bits` in the same bytes when `bits` ends there and they have room; literals are computed when compiling and created by the start function |
| `Failure`, `Asserted` | `builtins/failure` | a record and a union, opaque to the standard library |
| `Dynamic` | `builtins/dynamic` | a closed sum: `DInt`, `DFloat`, `DString`, `DBool`, `DNil`, `DBitArray`, `DUtfCodepoint`, `DList`, `DArray` (an `Array(Dynamic)`), `DDict` and `DOther(AnyRef, VTable)` |

Their functions are named after the type: `dict_*`, `string_tree_*`,
`bit_array_*`, `dynamic_*` and `failure_*`. The equality, the hash and
the text of `string.inspect` of these types are not structural: they call
hooks of the runtime (`dict_equal`, `dict_hash`, `dict_inspect`, and the same
for `string_tree`, `bit_array` and `dynamic`), also when they are nested in
other values.

The functions that the standard library can declare are the ones below, whose
types are in the modules.

| Name | Semantics |
|---|---|
| `dict_new` / `dict_size` / `dict_get` / `dict_insert` / `dict_delete` | |
| `dict_fold` / `dict_map_values` / `dict_filter` | in the order of the trie; the last two keep the stored hashes |
| `dict_combine` | the union, which joins the values of a key that is in both |
| `dict_identity` | its argument, for the transient dicts of the standard library, which are the same type |
| `string_tree_from_string` / `string_tree_to_string` / `string_tree_concat` / `string_tree_byte_size` | |
| `bit_array_bit_size` / `bit_array_concat` / `bit_array_slice` / `bit_array_compare` / `bit_array_to_string` | |
| `bit_array_byte_at` | the byte at an index, or -1 when the bit array does not have its 8 bits |
| `int_parse` | the `Int` of digits in a base from 2 to 36, which the caller checks, after an optional `+` or `-`, with letters of any case; an error for another text and for a number that is not an `Int` |
| `int_to_base_string` | the text of an `Int` in a base from 2 to 36, which the caller checks, with uppercase letters |
| `memory_read_bits` / `memory_write_bits` | see "Memory of `gleam/wasm/memory`" |
| `dynamic_array` | a `Dynamic` tuple of a list |
| `dynamic_index` | `index` of Erlang, with `Result(_, Nil)` for `Option`; constant time for arrays and dicts |
| `dynamic_decode_dict` | the dict, also of a plain object of the JavaScript host |
| `dynamic_inspect` | the text of the value, without the function `inspect` of the configuration |
| `dynamic_view` | opens one level of the value and calls the function for its kind: a record gives its module, type, constructor, labels (`""` without one), fields and whether its type is opaque; a list is given whole; a tuple gives a function that makes the list of its items, and a dict one that takes out its first entry in the order of the hashes, as their time depends on the size of the value |
| `failure_view` | opens a `Failure`: calls the function for its cause, and then the last one with the result, the file, the module, the function, the line and the message |
| `asserted_view` | opens an operand of an `assert`: its value and whether it is a literal, or that it was not evaluated |

**Int of any size** (`integers.rs` and `runtime/integer.gleam`, with
`int = "big"`)

An `Int` of the program is a `(ref eq)` with one form for each value: an `i31ref`
when it fits in 31 bits, and otherwise a `Big`, which is `Medium`, with an `i64`,
or `Large`, with a sign and digits of 32 bits, the least one first and the last
one not 0. `Digits` is `(array (mut i32))`, and `CheckedInteger` a `(ref null
eq)`, null for a result of more than 4194240 bits, which fails with "Int
overflow.". Only the runtime has these types and functions, which are a few wasm
instructions each. Its `Int` has 64 bits.

| Name | Gleam type | Semantics |
|---|---|---|
| `integer_to_f64` / `integer_from_f64` | `fn(Integer) -> F64` / `fn(F64) -> Integer` | the numbers of the JavaScript host, for any `int`: the nearest one, and the number without its fraction, 0 for NaN; an infinity is the nearest `Int`, or a panic when it has any size |
| `integer_is_small` | `fn(Integer) -> Bool` | whether it is an `i31ref` |
| `integer_small` | `fn(Integer) -> Int` | the value of an `i31ref`; traps for another |
| `integer_big` / `integer_from_big` | `fn(Integer) -> Big` / `fn(Big) -> Integer` | the first one traps for an `i31ref` |
| `integer_checked` / `integer_too_large` | `fn(Integer) -> CheckedInteger` / `fn() -> CheckedInteger` | the same reference, or null |
| `digits_new` | `fn(Int) -> Digits` | `size` digits 0 |
| `digits_size` | `fn(Digits) -> Int` | |
| `digits_get` | `fn(Digits, Int) -> Int` | the digit at the index, from 0 to 2^32 - 1; traps out of range |
| `digits_set` | `fn(Digits, Int, Int) -> Nil` | sets the digit at the index to the low 32 bits |
| `digits_copy` | `fn(Digits, Int, Digits, Int, Int) -> Nil` | `(dst, at, src, from, count)`: `array.copy` |
| `int_divide_unsigned` / `int_less_than_unsigned` | `fn(Int, Int) -> Int` / `fn(Int, Int) -> Bool` | `div_u`, which traps by 0, and `lt_u` |
| `int_shift_right_unsigned` | `fn(Int, Int) -> Int` | `shr_u`; the amount is modulo the width |
| `int_leading_zeros` | `fn(Int) -> Int` | `clz` |
| `interrupt_count` | `fn(Int) -> Nil` | with `check_interrupt`, counts as the start of so many functions, from 0 to 2^31 - 1; nothing without it |

A function that a program declares with an `Int` receives the nearest one of 64
bits, but `int_to_i32`, `int_to_i64` and the amounts of the shifts of `I32` and
`I64` take the low bits. The functions on bits, the shifts, the conversions with
`Float`, `int_to_string`, `int_parse`, `int_to_base_string` and `hash` take and
give the whole number: the first ones see the infinite two's complement,
`float_truncate` and `float_round` are exact, and `int_to_float` rounds once. A
result that is too large, or the integer of an infinity, fails at the
declaration. `int_popcount` has no version for it.

**Failures** (`panic.rs` and `runtime/failure.gleam`)

| Name | Gleam type | Semantics |
|---|---|---|
| `failure_catch` | `fn(fn() -> a) -> Result(a, Failure)` | calls the function, whose failures are exceptions only with `failure = "exception"`; without it the program does not compile |
| `stack_overflow_try` | `fn(fn() -> a) -> Result(a, Nil)` | calls the function through the import `env.wasm_try` of the host, which catches the trap of a stack overflow |
