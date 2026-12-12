<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# builtins-wasm ABI

Contract between the WebAssembly code generator (`compiler-core/src/webassembly.rs`),
the Rust runtime in this crate and the `@external(webassembly, ...)` annotations of
the standard library. The design rationale lives in the stdlib proposal
(`WASM_PRIMITIVES_RUST.md`); this file only fixes names, types and memory layout.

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

The start function calls `_config(int_bits: i32, float_bits: i32)` once, before
anything else, with 32 or 64 for each. Rust uses it to check `Int` overflow in
parsers and to format/parse `Float` as `f32` when `float_bits == 32`.

### Memory

Rust owns a bump arena in linear memory, which is also its global allocator.

| Export | Signature | Meaning |
|---|---|---|
| `cabi_realloc` | `(old_ptr: i32, old_size: i32, align: i32, new_size: i32) -> i32` | allocate in the arena (grows memory as needed, traps when it cannot) |
| `_arena_mark` | `() -> i32` | current top of the arena |
| `_arena_release` | `(mark: i32)` | reset the top to `mark` |
| `_heap_base` | `() -> i32` | top of the arena rounded up to 16; scratch memory the code generator may write to without allocating |

Every glue call does: `mark = _arena_mark()`, lower the arguments (allocating
with `cabi_realloc`), allocate the return area, call, lift the result, then
`_arena_release(mark)`. Calls may nest (a repr calls Gleam code that calls Rust),
so the arena is never reset to zero.

`_heap_base` scratch memory is not allocated: anything that allocates in the
arena (any glue call) while the scratch is in use may overwrite it.

### Layout of values in memory

All sizes are multiples of 8 and every value is 8-aligned. Little endian.

| Gleam type | Size | Layout |
|---|---|---|
| `Int` | 8 | `i64` (sign-extended from `i32` when `Int` is 32 bits) |
| `Float` | 8 | `f64` (widened from `f32` when `Float` is 32 bits) |
| `Bool` | 8 | `u32` 0/1 at +0 |
| `UtfCodepoint` | 8 | `u32` at +0 |
| `Nil` | 0 | — |
| `String` | 8 | `ptr: u32` at +0, `len: u32` at +4 (bytes, valid UTF-8) |
| `List(T)` | 8 | `ptr: u32` at +0, `count: u32` at +4; `count` elements of `size(T)` each |
| `#(A, B, ...)` | `Σ size` | fields in order |
| `Result(T, E)` | `8 + max(size T, size E)` | `u32` tag at +0 (0 = Ok, 1 = Error), payload at +8 |

A pointer returned by Rust may point anywhere in the arena, including into the
argument bytes (for example `string_trim` may return a sub-slice of its input).
The pointer of an empty `String` or `List` may be any value.

### Parameters and results

Parameters are flattened into wasm values:

| Gleam type | wasm params |
|---|---|
| `Int` | `i64` |
| `Float` | `f64` |
| `Bool`, `UtfCodepoint` | `i32` |
| `Nil` | none |
| `String` | `ptr: i32, len: i32` |
| `List(T)` | `ptr: i32, count: i32` (elements laid out as above) |

Any other parameter type is a compile error.

Results of type `Int`, `Float`, `Bool`, `UtfCodepoint` are returned directly as
`i64`, `f64`, `i32`, `i32`; `Nil` returns nothing. Any other result type adds a
last parameter `ret: i32`, pointing to an 8-aligned area of `size(T)` bytes that
Rust fills with the layout above.

### Panics

A Rust panic writes `panic: <message>\n` to stderr and traps (`unreachable`).
Only literal messages are printed (`panic!("invalid code point")`); for a
message with arguments the source location is printed instead, because
formatting would bring `core::fmt` into the module.

### Functions

`Int`/`Float` below are the Gleam types; overflow is checked against the
configured width (`_config`).

**int**

| Export | Gleam type | Notes |
|---|---|---|
| `int_parse` | `fn(String) -> Result(Int, Nil)` | `i64::from_str` grammar: optional `+`/`-`, ASCII digits, nothing else (no `_`, no spaces, no lone sign); overflow is `Error` |
| `int_base_parse` | `fn(String, Int) -> Result(Int, Nil)` | base 2..36 (checked by the caller; another base gives `Error`), `from_str_radix` grammar, both letter cases |
| `int_to_string` | `fn(Int) -> String` | |
| `int_to_base_string` | `fn(Int, Int) -> String` | base 2..36 (another base panics), upper case digits, `-` prefix |

**float**

| Export | Gleam type | Notes |
|---|---|---|
| `float_parse` | `fn(String) -> Result(Float, Nil)` | grammar `[+-]?[0-9]+\.[0-9]+([eE][+-]?[0-9]+)?`; overflow to infinity is `Error` |
| `float_to_string` | `fn(Float) -> String` | shortest round-trip digits (ryu; of the `f32` value when `Float` is 32 bits); same text as `float_to_string` in `gleam_stdlib.mjs`: ECMAScript `Number#toString` layout (exponent form when the decimal exponent is `>= 21` or `< -6`), `+` of the exponent removed, `.0` added before the `e` or at the end when there is no `.` (`1.0e21`, `1.0e-7`, `100.0`); the one difference is `-0.0`, which gives `"-0.0"` (JavaScript gives `"0.0"`); NaN and infinities, which Gleam cannot build, give `NaN.0`, `Infinity.0`, `-Infinity.0` as the JavaScript code does |
| `float_power` | `fn(Float, Float) -> Float` | `libm::pow` |
| `float_logarithm` | `fn(Float) -> Float` | `libm::log` |
| `float_exponential` | `fn(Float) -> Float` | `libm::exp` |
| `float_random` | `fn() -> Float` | xoshiro256++ seeded once from WASI `random_get`; `[0, 1)` with 53 random bits |

**string** (all indices and lengths in graphemes unless said otherwise)

| Export | Gleam type | Notes |
|---|---|---|
| `string_length` | `fn(String) -> Int` | extended grapheme clusters |
| `grapheme_break` | `fn(Int, Int) -> Int` | whether a grapheme ends between two neighbor code points: 0 never, 1 always, 2 when it depends on the code points before them (flags, emoji sequences, Indic conjuncts); a value that is not a code point counts as U+FFFD |
| `string_lowercase` | `fn(String) -> String` | `str::to_lowercase` (final sigma) |
| `string_uppercase` | `fn(String) -> String` | `str::to_uppercase` |
| `string_trim` | `fn(String) -> String` | Pattern_White_Space on both ends: U+0009..U+000D, U+0020, U+0085, U+200E, U+200F, U+2028, U+2029 (not U+00A0 nor U+3000) |
| `string_trim_start` | `fn(String) -> String` | |
| `string_trim_end` | `fn(String) -> String` | |
| `string_reverse` | `fn(String) -> String` | grapheme order |
| `string_to_graphemes` | `fn(String) -> List(String)` | |
| `string_slice` | `fn(String, Int, Int) -> String` | `(start, length)`; negative `start` counts from the end; out of range gives `""`, like `string.slice` |
| `string_drop_start` | `fn(String, Int) -> String` | |
| `string_drop_end` | `fn(String, Int) -> String` | |
| `string_first` | `fn(String) -> Result(String, Nil)` | |
| `string_last` | `fn(String) -> Result(String, Nil)` | |
| `string_to_utf_codepoints` | `fn(String) -> List(UtfCodepoint)` | |
| `string_from_utf_codepoints` | `fn(List(UtfCodepoint)) -> String` | invalid code point panics |
| `string_inspect` | `fn(String) -> String` | Gleam source repr with quotes and escapes, as `string.inspect` on Erlang/JS (both agree): `\\`, `\"`, `\n`, `\r`, `\t`, `\f`, and the other code points below U+0020 or in U+007F..U+009F as `\u{XXXX}` (4 upper case hex digits) |

**uri**

| Export | Gleam type | Notes |
|---|---|---|
| `uri_percent_encode` | `fn(String) -> String` | keeps unreserved and `!$'()*+`, upper case hex |
| `uri_percent_decode` | `fn(String) -> Result(String, Nil)` | `%ZZ` is `Error`; a `%` followed by fewer than two bytes at the end is literal (`%4`, `%`); `+` is kept; UTF-8 validated |
| `uri_parse_query` | `fn(String) -> Result(List(#(String, String)), Nil)` | like `uri_string:dissect_query` on Erlang: `""` gives `[]`; `&` separates and empty segments are kept (`a&&b` gives `[#("a", ""), #("", ""), #("b", "")]`; the JavaScript target skips segments with an empty key instead); `;` does not separate; the first `=` splits (`x=1=2` gives `"1=2"`); key without `=` gets `""`; `+` is space; each key and value is decoded like `uri_percent_decode` (so a trailing `%4` of a component is literal); decoding errors and invalid UTF-8 are `Error` |

**io**

| Export | Gleam type | Notes |
|---|---|---|
| `io_print` | `fn(String) -> Nil` | stdout, loops on partial writes |
| `io_println` | `fn(String) -> Nil` | |
| `io_print_error` | `fn(String) -> Nil` | stderr |
| `io_println_error` | `fn(String) -> Nil` | |

### Raw exports used by compiler builtins

Not callable from Gleam; the compiler calls them from generated code.

| Export | Signature | Meaning |
|---|---|---|
| `_grapheme_prefix_len` | `(ptr: i32, len: i32, complete: i32) -> i32` | byte length of the first grapheme of the window; `-1` when `complete == 0` and the grapheme reaches the end of the window (it may continue past it), the window cuts a UTF-8 sequence before the first grapheme ends, or the window is empty; with `complete != 0` the window is the whole string and `""` gives `0` |
| `_utf_codepoint_repr` | `(codepoint: i32, ptr: i32) -> i32` | writes `//utfcodepoint(c)` at `ptr`, as on JavaScript, returns the length (used by `_inspect`) |

### Memory of `gleam/wasm/memory`

`gleam/wasm/memory` checks that an address and a size are inside the arena
before it calls these, and declares a result of `0` as `I32` where Gleam
returns `Nil`.

| Export | Signature | Meaning |
|---|---|---|
| `_arena_base` | `() -> u32` | the start of the arena, `__heap_base` aligned to 8 |
| `_arena_alloc` | `(size: u32) -> u32` | `size` bytes aligned to 8 in the arena, or `0` when the memory does not grow |
| `_memory_release` | `(mark: u32) -> i32` | `_arena_release` that returns `0` |
| `_memory_load_u32` | `(address: u32) -> u32` | unaligned, little endian |
| `_memory_load_i64` | `(address: u32) -> i64` | unaligned, little endian |
| `_memory_store_u32` | `(address: u32, value: u32) -> i32` | returns `0` |
| `_memory_store_i64` | `(address: u32, value: i64) -> i32` | returns `0` |

The runtime has `memory_write_bits(bits: Bits, address: Int) -> Nil`, which
copies a bit array of whole bytes to the memory, and
`memory_read_bits(address: Int, size: Int) -> Bits`.

The older exports (`_print`, `_exit`, `_i32_to_str`, `_i64_to_str`, `_f32_to_str`,
`_f64_to_str`, `_heap_base`) keep their signatures. `_print` loops on partial writes, like `io_print`, and returns the
WASI errno. `_f32_to_str`/`_f64_to_str` now write the `float_to_string` text (for
`f32` and `f64` respectively).

Indirect calls are fine (`memchr::memmem` uses them): the code generator keeps
the active element segments that fill the table. The panic handler still avoids
`core::fmt`, which would bring a lot of code into every program that can panic.

The code generator finds the exports by function name (the name section), so
every export must stay a distinct function (LTO may otherwise merge identical
bodies under one name).

The module imports `fd_write`, `proc_exit` and `random_get` from
`wasi_snapshot_preview1`.

## Compiler builtins

Generated wasm, no linear memory. `Int` and `Float` follow the configured width.

**Int**

| Name | Gleam type | Semantics |
|---|---|---|
| `_int_bitwise_and` / `_or` / `_exclusive_or` | `fn(Int, Int) -> Int` | one instruction |
| `_int_bitwise_not` | `fn(Int) -> Int` | `xor -1` |
| `_int_bitwise_shift_left` | `fn(Int, Int) -> Int` | shift ≥ width gives 0; negative shift is a right shift |
| `_int_bitwise_shift_right` | `fn(Int, Int) -> Int` | arithmetic; shift ≥ width gives 0 or -1; negative shift is a left shift |
| `_int_to_float` | `fn(Int) -> Float` | `convert_s` |

**I32 and I64**

The operations of the wasm numbers, which wrap at their width with any
`Int` and with `int_overflow = "fail"`. `iN` is `i32` or `i64`, and `IN` its
type.

| Name | Gleam type | Semantics |
|---|---|---|
| `_iN_add` / `_sub` / `_mul` | `fn(IN, IN) -> IN` | one instruction, modulo 2^N |
| `_iN_and` / `_or` / `_xor` | `fn(IN, IN) -> IN` | one instruction |
| `_iN_shift_left` | `fn(IN, Int) -> IN` | `shl`; the amount is modulo N |
| `_iN_shift_right` | `fn(IN, Int) -> IN` | `shr_s`; the amount is modulo N |
| `_iN_shift_right_unsigned` | `fn(IN, Int) -> IN` | `shr_u`; the amount is modulo N |

**Float**

| Name | Gleam type | Semantics |
|---|---|---|
| `_float_floor` / `_float_ceiling` | `fn(Float) -> Float` | native |
| `_float_truncate` | `fn(Float) -> Int` | `trunc_sat_s` |
| `_float_round` | `fn(Float) -> Int` | half away from zero: `t = trunc(|x|); r = t + (|x| - t >= 0.5)`, sign restored, then `trunc_sat_s` |
| `_float_square_root` | `fn(Float) -> Float` | native |

**String** (bytes; `String` is a view `{ bytes, off, len }`, so slices are `O(1)`)

A slice of up to 64 bytes, or smaller than a quarter of the byte array it
comes from, is copied; a bigger one shares the array.

| Name | Gleam type | Semantics |
|---|---|---|
| `_string_byte_size` | `fn(String) -> Int` | |
| `_string_byte_slice` | `fn(String, Int, Int) -> String` | `(start, length)` in bytes, caller guarantees bounds at code point boundaries; O(n) with JSString |
| `_string_codeunit_slice` | `fn(String, Int, Int) -> String` | `(start, length)` in code units (bytes, or UTF-16 units with `string = "JSString"`), caller guarantees bounds |
| `_string_pop_codeunit` | `fn(String) -> #(Int, String)` | first code unit and rest; `#(0, "")` for `""` |
| `_string_codeunit_size` | `fn(String) -> Int` | in code units |
| `string_codeunit_at` | `fn(String, Int) -> Int` | the code unit at an index, or -1 out of range |
| `string_codepoint_at` | `fn(String, Int) -> Int` | the code point that starts at an index in code units, or -1 out of range; U+FFFD for a lone surrogate and for a byte in the middle of a code point |
| `string_codepoint_start` | `fn(String, Int) -> Int` | the index of the code point that ends at an index, both in code units, or -1 when there is none |
| `string_codepoint_size` | `fn(Int) -> Int` | the number of code units of a code point, 0 for a negative number |
| `_string_find` | `fn(String, String, Int) -> Int` | index of the first match of the second string from the given index, or -1, in code units; caller guarantees the index is in bounds; an empty string matches at the index |
| `_string_starts_with` / `_string_ends_with` | `fn(String, String) -> Bool` | |
| `_string_remove_prefix` / `_string_remove_suffix` | `fn(String, String) -> String` | unchanged when it does not match |
| `_string_less_than` | `fn(String, String) -> Bool` | byte-wise, so in the order of the code points (also with `string = "JSString"`, where a lone surrogate from the host is ordered as itself, not as the U+FFFD of its UTF-8 bytes) |
| `_string_concat_list` | `fn(List(String)) -> String` | one allocation |
| `_string_join` | `fn(List(String), String) -> String` | one allocation |
| `_string_pop_grapheme` | `fn(String) -> Result(#(String, String), Nil)` | windowed call to `_grapheme_prefix_len` (64 bytes, doubling) |
| `_utf_codepoint_to_int` | `fn(UtfCodepoint) -> Int` | identity |
| `_unsafe_int_to_utf_codepoint` | `fn(Int) -> UtfCodepoint` | identity |
| `_inspect` | `fn(a) -> String` | existing |
| `_hash` | `fn(a) -> Int` | structural hash generated for each type, consistent with `==`: string views hash like copies, `-0.0` like `0.0`, functions all hash the same |
| `_dynamic_cast` | `fn(a) -> Dynamic` | generated for each type: ints, floats, strings, booleans, `Nil`, codepoints, lists, tuples and arrays (as arrays) and dicts go to their variant of `Dynamic`, with their items cast too; a `StringTree` is a string, as on JavaScript; a codepoint is an int for `decode`, `==` and `hash`, as on Erlang; any other value is boxed in `DOther` with a table of functions generated for its type |

**Array** (`@external(webassembly, "builtins", "Array") type Array(a)`, a wasm
GC array of the representation of `a`)

The functions that change an array return a copy, or the same array when the
index is out of range. Arrays are compared, hashed and inspected like tuples (`#(1, 2)`), as
tuples on Erlang and arrays on JavaScript. The runtime declares them in
`builtins/array` and uses them for the nodes of `Dict` and the tuples and
arrays of `Dynamic`.

| Name | Gleam type | Semantics |
|---|---|---|
| `_array_size` | `fn(Array(a)) -> Int` | `array.len` |
| `_array_get` | `fn(Array(a), Int) -> Result(a, Nil)` | `array.get`; an error when the index is out of range |
| `_array_set` | `fn(Array(a), Int, a) -> Array(a)` | a copy with the element replaced |
| `_array_insert` | `fn(Array(a), Int, a) -> Array(a)` | a copy with the element inserted at the index, which may be the size |
| `_array_remove` | `fn(Array(a), Int) -> Array(a)` | a copy without the element |
| `_array_from_list` | `fn(List(a)) -> Array(a)` | |

**Words** (`@external(webassembly, "builtins", "Words") type Words`, the bytes
of bit arrays, 8 in each `i64` of an `(array (mut i64))` from the most
significant one, only for the runtime). The functions take the index of a byte.

The runtime changes only the bytes it has just created, before it returns the
value that holds them, or the bytes after the bits written to them (see
`BitArray` below), so bit arrays share their bytes. These builtins are
emitted in place of their calls or generated by the compiler.

| Name | Gleam type | Semantics |
|---|---|---|
| `_bytes_new` | `fn(Int) -> Words` | `size` zero bytes, rounded up to a word |
| `_bytes_size` | `fn(Words) -> Int` | the number of bytes, 8 per word |
| `_bytes_get` | `fn(Words, Int) -> Int` | the byte at the index, traps out of range |
| `_bytes_set` | `fn(Words, Int, Int) -> Nil` | sets the byte at the index to the low 8 bits |
| `_bytes_is_utf8` | `fn(Words, Int, Int) -> Bool` | `(start, size)`: whether the bytes are UTF-8, without overlong encodings, surrogates or code points after U+10FFFF |
| `_bits_copy` | `fn(Words, Int, Words, Int, Int) -> Nil` | `(dst, at, src, from, count)`: `count` bits of `src` from the bit `from` to `dst` from the bit `at`, whose bits from `at` on are zero |
| `_bytes_write_string` | `fn(Words, Int, String) -> Nil` | writes the UTF-8 bytes of the string from the byte `at` |
| `_string_bits` | `fn(String) -> Bits` | the bit array of the UTF-8 bytes of the string |
| `_bytes_to_string` | `fn(Words, Int, Int) -> String` | `(start, size)`: the string of the bytes, which are UTF-8 |
| `_bytes_to_memory` | `fn(Words, Int, Int, I32) -> Nil` | `(start, size, address)`: writes the bytes at `address` of the linear memory |
| `_bytes_from_memory` | `fn(I32, Int) -> Words` | `(address, size)`: the `size` bytes at `address` of the linear memory |
| `_float64_byte` | `fn(Float, Int) -> Int` | the byte of the bits of the float as `f64` from the bit `shift` |
| `_float32_byte` | `fn(Float, Int) -> Int` | the byte of the bits of the float as `f32` from the bit `shift` |
| `_float64_from_bits` | `fn(Int, Int) -> Float` | the `f64` of the high and the low 32 bits |
| `_float32_from_bits` | `fn(Int) -> Float` | the `f32` of the 32 bits |

**Cell** (`@external(webassembly, "builtins", "Cell") type Cell`, an `Int`
that can be changed, `(struct (field (mut i64)))`, only for the runtime)

| Name | Gleam type | Semantics |
|---|---|---|
| `_cell_new` | `fn(Int) -> Cell` | `struct.new` |
| `_cell_get` | `fn(Cell) -> Int` | `struct.get` |
| `_cell_set` | `fn(Cell, Int) -> Nil` | `struct.set` |

**Global** (one mutable global of the program, a nullable `Dynamic`, where
`gleam/wasm/global` keeps its state)

| Name | Gleam type | Semantics |
|---|---|---|
| `_global_get` | `fn() -> Dynamic` | the value of the global, or `Nil` before the first `_global_set` |
| `_global_set` | `fn(Dynamic) -> Nil` | sets the global |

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
| `Dict(k, v)` | `builtins/dict` | a CHAMP (hash trie) with `Array` nodes, with the hash of `_hash` |
| `StringTree` | `builtins/string_tree` | a rope that stores the size of each node |
| `BitArray` (of the prelude) | `builtins/bit_array` | `Bits(bytes, start, end, written)`: the bits of a `Words` from `start` to `end` (not included), shared by slices and with the strings they come from, and a `Cell` with the end of the bits written to the bytes, shared by the bit arrays of the same bytes; `<<bits:bits, ...>>` writes after `bits` in the same bytes when `bits` ends there and they have room; literals are computed when compiling and created by the start function |
| `Dynamic` | `builtins/dynamic` | a closed sum: `DInt`, `DFloat`, `DString`, `DBool`, `DNil`, `DBitArray`, `DUtfCodepoint`, `DList`, `DArray` (an `Array(Dynamic)`), `DDict` and `DOther(AnyRef, VTable)` |

Their functions are named after the type: `dict_*`, `string_tree_*`,
`bit_array_*` and `dynamic_*` (see the modules). The equality, the hash and
the text of `string.inspect` of these types are not structural: they call
hooks of the runtime (`dict_equal`, `dict_hash`, `dict_inspect`, and the same
for `string_tree`, `bit_array` and `dynamic`), also when they are nested in
other values.

The module `builtins/string` has the functions of `gleam/string` that search
a string for another (`string_contains`, `string_crop`, `string_split`,
`string_split_once` and `string_replace`), written with `_string_find` and
`_string_codeunit_slice`, so the parts are views and not copies.
`string_split` with an empty separator gives the graphemes (`[]` for `""`)
and `string_replace` with an empty pattern returns the input.

**Dynamic**

| Name | Gleam type | Semantics |
|---|---|---|
| `dynamic_classify` | `fn(Dynamic) -> String` | the names used on Erlang (`"Int"`, `"Array"`, `"Dict"`, `"Nil"`, ...); `"Function"`, `"Result"` or `"Object"` for the other values |
| `dynamic_is_null` | `fn(Dynamic) -> Bool` | |
| `dynamic_decode_int` / `_float` / `_string` / `_bit_array` | `fn(Dynamic) -> Result(T, T)` | the value, or `Error` with the zero value |
| `dynamic_decode_list_items` | `fn(Dynamic) -> Result(List(Dynamic), Nil)` | lists and arrays |
| `dynamic_decode_dict` | `fn(Dynamic) -> Result(Dict(Dynamic, Dynamic), Nil)` | |
| `dynamic_index` | `fn(Dynamic, Dynamic) -> Result(Result(Dynamic, Nil), String)` | Erlang `index` semantics, with `Result(_, Nil)` for `Option`; constant time for arrays |
| `dynamic_view` | `fn(Dynamic, fn(Int) -> v, ..., fn(String, String) -> v) -> v` | opens one level of the value and calls the function for its kind, see `runtime/dynamic.gleam`: a record gives its module, type, constructor, labels (`""` without one), fields and whether its type is opaque; a list gives its first item and the rest; a dict gives its first entry in the order of the hashes and the rest |
