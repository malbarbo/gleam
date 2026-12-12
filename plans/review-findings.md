<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# Findings of the review of 2026-10-29 that are still open

This is not a plan: it is the input for the plans of the five fronts of the
review. 228 of the 262 findings still hold, in whole or in part, on ea1bf3578.
The lines are the ones of that commit. Several findings describe the same
problem from different files. Each one says what is left and a proposal, which
the plan of the front may refuse.

Agents checked each finding against the code. Others then tried to refute the
open bugs, and the closed findings of high or medium severity. The rest was
checked only by sample. A plan checks a finding again before it uses it, and
deletes it from this file when it closes it.

## Interface to the outside

- **F211**, medium, `compiler-core/src/codegen.rs:482`: compiler-core spawns a
  process itself, against its no-IO rule, ignores subprocess_stdio, cannot be
  faked in a test and cannot work in compiler-wasm. Pass a CommandExecutor and
  the stdio to WebAssembly::render and programs, call io.exec, and report the
  exit status.
- **F090**, low, `compiler-core/templates/wasm_host.mjs:264`: string.inspect
  of a host object that holds a Dict of the stdlib shows the internals of the
  Dict. Pass the Dict class and its fold to the inspect of the host, as `kind`
  and `entries` already receive them, and print dict.from_list([...]).
- **F207**, low, `builtins-wasm/src/lib.rs:118`: The name does not say scratch
  memory, and two exports merged by LTO would lose one name in silence. Let
  link.rs keep all the names of a function, or fail when an index has two, and
  rename _heap_base to something like _scratch.
- **F234**, low, `builtins-wasm/ABI.md:118`: The contract is already missing
  _catch, _try and five float exports, and nothing detects it. Add them, and a
  test that compares the names in ABI.md with BuiltinFunctionExternal and the
  exports of the crate.
- **F246**, low, `compiler-core/templates/wasm_host.mjs:150`: The codes of
  kind are kept equal by hand in two files and documented only in js.gleam.
  Add a comment in the host that points to that list, or name the codes on
  both sides.

## Files and long functions

- **F005**, medium, bug, `compiler-core/src/webassembly.rs:2012`: Five
  branches repeat the same error, and signatures are shown with Debug in three
  places, one of them in a message to users that shows a String param wrongly.
  Extract one helper that takes the expected text and whether the signature is
  valid, and one function that writes a wasm signature with readable names.
  Show a String param of a WASI external as its two i32.
- **F017**, medium, `compiler-core/src/webassembly.rs:3598`: A match of 300
  lines with the same add_const call in most arms. Add helpers
  add_null_ref_const and add_string_const, one that pushes
  WasmConst::Constant, and move the Record arm, the alias of another constant
  and the function constant to functions of their own.
- **F065**, medium, `compiler-core/src/webassembly/builtins.rs:1869`: Three
  very long functions. Split code_custom_type_repr into code_enum_repr,
  code_union_repr and code_external_repr with their own locals, move the
  Escape helpers to instructions.rs, and extract the escape block and the
  charlist loops.
- **F066**, medium, `compiler-core/src/webassembly/builtins.rs:451`:
  builtins.rs still mixes unrelated parts. In commits that only move code,
  create equal.rs and inspect.rs, and move start/constants and
  push_bytes/push_words out, leaving the catalog and the get_function_*
  functions.
- **F072**, medium, `compiler-core/src/webassembly/bit_array.rs:468`: One long
  function interleaves two strategies, a new bit array and an extended one.
  Add an enum Destination with methods to allocate, push the start and finish,
  and extract the loop that builds the parts and the write of one part.
- **F073**, medium, `compiler-core/src/webassembly/bit_array.rs:1632`: Both
  functions do several jobs, and pattern_segment grew. Extract the size option
  and the runtime size call from segment, and the assigned string, the size of
  the rest, the read and the float literal from pattern_segment.
- **F076**, medium, `compiler-core/src/webassembly/bit_array.rs:630`: The file
  mixes routines on Words with bit array expressions and patterns. Move the
  routines and push_words to webassembly/words.rs, and optionally split the
  rest into expression and pattern.
- **F100**, medium, `compiler-core/src/webassembly/string.rs:92`: A
  constructor of 171 lines generates four functions. Extract a free function
  for each, as js_string.rs does, and a helper for the reference type of the
  cell.
- **F107**, medium, `compiler-core/src/webassembly/link.rs:454`: One function
  of about 145 lines does all of the linking under a name that only says DCE.
  Rename it to `link` and extract the reachability, memory, functions, table
  and data steps. Reuse `export_memory` and add a shared `add_memory`.
- **F146**, medium, `compiler-core/src/webassembly/dynamic.rs:833`: General
  helpers of the runtime live in the file of Dynamic, and the type of the
  runtime is built in four places. Make runtime_named_type a free function in
  runtime.rs used by all of them, and make runtime_function_id call
  function_runtime, next to it.
- **F239**, medium, `compiler-core/src/webassembly.rs:1`: The two main files
  mix many responsibilities. Move equality with Eq to eq.rs, inspect to
  repr.rs, the validation and resolution of externals, the layout of types,
  and the expressions and patterns to files of their own.
- **F249**, medium, `compiler-core/src/webassembly.rs:1147`: The file mixes
  most parts of the backend. Move validation, names, module constants, wasm
  types and patterns to files of their own, and leave the errors, module() and
  the Generator struct.
- **F250**, medium, `compiler-core/src/webassembly/builtins.rs:451`: Files are
  organized sometimes by operation and sometimes by type. Create equality.rs
  (with Eq), inspect.rs and start.rs, put the copies to linear memory
  together, and leave the enum and the cache in builtins.rs.
- **F004**, low, `compiler-core/src/webassembly.rs:1328`: The literal check is
  a nested visitor inside Generator. Move it to its own file as a free
  function of the modules, IntType and FloatType, give the two types a name()
  method, and call the free function from the test helper.
- **F010**, low, `compiler-core/src/webassembly.rs:904`: Items are out of
  place in the root file. Move the constants after the `use` block, Fields to
  the pattern code and UnionFieldLayout to a file of its own. Make hidden_name
  and closure_name methods of LocalFunction, and scope_locals a method of
  Scope.
- **F030**, low, `compiler-core/src/webassembly.rs:2307`: The registration of
  types also exports values to the host. Move the export to an
  export_enum_values method called next to constants() and functions(), and
  make the choice of the CustomType a free function.
- **F037**, low, `compiler-core/src/webassembly.rs:5474`: One function mixes
  the dispatch on the target, the builtins emitted in place and the closure
  call. Split it into a direct call and a closure call, and move the shift and
  BytesGet cases to a Generator method in stdlib.rs.
- **F038**, low, `compiler-core/src/webassembly.rs:4861`: The function is long
  and has two exits. Extract assert_and, and a function that evaluates the
  other values and returns the AssertKind. Removing the synthetic Var is
  optional.
- **F043**, low, `compiler-core/src/webassembly.rs:4727`: Groups with a
  natural module are still in the main file. Move host_module_path and
  build_directory to host.rs, the assert generation to asserts.rs or panic.rs,
  and the local functions and captures to a module of their own.
- **F050**, low, `compiler-core/src/webassembly.rs:7043`: The end of the file
  is still a mix of unrelated helpers. Move the type predicates and names to a
  types module, the static targets to specialization.rs, and WasmType with its
  remap_* functions to a module of their own.
- **F085**, low, `compiler-core/src/webassembly/host.rs:194`: Only the small
  repetitions matter, as the length is mostly match arms. Extract a helper
  that pushes the closures and calls, and one for the test-cast-get-return
  sequence, and allocate the two locals in the arms that use them.
- **F086**, low, `compiler-core/src/webassembly/host.rs:799`: One long
  function mixes the list of variants, the read of the tag and both
  directions. Split it into a function per direction, with `checks` and `fail`
  only from JavaScript, and move the read of the tag of a union to a helper.
- **F087**, low, `compiler-core/src/webassembly/host.rs:939`: The function is
  long, passes a positional 5-tuple and matches the custom type twice.
  Introduce a VariantLayout struct (cast type, value type, fields, field
  types, constructor, is enum) and split the function into one per direction.
- **F092**, low, `compiler-core/src/webassembly/host.rs:1345`: The two
  functions do not belong to the conversion of host values, and the constants
  are in the middle of the file. Move the functions to bit_array.rs and the
  constants to the top, and share one mem_arg helper from instructions.rs.
- **F101**, low, `compiler-core/src/webassembly/string.rs:507`: The function
  is long, but only the write in place is worth extracting, to a helper of its
  own.
- **F103**, low, `compiler-core/src/webassembly/js_string.rs:293`: Extract the
  decoding of a UTF-16 code point and the write of one or two units to
  functions of their own, next to put_utf8 and get_utf8, which are already
  separate.
- **F106**, low, `compiler-core/src/webassembly/js_string.rs:15`: The
  constants of the generic reference types are spread over three files. Put
  EXTERNREF, EXTERN, ANYREF and FUNCREF together, in instructions.rs or next
  to BOOL_VALTYPE, with a constant for the extern heap type.
- **F116**, low, `compiler-core/src/webassembly/instructions.rs:456`: The
  builder file also holds the layout of the words, the writers of the linear
  memory and the numeric types, and generator methods have a `_` prefix that
  reads as unused in Rust. Move the helpers by topic into `impl Instructions`
  blocks of other files, and rename `_constant`, `_expression` and the others.
- **F123**, low, `compiler-core/src/webassembly/specialization.rs:118`: One
  function of about 65 lines has several jobs. Extract the computation of the
  known arguments and the reservation of a specialization (cache, count and
  name).
- **F124**, low, `compiler-core/src/webassembly/monomorphize.rs:125`: The
  fixed point is hard to follow because the bool `unbindable` changes the rule
  and also controls the loop. Extract the attempt to bind one variable,
  replace the bool with an enum of the two passes, and add the parentheses.
- **F127**, low, `compiler-core/src/webassembly/monomorphize.rs:676`: The code
  of the local functions is split between the generator and the
  monomorphization. Move `LocalFunction` and `collect_local_functions` to a
  file of their own, and share the map with `Rc<Monomorphizer>`.
- **F141**, low, `compiler-core/src/webassembly/captures.rs:206`: The file
  mixes the captures of a function with the analysis of which params to
  specialize. Move called_or_passed, CallUses and stores_arguments to
  specialization.rs, and use one polarity for value/called.
- **F145**, low, `compiler-core/src/webassembly/hash.rs:368`: A long function
  with separable parts and useless work for the null variant. Extract the
  table of the variants, and combine only `SEED ^ tag` for the null variant,
  which removes the call of Monomorphizer::variant_constructor and the expect.
- **F149**, low, `compiler-core/src/webassembly/dynamic.rs:222`: A long chain
  with repeated boilerplate. Add a helper that gives the module, name and
  arguments of a named type for a single `match`, shared with
  Generator::conversion in host.rs, and one function for the List and Dict
  arms.
- **F156**, low, `compiler-core/src/webassembly/array.rs:666`: Long arms next
  to one that is extracted, and a bool that says nothing where it is passed.
  Extract code_array_set, code_array_insert and code_array_remove, and replace
  the bool by an enum such as Index or IndexOrSize.
- **F157**, low, `compiler-core/src/webassembly/dynamic.rs:18`: The name of a
  module of the runtime is written in up to three places. Declare all the
  constants in runtime.rs, use them in SOURCES and HOOKS, and import them in
  the generators.
- **F164**, low, `compiler-core/src/webassembly/panic.rs:491`: code_panic_exit
  still holds two independent bodies of about 25 lines each. Extract one
  function that throws in the JavaScript host and one that prints and exits.
- **F180**, low, `compiler-core/src/webassembly/runtime/bit_array.gleam:1191`:
  The file mixes the representation of bit arrays with about 300 lines of text
  codecs. Moving them to a runtime module of their own is possible but has to
  redeclare the byte externals; min, max and sign can go to base.gleam at no
  cost.
- **F208**, low, `builtins-wasm/src/codec.rs:15`: The module name does not
  match its content and the hex push is written twice. Rename codec.rs to
  uri.rs and share one push_hex_byte function.
- **F222**, low, `compiler-core/src/error.rs:2151`: Most WebAssembly
  diagnostics are not wrapped, and the nested match is long. Move it to a
  function that returns title, text, hint and location, and wrap the prose,
  leaving the Expected/Got blocks as they are.

## Types and state of `Generator`

- **F001**, medium, bug, `compiler-core/src/webassembly.rs:1354`: A float
  literal in a bit array segment of an expression or a constant is not checked
  against F32 and becomes infinity. Check it as the other literals.
- **F019**, medium, `compiler-core/src/webassembly.rs:2298`: Whether the type
  is a union is stored twice and can disagree. Store index: usize in Variant
  always, and derive the tag from the layout of the union where the struct is
  created.
- **F071**, medium, bug, `compiler-core/src/webassembly.rs:1354`: An Int
  literal in the size expression of a pattern segment is not checked, and one
  that does not fit crashes the compiler. Check the Int nodes of a bit array
  size too.
- **F074**, medium, `compiler-core/src/webassembly/bit_array.rs:337`:
  Endianness is a bare bool, a type for writing is used for reading, and the
  segment is classified in three places. Store Endianness, give code points an
  encoding type of their own so the panic goes away, and classify once;
  sharing that with the JavaScript backend would change upstream code.
- **F111**, medium, `compiler-core/src/webassembly/instructions.rs:46`: Seven
  fields are kept in two structs. Store a Copy `Representations` with only
  those seven in `Generator`, and keep the per-function `stack_depth` and
  `call_lines` apart from it in `Instructions`.
- **F134**, medium, `compiler-core/src/webassembly/scope.rs:28`: An Id can
  have a kind that disagrees with its index. Remove IdKind and match on
  `id.index`, and make Scope::Entry hold a name and a LocalId so find_local
  needs no panicking accessor.
- **F167**, medium, `compiler-core/src/webassembly/stdlib.rs:14`: The inline
  partition is written in two matches, and a third rule, on which builtins
  convert arguments, exists only in a comment. Define it once, for example
  BuiltinFunctionExternal::inline() -> Option<InlineBuiltin>, and make
  builtin_inline and builtin_argument take that type and return no bool.
- **F177**, medium,
  `compiler-core/src/webassembly/runtime/bit_array.gleam:37`: Three facts are
  packed in an Int with no abstraction, and one state is undocumented. Add
  private helpers in bit_array.gleam to encode and decode `written`, document
  the never-extend state in the doc of Bits, and make js.gleam use a
  constructor from there (together with F186).
- **F186**, medium, `compiler-core/src/webassembly/runtime/js.gleam:132`:
  js.gleam depends on the private encoding of `written`. Add a public
  constructor to bit_array.gleam, such as `bit_array_from_host_bytes(bytes,
  start, end)`, which names and documents the never-extended state, and remove
  cell_new, Cell and the Bits constructor call from js.gleam.
- **F189**, medium, `compiler-core/src/webassembly/runtime/js.gleam:322`: The
  kinds of a host value are magic numbers kept in step in three places. Add a
  private `Kind` type and one function that turns the I32 into it, with a
  comment that points to `kind` in wasm_host.mjs, and match on its variants in
  both functions.
- **F228**, medium, `compiler-core/src/webassembly.rs:887`: The layout allows
  untagged without a null variant, and five generators repeat the dispatch on
  the variant. Replace the two fields with an enum such as Tagged { null } /
  NullOrOther { null, other }, and add one dispatch helper used by eq, hash,
  repr, view and host.
- **F235**, medium, `compiler-core/src/webassembly/scope.rs:95`: The list of
  the Gleam globals is also a cache of generated functions by string key, with
  duplicates and linear searches. Memoize generated functions through
  BuiltinFunction variants, stop the pushes in inspect and hash, and keep
  globals as a map of the Gleam names.
- **F252**, medium, `compiler-core/src/webassembly.rs:776`: The AST of a type
  is cloned per constructor and per query, and Variant allows a tag on a
  struct or a union without one. Share Rc<CustomType>, and have Variant keep
  the type and the index of the constructor, with the tag derived from them.
- **F253**, medium, `compiler-core/src/webassembly/scope.rs:42`: The kind is
  redundant, the lookup of a global is linear, and Rust functions have two
  lookups. Drop IdKind and match on the index, keep globals in a map by name,
  and reach the Rust functions only through rust_function.
- **F254**, medium, `compiler-core/src/webassembly/scope.rs:151`: Two
  traversals kept in sync by hand, joined by the address of AST nodes.
  Allocate the locals during the generation, with wasm_local, in a context of
  the current function, and remove Locals' pre-pass.
- **F255**, medium, `compiler-core/src/webassembly.rs:4168`: The state of the
  current function lives in Generator and is restored by hand, and the
  emission is written twice. Group that state in a FunctionContext replaced in
  one place, share the emission between the two functions, and join function
  and function_generic.
- **F258**, medium, bug, `compiler-core/src/webassembly.rs:1354`: The same bug
  as F001.
- **F006**, low, `compiler-core/src/webassembly.rs:1807`: A closed set of
  external types is kept as strings. Add an enum WasmExternal with by_name,
  val_type, to_str and runtime_only, and use it in BuiltinType::External and
  CustomType::External. The expect and the None == None case go away.
- **F007**, low, `compiler-core/src/webassembly.rs:888`: The pair of fields
  allows an impossible state. Replace it by an enum, such as Tagged { null:
  Option<usize> } and NullOr { null: usize }, with methods tagged(),
  null_tag() and first_specific_field().
- **F011**, low, `compiler-core/src/webassembly.rs:1028`: An Option that is
  always Some causes ten expects. Make memory a MemoryId in Representations,
  taken from linker.memory(), and drop the field of Generator.
- **F012**, low, `compiler-core/src/webassembly.rs:1298`: A Generator exists
  half built, and a module without lines would be reported as the main module
  with a wrong line. Pass the runtime and the hooks to new, drop the
  line_numbers parameter, and replace the silent fallbacks by an expect with a
  message.
- **F027**, low, `compiler-core/src/webassembly.rs:3399`: An impossible case
  is hidden as an empty list, and knowledge of the layout is recomputed. Pass
  the type arguments as a parameter and keep shared_positions in
  UnionFieldLayout, so the supertype iterates over them.
- **F036**, low, `compiler-core/src/webassembly.rs:4313`: The state (Some,
  None) of closure and its local is representable but impossible. Compute the
  prefix params and locals with one match on closure, and share the generation
  and the ending of the body with _function.
- **F039**, low, `compiler-core/src/webassembly.rs:4185`: A new field of the
  context of a function is easy to forget in the save or the restore. Group
  the fields in a FunctionContext struct that is replaced and restored as one
  value.
- **F040**, low, `compiler-core/src/webassembly/specialization.rs:67`: That
  Literal implies fun is a TypedExpr::Fn is not in the types. Make the variant
  carry the AnonymousFunction, which exists since 2dd3790e6, and pass it to
  function_literal_call.
- **F041**, low, `compiler-core/src/webassembly.rs:4833`: statement accepts an
  Assignment only to panic. Inline its three arms in the match of statements.
- **F045**, low, `compiler-core/src/webassembly.rs:4150`: The id of a
  specialization is a bare u32 among other u32 values. Make it a newtype with
  Display.
- **F052**, low, `compiler-core/src/webassembly.rs:888`: An untagged union
  without a null variant is representable and would generate invalid code.
  Replace the two fields by an enum, Tagged { null_tag: Option<usize> } or
  Untagged { null_tag: usize }.
- **F053**, low, `compiler-core/src/webassembly.rs:6068`: If the two functions
  diverge, a check branches out of the enclosing block instead of failing in
  the compiler. Pass an enum with a target or Impossible, and panic with a
  message when a check is emitted with Impossible.
- **F054**, low, `compiler-core/src/webassembly/scope.rs:449`: A Result
  encodes a case that does not exist. Return (LocalId, LocalId), remove the
  two dead arms and the check in insert_echo, and add helpers for writing to
  the buffer and for the newline.
- **F058**, low, `compiler-core/src/webassembly/scope.rs:42`: A mismatched
  pair is representable. Remove IdKind, match on IdIndex, and add an accessor
  that returns Option<FunctionId> for the two repeated tests.
- **F063**, low, `compiler-core/src/webassembly/builtins.rs:1009`: The
  signature allows combinations without meaning, such as a null variant with a
  tag. Use an enum with Null(TypeId) and Struct { type_index, tag, fields },
  built in a single match, keeping the call of constructed for the null
  variant.
- **F069**, low, `compiler-core/src/webassembly/builtins.rs:442`: A closed set
  of external types is passed as strings. Add an enum WasmExternal, parsed
  from the name the program declares and used by BuiltinType::External and
  wasm_external, and make every arm of type_() produce BuiltinType.
- **F083**, low, `compiler-core/src/webassembly/glue.rs:162`: One Abi type
  serves params, list items and returns, so impossible cases are handled with
  expect and panic. Split it into a param ABI (scalars, string, list of
  storable items) and a return ABI, and resolve each param once to a Lower
  value and the return to a Lift value.
- **F084**, low, `compiler-core/src/webassembly/host.rs:55`: The Tuple and
  Opaque variants mean different things in each direction. Split them into
  TupleToJs/TupleFromJs and OpaqueToJs/OpaqueFromJs, as Dynamic already is,
  and create js_array_new only to JavaScript.
- **F099**, low, `compiler-core/src/webassembly/string.rs:1191`: The bool and
  the local that is valid only with it can disagree. Use separator:
  Option<LocalId>, which string_join_signature and separator_before take and
  hand to the closure, and an enum or two functions at the call sites.
- **F105**, low, `compiler-core/src/webassembly/string.rs:267`: The rule that
  it is only called with UTF8 is a convention. Take the Utf8String as an
  argument, with code_string_join destructuring it as code_string_concat does,
  and drop the match and the unreachable!.
- **F109**, low, `compiler-core/src/webassembly/instructions.rs:84`: The type
  allows a missing memory that never happens, and the body of each memory
  method is copied 10 times. Use `memory: MemoryId` and add private
  `load(kind, arg)` and `store(kind, arg)` helpers.
- **F117**, low, `compiler-core/src/webassembly/link.rs:680`: A missed global
  or table would be relocated to index 0 in silence. Keep `Option<u32>` in
  `Indexes` and `expect` it in `Relocation`, and fix the order in the doc of
  `stubs`. A newtype for the indexes of builtins-wasm is optional.
- **F118**, low, `compiler-core/src/webassembly/link.rs:11`: AGENTS.md says
  that a file starts with the SPDX header, so move it to the top. Name the
  tuples with small structs (signature, table limits, segment), and extract
  the element, data and name arms of `parse`.
- **F120**, low, `compiler-core/src/webassembly/monomorphize.rs:692`:
  `LetFunction` allows an assignment that is not a function bound to a name,
  and the consumer drops that case in silence. Store the destructured fields
  (name, definition, location, type, arguments, body) in `LetFunction` when it
  is built.
- **F128**, low, `compiler-core/src/webassembly/specialization.rs:257`: The
  result of the check is discarded and recomputed with two `expect`. Bind
  `(params, return_)` at the start of `identity` and pass them to the `Fn` arm
  and to `has_signature`.
- **F129**, low, `compiler-core/src/webassembly/specialization.rs:92`: The
  tuples hide what each position means. Add a struct with `base_name` and
  `type_name`, used as the key of `counts` and inside `SpecializationKey`, and
  a struct for the entries of `generating`.
- **F135**, low, `compiler-core/src/webassembly/scope.rs:95`: Lookup by name
  is linear and a repeated name is silently hidden by the first one. Use a
  HashMap<EcoString, IdIndex>, stop pushing the names of _hash and inspect
  twice, and let the generator look at self.globals when find_local fails,
  without the Scope::Global variant.
- **F139**, low, `compiler-core/src/webassembly/scope.rs:449`: The return type
  of for_echo suggests a case that never happens, handled in two callers.
  Return the two LocalIds, and remove the `if` of insert_echo and the two
  matches.
- **F143**, low, `compiler-core/src/webassembly/hash.rs:69`: The same fold and
  mix code is written twice in hash_instructions. Turn Int and Float into
  their number variant at the start of the function, or in function_hash and
  function_eq together, and drop the `fold` closure.
- **F147**, low, `compiler-core/src/webassembly/dynamic.rs:34`: Cast has
  fields that are the same for each value and a list of calls that can be
  empty. Use `Call(FunctionId)` and a StringTree variant with its two
  functions, drop dynamics_index and from_array, and make the locals of the
  loop in the Array arm.
- **F151**, low, `compiler-core/src/webassembly/dynamic.rs:454`: The type
  allows a number without a box, which never happens and needs a panic. Return
  an enum with the box or the RefType from dynamic_box, and match only on it
  in dynamic.rs and host.rs.
- **F163**, low, `compiler-core/src/webassembly/panic.rs:533`: The fixed-size
  parameter list is a Vec, which needs an unreachable!, and Result stands for
  param or literal. Use an array of 8 types with map, so the pattern is
  irrefutable, and a small enum or a print helper for the pieces.
- **F169**, low, `compiler-core/src/webassembly/stdlib.rs:131`: A new inline
  builtin that needs a conversion of its arguments compiles with no prompt to
  decide. Match exhaustively on the builtin, best on the InlineBuiltin type of
  F167, and then on the index.
- **F192**, low, `compiler-core/src/webassembly/runtime/string.gleam:97`: The
  sentinel is contained but not documented, and is tested in two styles. Add a
  doc comment to `find` that says it gives -1 when there is no match, and use
  the same test in string_contains.
- **F193**, low, `compiler-core/src/webassembly/runtime/js.gleam:302`: A new
  variant of Dynamic would go to `other` without an exhaustiveness error.
  Replace `_` by `DOther(..)`.
- **F202**, low, `builtins-wasm/src/lib.rs:76`: Any width other than 32
  silently means 64, and the calls pass a bare bool or u32. Add IntWidth and
  FloatWidth enums in num.rs, and make _config trap on a width other than 32
  or 64.
- **F209**, low, `builtins-wasm/src/pow.rs:572`: The magic numbers of
  checkint. Return an enum Parity { NotInt, Odd, Even }; keep pow as in the
  reference.
- **F214**, low, `compiler-core/src/build.rs:191`: programs: true without
  dependencies is still representable and would panic in module_imported.
  Replace the bool and the slice with one value, such as an enum TypeModules |
  Programs { dependencies }, passed to the package compiler.
- **F220**, low, `compiler-core/src/warning.rs:432`: Only the unreachable arm
  is left, needed for exhaustiveness over a type of the upstream. Narrowing
  the field would change upstream code for little gain, so leave it.
- **F224**, low, `compiler-core/src/javascript.rs:1455`: A bool set after
  construction changes the mode of the generator, with dummy values beside it.
  Put the mode in ModuleConfig as an enum, such as Module or TypesOnly, so it
  is fixed at construction. Keep the change small, as the file is of the
  upstream.
- **F244**, low, `compiler-core/src/webassembly/dynamic.rs:851`: The names and
  signatures of the runtime functions are written again in Rust with no check.
  For the ones that are not generic, take the type from the TypedFunction, and
  name them with an enum that a test compares with runtime::modules().
- **F245**, low, `compiler-core/src/webassembly.rs:1028`: The type says that
  the memory can be missing, which never happens. Make it MemoryId and remove
  the ten expects; write the conversions of the config as From impls.
- **F256**, low, `compiler-core/src/webassembly/instructions.rs:76`: The same
  data is kept twice, and an Option is never None during generation. Give
  Generator one Representations with memory: MemoryId, and use WasmInt and
  WasmFloat in place of IntType and FloatType.
- **F259**, low, `compiler-core/src/webassembly.rs:6941`: A mismatch between
  the placeholder and the body would only show when the wasm module is
  validated. Compare the params and the results of the two types in
  replace_function_body with a debug_assert_eq!.

## Repeated decisions

- **F003**, medium, bug, `compiler-core/src/webassembly.rs:2219`: The modules
  of the program are computed by two walks that disagree on the hook modules
  and on a missing module. Compute the reachable modules once, from the module
  and its hook modules, and use that list in types_imported,
  validate_numeric_literals and javascript_host. Drop the iter::once chains
  where all_modules already has the main module.
- **F032**, medium, `compiler-core/src/webassembly.rs:5147`: Two arms do the
  same field access and one copies union_field_get. Merge them in one
  or-pattern arm that pushes the record and calls a shared record_field_get
  (see F048).
- **F035**, medium, `compiler-core/src/webassembly.rs:4243`: The preparation
  of a module function exists in three copies and its dispatch in two. Extract
  one function that picks the name and the Monomorphizer, prepares the local
  functions and calls the generator, and make var look the function up in
  self.functions.
- **F047**, medium, `compiler-core/src/webassembly.rs:6546`: The operator to
  instruction mapping and the overflow choice exist in two copies. Extract one
  function that emits the operation over the operands on the stack, given the
  operator, the operand type, the location and the division locals, and call
  it from both.
- **F048**, medium, `compiler-core/src/webassembly.rs:6746`: Three copies of
  the same match on the custom type. Add record_field_get and tuple_field_get,
  which work on the value on the stack, and call them after pushing the
  expression or the guard. Drop the u32 round trip.
- **F061**, medium, `compiler-core/src/webassembly/builtins.rs:864`: The
  dispatch on the variants of a union is written three times. Extract one
  helper that builds the per-variant functions and one that emits the
  untagged/tagged dispatch with return_call and a final unreachable, with a
  closure that pushes the arguments.
- **F062**, medium, `compiler-core/src/webassembly/builtins.rs:707`: The index
  of a constructor is looked up by name in five places, and Variant.tag means
  both 'is a union' and 'index'. Store index: usize in Variant, derive the tag
  from the union layout, and have union_subtype_index take or return the
  index.
- **F082**, medium, `compiler-core/src/webassembly/glue.rs:239`: The glue has
  a second cache, keyed by strings that are formatted twice. Add
  BuiltinFunction variants for the glue functions (lower string/list, store,
  lift, Rust glue), keyed by TypeKey, use get_function_builtin and delete
  glue_function.
- **F088**, medium, `compiler-core/src/webassembly/host.rs:107`: The signature
  in JavaScript and the push of converted arguments are written in four
  places. Use js_val_type in function_host_call, and add one helper that
  pushes locals with their conversions.
- **F095**, medium, `compiler-core/src/webassembly/js_string.rs:803`: Two
  copies of the same algorithm of about 90 and 125 lines. Keep one in
  string.rs, with two Instructions methods that depend on the representation
  (the window, and the units of a UTF-8 prefix), and use string_slice for both
  parts.
- **F096**, medium, `compiler-core/src/webassembly/string.rs:690`: Four copies
  of one comparison loop. Extract a wasm function _string_matches_at(a, off,
  b), or an inline Instructions helper if the call costs too much in find, and
  write the four functions with it.
- **F122**, medium, `compiler-core/src/webassembly/specialization.rs:495`: The
  same prelude is written three times. Extract one helper that takes the
  function, the `Monomorphizer` and the specialization and returns the
  monomorphized function and its local functions, and call `with_bound`
  unconditionally here.
- **F133**, medium, `compiler-core/src/webassembly/scope.rs:144`: The decision
  of which node needs a local is written once in the pre-pass and once in the
  generator, and any difference is a panic or an unused local. Allocate each
  local at its point of use in the generator and remove LocalsVisit, LocalKey
  and the insert_*/for_* pairs.
- **F142**, medium, `compiler-core/src/webassembly/hash.rs:138`: That equal
  values have equal hashes depends on two copies of the classification of a
  type kept in step by hand. Extract one classifier that returns an enum of
  the kinds of value, match on it in function_eq and function_hash, and share
  the setup of the function of a variant.
- **F187**, medium, `compiler-core/src/webassembly/runtime/dict.gleam:178`:
  The same three-way decision on booleans is written three times. Add a
  private `Slot` type (entry at i, child at j, empty) with one function that
  computes it, and move the long arms of insert_node and delete_node into
  helpers. Measure lookup, where the Slot would be a new allocation at each
  level.
- **F229**, medium, `compiler-core/src/webassembly/hash.rs:138`: The
  classification of a type is written twice, and part of it a third time in
  function_repr. Extract one classifier shared by eq and hash, a helper for
  the struct-or-builtin choice, and a hash_combine(h) instruction helper.
- **F230**, medium, `compiler-core/src/webassembly.rs:2012`: A new builtin
  name has to be added to three places in step, and `_try` is already missing
  from the list of suggestions. Resolve the name once into an enum that
  validation, generation and the suggestions all use, with one signature
  check.
- **F231**, medium, `compiler-core/src/webassembly/string.rs:377`: The access
  to the cons of a list and the loop over it are copied in several files. Turn
  StringListCons into a ListCons for any item type, with list_for_each,
  list_first and list_rest in Instructions, and use them everywhere.
- **F248**, medium, `compiler-core/src/webassembly.rs:5730`: The body of a
  clause is emitted once per alternative, so nested alternatives multiply the
  code, and the decision tree of the analyser is not used. Emit each body
  once, after a block that the alternatives branch to with their variables in
  shared locals; later, generate from CompiledCase as JavaScript does.
- **F251**, medium, `compiler-core/src/webassembly/hash.rs:138`: Each
  operation classifies the Gleam type again, and the impossible cases are
  panics. Compute one classification enum and match on it in every operation;
  as a first step, share the is_struct choice in one function.
- **F008**, low, `compiler-core/src/webassembly.rs:1853`: The same type is
  built in three places, and the helper is a method in dynamic.rs. Make it a
  free function in runtime.rs and use it in representation and represent too.
- **F009**, low, `compiler-core/src/webassembly.rs:1619`: Join the five
  identical arms of builtin_type with |.
- **F015**, low, `compiler-core/src/webassembly.rs:875`: The module and the
  name of Never are written twice, and changing one alone breaks the check in
  silence. Add constants NEVER_MODULE and NEVER_NAME and use them in both
  functions.
- **F018**, low, `compiler-core/src/webassembly.rs:3902`: Two matches over
  Constant repeat the same decisions. Extract a function that gives the
  literal a constant stands for and one that keeps only the stored elements.
  Match BinOp::Concatenate in the pattern, with one panic arm for the
  constants that cannot reach the generation.
- **F020**, low, `compiler-core/src/webassembly.rs:3111`: The same struct and
  reference types are built by hand in five places. Make ref_type(id,
  nullable) and immutable_struct(val_types) free functions, use them
  everywhere, and remove composite_val_type.
- **F021**, low, `compiler-core/src/webassembly.rs:3521`: The cache pattern is
  written five times. Add cached_wasm_type(key, reserved, add) and use it in
  the five places, leaving closure_type_by_name out.
- **F022**, low, `compiler-core/src/webassembly.rs:3429`: The same field name
  and the same filter are written three times. Add a free function
  field_name(position, argument) and one function that gives the stored fields
  of a constructor with their index, name and val type.
- **F025**, low, `compiler-core/src/webassembly.rs:3819`: The Var arm still
  chooses the zero by type in six branches although const_expr_zero derives it
  from the wasm type. Use const_expr_zero for every value that is not a
  reference, so only the reference branches stay.
- **F026**, low, `compiler-core/src/webassembly.rs:2745`: The Array and Struct
  cases are resolved twice, and 'keep only the first error' is written in four
  places. Extract the common Array and Struct part and add a report_error
  method. Keep Union separate.
- **F033**, low, `compiler-core/src/webassembly.rs:5098`: The setup of a list
  literal is written twice. Extract a list_cons(type) that returns the
  supertype and the cons function, use it in both, and drop the dangling
  mono_union_subtype_index call. The Tuple arms share too little to merge.
- **F034**, low, `compiler-core/src/webassembly.rs:4635`: A new builtin has to
  be added to two chains, and the final find_global_expect depends on the
  validation. Classify the name once into an enum that both functions match
  on.
- **F042**, low, `compiler-core/src/webassembly.rs:5305`: Pushing a function
  as a value is two lines repeated in seven places. Add a helper that pushes
  the closure of a function, and one for an imported function used by the two
  equal arms.
- **F051**, low, `compiler-core/src/webassembly.rs:6496`: The field access of
  a pattern is a third form of field_get. Use local_get with field_get or
  variant_field_get, keeping the case of a unit field, which pushes 0 without
  reading the value, and read field_indices once.
- **F055**, low, `compiler-core/src/webassembly.rs:6351`: Add one function
  that gives the index of a constructor by name, use it in the six places, and
  delete the rebindings.
- **F060**, low, `compiler-core/src/webassembly/builtins.rs:35`: Four enum
  variants stand for one concept. Merge them into Repr(ValType, TypeKey),
  which also removes the if-chain that picks one in function_repr
  (builtins.rs:1147-1157).
- **F064**, low, `compiler-core/src/webassembly/builtins.rs:1168`: Four copies
  of 'ensure memory, then call a rust function that writes the text'. Add one
  helper that takes the name, the value type, the global and the maximum
  length, and call it from the four places.
- **F068**, low, `compiler-core/src/webassembly/builtins.rs:687`: The same
  choice is written three times and the placeholder steps twice. Add
  get_function_of_type(builtin, type_, code_fn) for the choice and a
  builtin_placeholder helper used by both getters.
- **F075**, low, `compiler-core/src/webassembly/bit_array.rs:1236`: Small
  repeated sequences. Add an instruction that loads a word from a byte index,
  a helper that packs the UTF-8 bytes of a string used by both functions, and
  a words_type next to bits_type.
- **F080**, low, `compiler-core/src/webassembly/glue.rs:260`: The copy loop
  between bytes and linear memory exists twice in each direction. Make
  _lift_string load ptr and len and call _memory_to_string, share one
  Instructions helper for the store loop, and add a helper for the
  cabi_realloc(0, 0, align, size) call.
- **F093**, low, `compiler-core/src/webassembly/host.rs:344`: Add a method
  js_value_type() and a helper that tests whether a type is a given named type
  of the runtime, and use them in these places.
- **F102**, low, `compiler-core/src/webassembly/js_string.rs:175`: Add the
  free functions inc and while_lt over InstrSeqBuilder, with the exit block
  given to the body, and use them in ascii_prefix, utf8_count, code_to_utf8
  and code_from_utf8.
- **F112**, low, `compiler-core/src/webassembly/instructions.rs:1197`: The two
  arms are the same code. Write `float_div` once with `float_const`,
  `float_ne`, `repr.float.val_type()` and `float_div_raw`, and delete the
  `f32_div` and `f64_div` binops.
- **F113**, low, `compiler-core/src/webassembly/instructions.rs:1134`: The
  check and the conversion of a literal are two functions, and the conversion
  accepts an infinity. Replace them with one `literal(value) -> Option<_>` per
  type, used by the validator and by the constants, and give the enums a
  `name()` for the errors.
- **F114**, low, `compiler-core/src/webassembly/instructions.rs:1266`: Two
  copies of one struct. Share the code of `new`, `wasm_type` and `val_type`
  over the element type, and keep the two names as thin newtypes if the
  distinction helps.
- **F119**, low, `compiler-core/src/webassembly/monomorphize.rs:340`: The
  chain has redundant and unreachable branches. Use one exhaustive `match` on
  the collapsed type, as `free_variables` does, with `never_type()` for an
  unbound variable, and delete `get_unbound_or_generic_id`.
- **F126**, low, `compiler-core/src/webassembly.rs:7437`: Two traversals of a
  type do the same search. Keep one that stops early and takes a predicate on
  the id of the variable, and use it for `is_generic_type` and
  `has_free_variables`.
- **F130**, low, `compiler-core/src/webassembly/specialization.rs:198`: The
  rule of the base name is kept in step by hand in three places. Add one
  `function_base_name(module, name)` on `Generator`, use it in the three, and
  remove the comment.
- **F136**, low, `compiler-core/src/webassembly/liveness.rs:93`: Four
  read-only walks repeat the same descent. Collect calls, allocation, loops
  and sets in one walrus::ir::Visitor run with dfs_in_order, keep
  assert_non_null by hand, and put the allow on the functions that still need
  it.
- **F144**, low, `compiler-core/src/webassembly/hash.rs:331`: Seven copies of
  one step in two files. Add a method on Instructions in hash.rs that combines
  the hash on the stack into `h` (xor is commutative, so `local_get(h)` can
  come last), use it in all of them and make MULTIPLIER private.
- **F148**, low, `compiler-core/src/webassembly/dynamic.rs:141`: A loop in
  wasm does what the existing Cast::With does for lists and dicts. Add
  `dynamic_array_with(array, cast)` to runtime/dynamic.gleam with
  array_to_list, map and array_from_list, and remove Cast::Array.
- **F150**, low, `compiler-core/src/webassembly/dynamic.rs:363`: The type of a
  closure and the type in the signature of dynamic_other are written apart and
  could differ. Compute equal_type, hash_type and inspect_type once, as
  view_type, and extract the repeated block that makes each closure.
- **F152**, low, `compiler-core/src/webassembly/array.rs:573`: Four loops over
  an index repeat the exit test and the increment. Add a method to
  Instructions that takes the index, the limit and the body, and use it in
  those four.
- **F153**, low, `compiler-core/src/webassembly/array.rs:419`: Each function
  that walks a list looks up the same layout. Generalize StringListCons to a
  layout for any item type, with methods on Instructions to read the first and
  the rest.
- **F154**, low, `compiler-core/src/webassembly/array.rs:93`: The text of an
  error can differ from the check that gives it. Build the text from shape(),
  and extract the unification of a slot.
- **F158**, low, `compiler-core/src/webassembly/hash.rs:39`: The same
  extraction is written four times and the same check three. Add a function
  that gives the only param of a function type, and one that checks the
  signature `fn(a) -> X`, and use them for the three builtins.
- **F162**, low, `compiler-core/src/webassembly/instructions.rs:707`: Dead
  function that duplicates the print loop of code_panic_exit. Delete
  show_error_message, or turn it into a helper that prints one pushed string
  and call it from panic.rs.
- **F165**, low, `compiler-core/src/webassembly/panic.rs:403`: The Dynamic
  type is rebuilt in 11 places and its constructors live in panic.rs. Add
  dynamic_type() to dynamic.rs, move dynamic_nil and push_dynamic_* there, and
  use them everywhere.
- **F166**, low, `compiler-core/src/webassembly/panic.rs:280`: Repeated arms.
  Use one arm of push_asserted with an inner if expression.is_literal(), and
  test the condition on the host before the match in panic_details.
- **F168**, low, `compiler-core/src/webassembly/stdlib.rs:140`: Near-identical
  closures and a bool for the direction. Add an enum Shift { Left, Right } and
  one closure that picks the saturated value and the instruction from it.
- **F170**, low, `compiler-core/src/webassembly/tests.rs:176`: The walk over
  the name section is copied six times in test helpers. Extract one iterator
  over the subsections and write the helpers on top of it.
- **F171**, low, `compiler-core/src/webassembly/tests.rs:489`: Add impl
  From<std::process::Output> for WasmOutput, and split codegen_in so
  run_wasm_node_in reuses the modules it already analysed.
- **F172**, low, `compiler-core/src/webassembly/tests.rs:66`: Two near-equal
  analysis blocks in compile_in. Extract a test helper that analyses one
  module, and leave runtime::modules as it is.
- **F176**, low, `compiler-core/src/webassembly/runtime/bit_array.gleam:1136`:
  to_int_loop has a name that does not say what it does and is far from its
  only caller; the aligned/unaligned pairs are undocumented. Rename it to
  read_int_big and move it next to read_int_little. Say in the Bits section
  that the `_bytes` variants are the aligned fast path, and merge pairs or
  drop the `8, 0` arm only after a benchmark.
- **F178**, low, `compiler-core/src/webassembly/runtime/bit_array.gleam:573`:
  Only a one-line accumulation step is repeated. At most, say in the doc of
  utf8_decode that it does not validate because the bytes are those of a
  String; do not merge the two decoders.
- **F179**, low, `compiler-core/src/webassembly/runtime/bit_array.gleam:193`:
  Nine copies of the same computation in two notations. Add `fn
  byte_range(bits) -> #(Int, Int)` (first byte and number of bytes of a
  byte-aligned Bits), or two small functions if the tuple costs too much, and
  use one notation.
- **F181**, low, `compiler-core/src/webassembly/runtime/bit_array.gleam:1403`:
  put_big duplicates write_int_big. Count `at` in bits in base64_decode_loop,
  call write_int_big(out, at, value, 8 * n) and delete put_big.
- **F182**, low, `compiler-core/src/webassembly/runtime/bit_array.gleam:432`:
  The unaligned arm repeats bit_array_write_bits. Replace its last two lines
  by `bit_array_write_bits(bytes, at, bits, bit_array_bit_size(bits))`.
- **F183**, low, `compiler-core/src/webassembly/runtime/bit_array.gleam:118`:
  It is only a possible optimization, with a trade-off, for an operation that
  is rarely used. Proposal: leave it as it is unless a measurement shows a
  gain.
- **F185**, low, `compiler-core/src/webassembly/runtime/dynamic.gleam:290`:
  One bounds check is written twice. Optionally make is_index public as
  `array_has_index` and use it in dynamic_index.
- **F188**, low, `compiler-core/src/webassembly/runtime/dict.gleam:452`: Eight
  traversals repeat the same index loop, one for the entries and one for the
  children of each operation. Add array_fold, and array_all with a
  short-circuit, to array.gleam and write fold_node, entries_node and all_in
  with them, after measuring the cost of the closures. Reword the comment of
  entries_of.
- **F190**, low, `compiler-core/src/webassembly/runtime/js.gleam:240`: Three
  small patterns appear twice each, with the start index computed at each
  call. Add helpers that hide it: host array to list, entry array to dict, and
  list to host array.
- **F197**, low, `compiler-core/src/webassembly/runtime/dict.gleam:1008`: A
  redundant test in a function used only by tests. Remove `&& singleton(node)
  == Error(Nil)`.
- **F198**, low,
  `compiler-core/src/webassembly/runtime/string_tree.gleam:134`: Two loops do
  the same mapping, and from_strings_each does not say that it returns a list
  of trees. Keep one function, for example `to_trees(strings, acc)`, and
  define string_tree_from_strings as string_tree_concat of its result.
- **F203**, low, `builtins-wasm/src/lib.rs:232`: Small repeated bodies in the
  glue exports. Remove str_out in favor of Out::str, give str_fn! an arm with
  a writer, and share one print function for the four io exports.
- **F216**, low, `compiler-core/src/webassembly.rs:427`: The wrong file is
  fixed. The check of the names and the insertion of the runtime modules still
  run once per program instead of once per build. Do both once in
  codegen::WebAssembly::programs. The span at the start of the right file is
  acceptable.
- **F218**, low, `compiler-core/src/build/project_compiler.rs:363`: The write
  of prelude.mjs is duplicated. Write the host for WebAssembly, return early
  only for Erlang, and share the prelude.mjs write. Keep prelude.d.mts for
  JavaScript only.
- **F219**, low, `compiler-core/src/codegen.rs:400`: Three maps and repeated
  LineNumbers. Look up the line numbers of the module in all_line_numbers,
  which would also let webassembly::module drop its line_numbers parameter,
  and derive the typed modules from one map of sources.
- **F225**, low, `compiler-cli/src/run.rs:190`: The path and the write of the
  entrypoint are duplicated. Extract write_entrypoint(paths, target, package,
  contents) and keep the two callers for the bodies.
- **F232**, low, `compiler-core/src/webassembly/glue.rs:259`: Two pairs of
  functions copy the bytes of a string with the same loop. Make _lower_string
  allocate and call _string_to_memory, make _lift_string read ptr and len and
  call _memory_to_string, and share mem_arg().
- **F236**, low, `compiler-core/src/webassembly/builtins.rs:1482`: A Rust
  export is looked up in two ways and the two number reprs are copies. Use
  rust_function for every export, keep their names in one place, and merge the
  reprs into one function that takes the name, the type and the export.
- **F242**, low, `compiler-core/src/webassembly/liveness.rs:219`: Five
  hand-written walks cover different instructions. Use one shared iterator
  over the child sequences of an instruction, or a walrus Visitor for the four
  walks that only read, so that they cover the same ones.
- **F243**, low, `compiler-core/src/webassembly/dynamic.rs:833`: The type of
  the runtime is built by hand in three places. Call runtime_named_type from
  representation and represent, with params that take an EcoString, and place
  it next to represent.
- **F257**, low, `compiler-core/src/webassembly/stdlib.rs:14`: The list of
  inline builtins exists twice, and an assert! checks that they agree.
  Classify each builtin in one place that both functions use, and move
  builtin_type next to BuiltinFunction.
- **F261**, low, `compiler-core/src/webassembly/runtime.rs:47`: The name of
  each runtime module is written in two or three places. Define the constants
  in runtime.rs, use them in SOURCES and HOOKS too, and move ANYREF and
  EXTERNREF next to BOOL_VALTYPE and val_type.

## Names and params

- **F013**, low, `compiler-core/src/webassembly.rs:2170`: The two local names
  say the opposite of the fields of the error. Rename them to declared and
  exported.
- **F023**, low, `compiler-core/src/webassembly.rs:3455`: The name hides that
  the function records a constructed variant. Rename it to
  constructed_union_subtype_index, return a named struct with the supertype,
  the subtype, the variant index and the field types, and use that index
  instead of the second search.
- **F024**, low, `compiler-core/src/webassembly.rs:2448`: The ast of the
  prelude List names type variables that do not exist, and the index of Cons
  is a magic number. Use ast_var("a") and labels rest and first, and add a
  constant for the index of Cons.
- **F028**, low, `compiler-core/src/webassembly.rs:2516`: A doc comment is on
  the wrong function. Move its first two lines to custom_type_definition.
- **F029**, low, `compiler-core/src/webassembly.rs:3902`: The prefix _ marks
  an unused item in Rust, and one name is misspelled. Rename _constant to
  push_constant, is_main_funtion to is_main_function, and the second name in
  closure_adapter to adapter_name.
- **F044**, low, `compiler-core/src/webassembly.rs:4168`: The underscore hides
  the difference between the function that looks in the cache or is the fluent
  wrapper and the one that generates the code. Rename them by one scheme,
  taking into account that expression_code already exists.
- **F056**, low, `compiler-core/src/webassembly.rs:7021`: Rename to
  is_main_function and for_assignment, use is_some_and and an if in
  string_tag, and rename the underscore functions together with F044.
- **F057**, low, `compiler-core/src/webassembly.rs:7117`: Move the two lines
  above qualified_type_name. In mangle, build the suffix of a function without
  slicing the name, and treat the spaces the same way in both branches.
- **F079**, low, `compiler-core/src/webassembly/bit_array.rs:25`: Two meanings
  of Bits in one file, and an invariant (zero bits after size) that open
  fields do not protect. Rename the struct to LiteralBits with private fields,
  and put impl Segment and MAX_LITERAL_INT_SIZE next to what they belong to.
- **F098**, low, `compiler-core/src/webassembly/string.rs:1042`: A boolean
  chooses the name, the matcher and the start of the slice. Replace it with an
  enum Affix { Prefix, Suffix }.
- **F115**, low, `compiler-core/src/webassembly/instructions.rs:591`: A no-op
  has the name of the wasm instruction `end` in a builder where the other
  methods emit what they name. Delete it and drop `.end()` from the chains.
- **F125**, low, `compiler-core/src/webassembly/monomorphize.rs:71`: The
  return value is noise in eight callers. Make `bound` return `()`, and
  optionally collapse the links of both types and assert that the lengths are
  equal before each `zip`.
- **F137**, low, `compiler-core/src/webassembly/liveness.rs:42`: The name
  `leaves` is wrong for functions that do not allocate, and `clearable` looks
  like a query but records the local. Rename `leaves` to something like
  `harmless_callees`, make `clearable` a pure query and record `widened` in
  `clear`.
- **F140**, low, `compiler-core/src/webassembly/scope.rs:214`: Misspelled and
  underscore-prefixed names, and the same operand lookup written twice in each
  of two functions. Extract a function for one operand, rename to
  for_assignment/insert/get, and start `names` empty, unless F133 removes this
  code.
- **F159**, low, `compiler-core/src/webassembly/hash.rs:22`: The comment gives
  a false reason and the name shadows the trait of std. Say that functions are
  equal only when they are the same closure, which has no stable value to
  hash, and rename the enum, with Eq, to names such as HashMethod and
  EqMethod.
- **F175**, low, `compiler-core/src/webassembly/runtime.rs:90`: One
  inconsistent name in a table written by hand. Rename string_tree_is_equal to
  string_tree_equal in runtime/string_tree.gleam and its users. Deriving the
  names from the module is optional.
- **F184**, low, `compiler-core/src/webassembly/runtime/bit_array.gleam:1560`:
  Add `const fnv_offset_basis = -2_128_831_035`, with a comment that it is
  0x811C9DC5 as a signed 32 bit number so that it fits a 32 bit Int, and
  `const fnv_prime = 16_777_619`. Do not use the hex form of the basis.
- **F194**, low, `compiler-core/src/webassembly/runtime/dict.gleam:776`: A
  boolean flag only chooses the order of the arguments of `fun`. In
  dict_combine pass `fun` in one branch and `fn(existing, value) { fun(value,
  existing) }` in the other, and remove the flag.
- **F195**, low, `compiler-core/src/webassembly/runtime/dynamic.gleam:146`:
  dynamic_array takes a List while dynamic_from_array takes an Array. Rename
  only the second, for example to dynamic_tuple, with
  function_dynamic_from_array in dynamic.rs and panic.rs.
- **F196**, low, `compiler-core/src/webassembly/runtime/dynamic.gleam:284`:
  The 8 is a magic number and the error choice is duplicated. Add a named
  constant with a comment that points to the clauses of gleam_stdlib:index/2,
  and one helper that gives the error for a key.
- **F223**, low, `compiler-core/src/config.rs:928`: The values of int, float
  and string break the lowercase convention of gleam.toml. Rename them to i32,
  i64, f32, f64, utf8 and js_string, with the projects that set them. It is a
  change of user-facing format, so the user has to decide it.
- **F241**, low, `compiler-core/src/webassembly/string.rs:126`: The fields of
  the String struct are bare numbers, and these functions bypass Instructions.
  Name the field indexes with constants; building the functions through
  Function/Instructions on first use is optional.
- **F260**, low, `compiler-core/src/webassembly/instructions.rs:4`: Allows
  that are obsolete or hide dead code. Remove clippy::todo, dead_code and the
  two unused ones, delete what the compiler then reports, and drop the
  pub(super) with no effect in webassembly.rs.

## Other

- **F110**, medium, `compiler-core/src/webassembly/instructions.rs:4`: The
  module-wide allow hides four dead methods. Remove it and both
  `#[allow(unused)]`, then delete the dead methods and anything else the
  compiler flags.
- **F121**, medium, bug, `compiler-core/src/webassembly/captures.rs:103`: A
  variable bound by a `case` pattern to a function literal with an annotated
  type variable, used with one type, gives an invalid wasm module. Make
  `Variables` also collect the variables bound by the patterns of `case`
  clauses, so that `bind_lets` and `conflicting_reference` see them, with a
  test that fails first.
- **F199**, medium, `builtins-wasm/tests-data/smoke.mjs:127`: One stale
  assertion aborts the script, so the CI step would fail and the later checks
  (f32 text, 32-bit config, partial writes, memory growth) do not run. Expect
  "0.0" on line 127.
- **F016**, low, `compiler-core/src/webassembly.rs:4`: The allow silences
  nothing today and hides a future todo!. Remove the line.
- **F078**, low, `compiler-core/src/webassembly/bit_array.rs:79`: Dead
  rollback that suggests a partial write is possible. Remove it and document
  that push_segment pushes nothing when it returns None, or split out a
  function that returns the bits of one segment.
- **F138**, low, `compiler-core/src/webassembly/scope.rs:356`: Locals that
  nothing reads are allocated for six kinds of pattern. Make those arms of
  insert_pattern empty, which also removes the I32 local of a discard.
- **F155**, low, `compiler-core/src/webassembly/array.rs:210`: The compiler
  registers a List type that most of these functions do not use. Compute the
  value type inside the Shape::List case only.
- **F160**, low, `compiler-core/src/webassembly/tests.rs:424`: The test job
  would fail on a pull request or a push to main, because nothing installs
  wasmtime and the cross containers have neither tool. Install wasmtime in
  .github/workflows/ci.yaml and exclude the backend tests in the cross rows.
- **F173**, low, `compiler-core/src/webassembly/tests.rs:170`: The runtime is
  analysed again for each compiled test program. Keep it in a thread_local!
  and measure the suite before and after. libtest runs each test in a thread
  of its own, so the gain may be small without another way to share it.
- **F174**, low, `compiler-core/src/webassembly/tests/fail.rs:7`:
  assert_failure and let_assert_failure would pass on a trap. Make them
  compare the whole stderr ("let_assert at src/my/mod.gleam:3\n  Pattern match
  failed...") and status code 1.
- **F191**, low, `compiler-core/src/webassembly/runtime/dict.gleam:1120`: A
  loop does what one wasm instruction does. Add an inline builtin
  `_int_popcount` (i32.popcnt or i64.popcnt by the type of Int), declared in
  base.gleam with the loop as the Erlang body, and measure the dict operations
  before and after.
- **F204**, low, `.github/workflows/ci.yaml:10`: The job for `builtins-wasm`
  exists, but the CI runs only on a pull request or a push to main, so never
  on this branch. Add `sgleam-wasm` to the branches of `push`.
- **F206**, low, `builtins-wasm/ABI.md:203`: Remove the references to the
  missing document and to memchr, replace the 'older exports' paragraph with a
  table of signatures, and describe the lookup by the export section.
- **F215**, low, `compiler-core/src/build/package_loader.rs:171`: gleam check
  and the language server compile all the dependencies again on each build,
  though no program is generated. PackageLoader already has the field codegen:
  CodegenRequired: bypass the cache only when it is Yes.
- **F238**, low, `compiler-core/src/webassembly/instructions.rs:4`: The allows
  hide dead code such as show_error_message. Remove the file-wide allows and
  the two #[allow(unused)], and delete what the compiler then reports.
