//// The time of the functions of the standard library that use the runtime of
//// the WebAssembly target. Prints one line for each one, with its name and
//// the nanoseconds of a call, separated by a tab.

// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

import gleam/bit_array
import gleam/dict
import gleam/dynamic
import gleam/dynamic/decode
import gleam/float
import gleam/int
import gleam/io
import gleam/list
import gleam/string
import gleam/string_tree
import gleam/uri

@external(webassembly, "./clock.mjs", "now")
fn now() -> Float

/// The samples of each function, of which the fastest counts, as the others
/// have more of the noise of the machine.
const samples = 60

/// The shortest time of a sample, in milliseconds.
const sample_time = 4.0

fn run(name: String, function: fn() -> a) -> Nil {
  let calls = calibrate(function, 1)
  let time =
    list.repeat(Nil, samples)
    |> list.map(fn(_) { time(function, calls) })
    |> list.fold(1.0e30, float.min)
  let nanoseconds = time *. 1_000_000.0 /. int.to_float(calls)
  io.println(
    name <> "\t" <> float.to_string(float.to_precision(nanoseconds, 1)),
  )
}

fn calibrate(function: fn() -> a, calls: Int) -> Int {
  case time(function, calls) >=. sample_time {
    True -> calls
    False -> calibrate(function, calls * 2)
  }
}

fn time(function: fn() -> a, calls: Int) -> Float {
  let start = now()
  repeat(function, calls)
  now() -. start
}

fn repeat(function: fn() -> a, calls: Int) -> Nil {
  case calls {
    0 -> Nil
    _ -> {
      let _ = function()
      repeat(function, calls - 1)
    }
  }
}

pub fn main() -> Nil {
  let ascii = string.repeat("The quick brown fox, jumps over. ", 300)
  let mixed = string.repeat("Olá, açaí! 日本 e\u{301} 👩‍👩‍👧 fim. ", 300)
  texts("ascii", ascii)
  texts("mixed", mixed)
  texts("short", "Olá, João!")
  bytes("10k", bit_array.from_string(ascii))
  bytes("short", <<1, 2, 3, 4, 5, 6, 7>>)
  numbers()
  trees(ascii)
  dicts()
  dynamics()
  uris(ascii, mixed)
}

fn texts(kind: String, text: String) -> Nil {
  let name = fn(name) { "string " <> name <> " " <> kind }
  let spaces = "   \n" <> text <> "   \n"
  let graphemes = string.to_graphemes(text)
  let codepoints = string.to_utf_codepoints(text)
  run(name("length"), fn() { string.length(text) })
  run(name("to_graphemes"), fn() { string.to_graphemes(text) })
  run(name("pop_grapheme loop"), fn() { pop_all(text, 0) })
  run(name("slice"), fn() { string.slice(text, 5, 100) })
  run(name("slice from end"), fn() { string.slice(text, -5, 3) })
  run(name("drop_start"), fn() { string.drop_start(text, 5) })
  run(name("drop_end"), fn() { string.drop_end(text, 5) })
  run(name("first"), fn() { string.first(text) })
  run(name("last"), fn() { string.last(text) })
  run(name("reverse"), fn() { string.reverse(text) })
  run(name("trim"), fn() { string.trim(spaces) })
  run(name("trim_start"), fn() { string.trim_start(spaces) })
  run(name("trim_end"), fn() { string.trim_end(spaces) })
  run(name("to_utf_codepoints"), fn() { string.to_utf_codepoints(text) })
  run(name("from_utf_codepoints"), fn() {
    string.from_utf_codepoints(codepoints)
  })
  run(name("contains"), fn() { string.contains(text, "not there") })
  run(name("crop"), fn() { string.crop(text, ".") })
  run(name("split"), fn() { string.split(text, " ") })
  run(name("split_once"), fn() { string.split_once(text, ",") })
  run(name("split graphemes"), fn() { string.split(text, "") })
  run(name("replace"), fn() { string.replace(text, ",", ";;") })
  run(name("join"), fn() { string.join(graphemes, "-") })
  run(name("remove_prefix"), fn() { string.remove_prefix(text, "Ol") })
  run(name("remove_suffix"), fn() { string.remove_suffix(text, ". ") })
  run(name("inspect"), fn() { string.inspect(text) })
}

fn pop_all(text: String, count: Int) -> Int {
  case string.pop_grapheme(text) {
    Ok(#(_, rest)) -> pop_all(rest, count + 1)
    Error(Nil) -> count
  }
}

fn bytes(kind: String, bits: BitArray) -> Nil {
  let name = fn(name) { "bit_array " <> name <> " " <> kind }
  let base64 = bit_array.base64_encode(bits, True)
  let base64_url = bit_array.base64_url_encode(bits, True)
  let base16 = bit_array.base16_encode(bits)
  let text = string.repeat("a", bit_array.byte_size(bits))
  let odd = <<bits:bits, 1:3>>
  run(name("base64_encode"), fn() { bit_array.base64_encode(bits, True) })
  run(name("base64_url_encode"), fn() {
    bit_array.base64_url_encode(bits, True)
  })
  run(name("base16_encode"), fn() { bit_array.base16_encode(bits) })
  run(name("base64_decode"), fn() { bit_array.base64_decode(base64) })
  run(name("base64_url_decode"), fn() {
    bit_array.base64_url_decode(base64_url)
  })
  run(name("base16_decode"), fn() { bit_array.base16_decode(base16) })
  run(name("pad_to_bytes"), fn() { bit_array.pad_to_bytes(odd) })
  run(name("starts_with"), fn() { bit_array.starts_with(bits, bits) })
  run(name("byte_size"), fn() { bit_array.byte_size(bits) })
  run(name("from_string"), fn() { bit_array.from_string(text) })
  run(name("to_string"), fn() { bit_array.to_string(bits) })
  run(name("is_utf8"), fn() { bit_array.is_utf8(bits) })
  run(name("inspect"), fn() { bit_array.inspect(bits) })
}

fn numbers() -> Nil {
  let number = int.random(1) + 1_234_567_890
  run("int parse", fn() { int.parse("1234567890") })
  run("int parse short", fn() { int.parse("42") })
  run("int base_parse", fn() { int.base_parse("499602D2", 16) })
  run("int to_base_string", fn() { int.to_base_string(number, 2) })
  run("int to_base16", fn() { int.to_base16(number) })
  run("int to_string", fn() { int.to_string(number) })
  run("int bitwise_not", fn() { int.bitwise_not(number) })
  run("int bitwise_and", fn() { int.bitwise_and(number, 255) })
  // A product of 1000 ints that stays at 1 or -1, which `make checked`
  // checks for overflow.
  let signs = list.flatten(list.repeat([1, -1], 500))
  run("int product", fn() { int.product(signs) })
}

fn trees(text: String) -> Nil {
  let name = fn(name) { "string_tree " <> name }
  let parts = string.split(text, " ")
  let tree = string_tree.from_strings(parts)
  let other = string_tree.from_strings(parts)
  let text = string_tree.from_string(text)
  run(name("is_empty"), fn() { string_tree.is_empty(tree) })
  run(name("is_equal"), fn() { string_tree.is_equal(tree, other) })
  run(name("from_strings"), fn() { string_tree.from_strings(parts) })
  run(name("append loop"), fn() {
    list.fold(parts, string_tree.new(), string_tree.append)
    |> string_tree.to_string
  })
  run(name("lowercase"), fn() { string_tree.lowercase(text) })
  run(name("uppercase"), fn() { string_tree.uppercase(text) })
  run(name("reverse"), fn() { string_tree.reverse(text) })
  run(name("replace"), fn() { string_tree.replace(text, ",", ";") })
  run(name("split"), fn() { string_tree.split(text, " ") })
}

fn dicts() -> Nil {
  let name = fn(name) { "dict " <> name }
  let numbers =
    int.range(from: 1, to: 1001, with: [], run: list.prepend)
    |> list.map(fn(n) { #(n, n) })
  let words = list.map(numbers, fn(n) { #(int.to_string(n.0), n.1) })
  let by_number = dict.from_list(numbers)
  let by_word = dict.from_list(words)
  let keys = list.take(dict.keys(by_number), 100)
  let other = dict.from_list(list.map(numbers, fn(n) { #(n.0 + 500, n.1) }))
  let without_one = dict.delete(by_number, 1)
  run(name("from_list"), fn() { dict.from_list(numbers) })
  run(name("from_list words"), fn() { dict.from_list(words) })
  run(name("to_list"), fn() { dict.to_list(by_number) })
  run(name("keys"), fn() { dict.keys(by_number) })
  run(name("values"), fn() { dict.values(by_number) })
  run(name("has_key"), fn() { dict.has_key(by_number, 77) })
  run(name("has_key word"), fn() { dict.has_key(by_word, "77") })
  run(name("take"), fn() { dict.take(by_number, keys) })
  run(name("drop"), fn() { dict.drop(by_number, keys) })
  run(name("merge"), fn() { dict.merge(by_number, other) })
  run(name("combine"), fn() { dict.combine(by_number, other, int.add) })
  run(name("combine smaller first"), fn() {
    dict.combine(without_one, other, int.add)
  })
  run(name("group"), fn() { list.group(numbers, fn(n) { n.0 % 10 }) })
}

/// A plain object of the host with `keys` keys, of which `name` and `age` are
/// the ones that `person` reads.
@external(webassembly, "./host.mjs", "object")
fn host_object(keys: Int) -> dynamic.Dynamic

/// A value of a type that is not one of `Dynamic`, which a cast to `Dynamic`
/// boxes with its table of functions.
type Point {
  Point(x: Int, y: Int)
}

fn dynamics() -> Nil {
  let name = fn(name) { "dynamic " <> name }
  let int = dynamic.int(1)
  let float = dynamic.float(1.5)
  let string = dynamic.string("text")
  let bits = dynamic.bit_array(<<1, 2>>)
  let bool = dynamic.bool(True)
  let items = list.repeat(dynamic.int(1), 1000)
  let list = dynamic.list(items)
  let array = dynamic.array(items)
  let properties =
    dynamic.properties(
      list.index_map(items, fn(item, i) { #(dynamic.int(i), item) }),
    )
  let record =
    dynamic.properties([
      #(dynamic.string("name"), string),
      #(dynamic.string("age"), int),
    ])
  let person = {
    use name <- decode.field("name", decode.string)
    use age <- decode.field("age", decode.int)
    decode.success(#(name, age))
  }
  run(name("classify"), fn() { dynamic.classify(int) })
  run(name("int"), fn() { dynamic.int(2) })
  run(name("list"), fn() { dynamic.list(items) })
  // `decode.at` casts its key to `Dynamic`, here a list of 1000 records, and
  // the dict has no key to compare it with.
  let points = list.repeat(Point(1, 2), 1000)
  let no_properties = dynamic.properties([])
  run(name("cast list of records"), fn() {
    decode.run(no_properties, decode.at([points], decode.int))
  })
  run(name("decode int"), fn() { decode.run(int, decode.int) })
  run(name("decode float"), fn() { decode.run(float, decode.float) })
  run(name("decode string"), fn() { decode.run(string, decode.string) })
  run(name("decode bool"), fn() { decode.run(bool, decode.bool) })
  run(name("decode bit_array"), fn() { decode.run(bits, decode.bit_array) })
  run(name("decode wrong type"), fn() { decode.run(string, decode.int) })
  // The time of these two does not depend on the number of items.
  run(name("classify array"), fn() { dynamic.classify(array) })
  run(name("decode wrong type array"), fn() { decode.run(array, decode.int) })
  run(name("decode list"), fn() { decode.run(list, decode.list(decode.int)) })
  run(name("decode dict"), fn() {
    decode.run(properties, decode.dict(decode.int, decode.int))
  })
  run(name("decode optional"), fn() {
    decode.run(int, decode.optional(decode.int))
  })
  run(name("decode record"), fn() { decode.run(record, person) })
  // `decode.field` of an object of the host, whose time depends on its keys.
  list.each([2, 102, 1002], fn(keys) {
    let object = host_object(keys)
    run(name("decode host record " <> int.to_string(keys)), fn() {
      decode.run(object, person)
    })
  })
}

fn uris(ascii: String, mixed: String) -> Nil {
  let name = fn(name) { "uri " <> name }
  let encoded_ascii = uri.percent_encode(ascii)
  let encoded_mixed = uri.percent_encode(mixed)
  let query =
    list.repeat("name=Jo%C3%A3o+Silva&age=42", 100) |> string.join("&")
  run(name("percent_encode ascii"), fn() { uri.percent_encode(ascii) })
  run(name("percent_encode mixed"), fn() { uri.percent_encode(mixed) })
  run(name("percent_encode short"), fn() { uri.percent_encode("a b&c") })
  run(name("percent_decode ascii"), fn() { uri.percent_decode(encoded_ascii) })
  run(name("percent_decode mixed"), fn() { uri.percent_decode(encoded_mixed) })
  run(name("percent_decode short"), fn() { uri.percent_decode("a%20b%26c") })
  run(name("parse_query"), fn() { uri.parse_query(query) })
}
