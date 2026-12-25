open Harness
open Printed

let nested_array_text depth = Printf.sprintf {|let a = [1]; for (let i = 1; i < %d; ++i) { a = [a]; } console.log("" + a);|} depth

let () =
  check_refused "an array nested 1001 deep is refused as text" (nested_array_text 1001) "unsupported: turning an array nested deeper than 1000 levels into text";
  check "near miss: an array nested 1000 deep turns into text" (nested_array_text 1000) "1\n";
  check_refused "a circular array is refused as text" {|let a = [1]; a.push(a); console.log("" + a);|} "unsupported: turning a circular array into text";
  check "near miss: one array twice side by side is no cycle" {|let b = [1]; let a = [b, b]; console.log("" + a);|} "1,1\n";
  check "a `\"\": function` property is anonymous" {|console.log({"": function(){}}[""]);|} "[Function (anonymous)]\n";
  check "a `\"\"() {}` method is anonymous" {|console.log({""() {}}[""]);|} "[Function (anonymous)]\n";
  check "a `\"\": () => 1` arrow is anonymous" {|const o = {"": () => 1}; console.log(o[""]);|} "[Function (anonymous)]\n";
  check "near miss: a `\"a\": function` property is named a" {|console.log({"a": function(){}}["a"]);|} "[Function: a]\n";
  check_refused "a `__proto__` write is refused" {|const o = {}; o.__proto__ = { a: 1 }; console.log(o.a);|} "unsupported: writing `__proto__`, which sets an object's prototype";
  check_refused "a `[\"__proto__\"]` write is refused" {|const o = {}; o["__proto__"] = 1;|} "unsupported: writing `__proto__`, which sets an object's prototype";
  check "near miss: a `proto` write is a property" {|const o = {}; o.proto = 1; console.log(o.proto);|} "1\n";
  check "div_trunc rounds toward zero" {|console.log(div_trunc(-7, 2));|} "-3\n";
  check "div_floor rounds down" {|console.log(div_floor(-7, 2));|} "-4\n";
  check "near miss: a division by zero is JavaScript's" {|console.log(div_trunc(1, 0), div_floor(-1, 0));|} "Infinity -Infinity\n";
  check "to_i32_wrapped wraps to 32 bits" {|console.log(to_i32_wrapped(70000 * 70000));|} "605032704\n";
  check "a conversion is its argument" {|console.log(to_number(to_i32(7)), to_i64(8));|} "7 8\n";
  check_refused "a conversion takes exactly one argument" {|console.log(to_i32(1, 2));|} "unsupported: `to_i32` takes exactly one argument";
  check "near miss: a program's own div_trunc is its own" {|function div_trunc(a, b) { return a - b; } console.log(div_trunc(7, 2));|} "5\n";
  check "index_of_starting_at is a search from a position" {|console.log(index_of_starting_at("a,b,c", ",", 2));|} "3\n";
  check_refused "index_of_starting_at takes exactly three arguments" {|console.log(index_of_starting_at("a,b", ","));|} "unsupported: `index_of_starting_at` takes exactly three arguments";
  check "process.argv is the VM's arguments, here none" {|console.log(process.argv.length);|} "0\n";
  finish "VM PRINTING"
