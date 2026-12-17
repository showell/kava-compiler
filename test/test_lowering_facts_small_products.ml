(* Small_products (lowering_facts/small_products.ml): each kind of bounded
   operand beside its near miss, held by the trap census of a compiled plant:
   a product the operands bound is Elided, one they don't is Checked (a
   plant's loop step, i++ under i < xs.length, is Elided too: Range_facts,
   one more in each count of a plant with that loop). Its
   line: `LOWERING FACTS SMALL PRODUCTS: N of N cases`. *)

open Wasm_lowering

let failures = ref 0
let checks = ref 0

let check what got expected =
  incr checks;
  if got <> expected then begin
    incr failures;
    Printf.printf "FAIL %s\n  got      %s\n  expected %s\n" what got expected
  end

(* The products elided in [text]'s census, or why it didn't compile. *)
let elided text =
  match Program_module.compiled ~file:"plant.kava" ~exports:[] ~keep:[] ~free_body:Listing text with
  | Compiled c -> Printf.sprintf "%d elided" c.census.elided
  | Kava_refused why -> "kava refused: " ^ why
  | Lowering_refused r -> r.what

(* A function [body] over xs, called once, its answer printed. *)
let plant ?(before = "") body =
  before ^ "function f(xs: i64[]): i64 {\n" ^ body ^ "\n}\nfunction main(): void { console.log(f([1, 9, 4])); }\nmain();"

let () =
  check "a carry of a select of 0 and 1 times 10^7: elided"
    (elided (plant "let c: i64 = 0; let t: i64 = 0;\nfor (let i: i64 = 0; i < xs.length; i++) { c = xs[i] > 5 ? 1 : 0; t = t + c * 10000000; }\nreturn t;"))
    "2 elided";
  check "near miss: the carry written from an item: checked"
    (elided (plant "let c: i64 = 0; let t: i64 = 0;\nfor (let i: i64 = 0; i < xs.length; i++) { c = xs[i]; t = t + c * 10000000; }\nreturn t;"))
    "1 elided";
  check "near miss: the carry stepped by +=: checked"
    (elided (plant "let c: i64 = 0; let t: i64 = 0;\nfor (let i: i64 = 0; i < xs.length; i++) { c += 1; t = t + c * 10000000; }\nreturn t;"))
    "1 elided";
  check "a top-level constant before any code: elided"
    (elided (plant ~before:"const BASE: i64 = 10000000;\n" "let c: i64 = 1; return c * BASE + xs.length;"))
    "1 elided";
  check "a top-level constant after a statement that runs code: elided (a read before its set sees 0)"
    (elided (plant ~before:"console.log(0);\nconst BASE: i64 = 10000000;\n" "let c: i64 = 1; return c * BASE + xs.length;"))
    "1 elided";
  check "near miss: a top-level let a function writes from an item, times 2: checked"
    (elided (plant ~before:"let scale: i64 = 3;\n" "scale = xs[0]; let c: i64 = 2; return c * scale;"))
    "0 elided";
  check "a 0 or 1 times that item: elided (Range_facts gives the item its type's range, which 0..1 times can't leave)"
    (elided (plant ~before:"let scale: i64 = 3;\n" "scale = xs[0]; let c: i64 = 1; return c * scale;"))
    "1 elided";
  check "a local squared just inside 2^53: elided"
    (elided (plant "let k: i64 = 94906265; return k * k + xs.length;"))
    "1 elided";
  check "near miss: a local squared past 2^53: checked"
    (elided (plant "let k: i64 = 134217728; return k * k + xs.length;"))
    "0 elided";
  check "near miss: a parameter is never bounded: checked"
    (elided "function g(c: i64): i64 { return c * 3; }\nfunction main(): void { console.log(g(2)); }\nmain();")
    "0 elided";
  check "an i32 square inside 2^31: elided"
    (elided "function g(): i32 { let a: i32 = 46340; return a * a; }\nfunction main(): void { console.log(g()); }\nmain();")
    "1 elided";
  check "near miss: an i32 square past 2^31: checked"
    (elided "function g(): i32 { let a: i32 = 65536; return a * a; }\nfunction main(): void { console.log(g()); }\nmain();")
    "0 elided";
  Printf.printf "LOWERING FACTS SMALL PRODUCTS: %d of %d cases\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
