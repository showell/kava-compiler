(* Range_facts (wasm/lowering/range_facts.ml): each fact beside its near
   miss, by how many of a plant's traps Range_facts proves can't fire
   (is_safe, the question Lower_traps.is_written asks); then a compiled
   plant's census. The runs at the edges of i64's range (a step of 2, <=
   and >= at the type's ends, a limit the body lowers) are oracles/wasm/extra's
   range-step plants. Its line: `WASM RANGE FACTS: N of N cases`. *)

open Middle
open Wasm_lowering

let failures = ref 0
let checks = ref 0

let check what got expected =
  incr checks;
  if got <> expected then begin
    incr failures;
    Printf.printf "FAIL %s\n  got      %s\n  expected %s\n" what got expected
  end

(* How many of [text]'s traps Range_facts proves, read past the lowering's
   refusals (a function inside a function, an assignment used as a value),
   so its own guards are held even where a refusal stands in front today. *)
let proved text =
  match Kava_program.read ~file:"plant.kava" text with
  | Error (refusal : Refusal.t) -> "kava refused: " ^ refusal.why
  | Ok read ->
      let facts = Program_facts.of_read ~exports:[] read in
      let ranges = Range_facts.of_program facts read.compilers_tree.statements in
      Printf.sprintf "%d proved" (List.length (List.filter (Range_facts.is_safe ranges) read.program_traps))

let census text =
  match Program_module.compiled ~file:"plant.kava" ~exports:[] ~free_body:Listing text with
  | Compiled c -> Printf.sprintf "%d traps, %d checked, %d kept, %d elided" c.census.traps c.census.checked c.census.kept c.census.elided
  | Kava_refused why -> "kava refused: " ^ why
  | Lowering_refused r -> r.what

(* A function f(xs, n, m, k) holding [body], called once. *)
let plant ?(before = "") body =
  before ^ "function f(xs: i64[], n: i64, m: i64, k: i32): i64 {\nlet t: i64 = 0;\n" ^ body
  ^ "\nreturn t;\n}\nfunction main(): void { console.log(f([1, 9, 4], 3, -2, 5)); }\nmain();"

let () =
  check "i < n, i++: proved"
    (proved (plant "for (let i: i64 = 0; i < n; i++) { t = t + xs[0]; }")) "1 proved";
  check "i < n, i = i + 1 last in a while: proved"
    (proved (plant "let i: i64 = 0;\nwhile (i < n) { t = t + xs[0]; i = i + 1; }")) "1 proved";
  check "i < xs.length, i += 1: proved"
    (proved (plant "for (let i: i64 = 0; i < xs.length; i += 1) { t = t + xs[i]; }")) "1 proved";
  check "near miss: a step of 2 (near 2^53 it passes the bound's end)"
    (proved (plant "for (let i: i64 = 0; i < n; i += 2) { t = t + xs[0]; }")) "0 proved";
  check "near miss: i stepped again in the body"
    (proved (plant "for (let i: i64 = 0; i < n; i++) { t = t + xs[0]; i += 1; }")) "0 proved";
  check "near miss: i written in the test"
    (proved (plant "let i: i64 = 0;\nwhile (i < (i = n)) { t = t + xs[0]; i = i + 1; }")) "0 proved";
  check "near miss: a statement after the step in a while"
    (proved (plant "let i: i64 = 0;\nwhile (i < n) { i = i + 1; t = t + xs[0]; }")) "0 proved";
  check "near miss: a do-while (its first trip is untested)"
    (proved (plant "let i: i64 = 0;\ndo { t = t + xs[0]; i = i + 1; } while (i < n);")) "0 proved";
  check "near miss: a step up under i > m"
    (proved (plant "for (let i: i64 = 0; i > m; i++) { t = t + xs[0]; }")) "0 proved";
  check "i <= 100: proved"
    (proved (plant "for (let i: i64 = 0; i <= 100; i++) { t = t + xs[0]; }")) "1 proved";
  check "near miss: i <= n, n unbounded (n may be 2^53 - 1)"
    (proved (plant "for (let i: i64 = 0; i <= n; i++) { t = t + xs[0]; }")) "0 proved";
  check "near miss: i <= 2^53 - 1 exactly"
    (proved (plant "for (let i: i64 = 0; i <= 9007199254740991; i++) { t = t + xs[0]; }")) "0 proved";
  check "i <= 2^53 - 2: proved"
    (proved (plant "for (let i: i64 = 0; i <= 9007199254740990; i++) { t = t + xs[0]; }")) "1 proved";
  check "near miss: an i32 compared as a double"
    (proved (plant "const big: number = 1e300;\nfor (let i: i32 = 0; i < big; i++) { t = t + xs[0]; }")) "0 proved";
  check "an i64 compared as a double: kava refuses it first"
    (proved (plant "for (let i: i64 = 0; i < 2.5; i++) { t = t + xs[0]; }"))
    "kava refused: type: `i < 2.5` compares i64 and number, and an i64 can exceed 2^53, where a number may round it: convert one (`toNumber(i)`)";
  check "a limit the body writes: proved (only its value at the test matters)"
    (proved (plant "let e: i64 = n;\nfor (let i: i64 = 0; i < e; i++) { e = e - 1; t = t + xs[0]; }")) "1 proved";
  check "i-- under i >= 0: proved"
    (proved (plant "for (let i: i64 = n; i >= 0; i--) { t = t + xs[0]; }")) "1 proved";
  check "near miss: i-- under i >= m, m unbounded"
    (proved (plant "for (let i: i64 = n; i >= m; i--) { t = t + xs[0]; }")) "0 proved";
  check "i = i - 1 under i > m: proved"
    (proved (plant "let i: i64 = n;\nwhile (i > m) { t = t + xs[0]; i = i - 1; }")) "1 proved";
  check "near miss: i >= -(2^53 - 1) exactly"
    (proved (plant "for (let i: i64 = n; i >= -9007199254740991; i--) { t = t + xs[0]; }")) "0 proved";
  check "an i32 index under an i32 bound: proved"
    (proved (plant "for (let i: i32 = 0; i < k; i++) { t = t + xs[0]; }")) "1 proved";
  check "near miss: an i32 index under an i64 bound"
    (proved (plant "for (let i: i32 = 0; i < n; i++) { t = t + xs[0]; }")) "0 proved";
  check "near miss: a top-level index (a called function could write it)"
    (proved (plant ~before:"let g: i64 = 0;\n" "g = 0;\nwhile (g < n) { t = t + xs[0]; g = g + 1; }")) "0 proved";
  check "near miss: a function inside writes the index"
    (proved (plant "let i: i64 = 0;\nfunction bump(): void { i += 5; }\nwhile (i < n) { bump(); i = i + 1; }")) "0 proved";
  check "near miss: an arrow inside writes the index"
    (proved (plant "let i: i64 = 0;\nconst bump = (): void => { i = n; };\nwhile (i < n) { bump(); i = i + 1; }")) "0 proved";
  check "a function inside with its own i: the loop's still proved"
    (proved (plant "let i: i64 = 0;\nfunction inner(): i64 { let i: i64 = 3; i += 1; return i; }\nwhile (i < n) { t = t + inner(); i = i + 1; }")) "1 proved";
  check "a remainder by a literal, plus a small literal: proved"
    (proved (plant "t = (n % 7) + 100;")) "1 proved";
  check "near miss: a remainder by a literal, plus an unbounded value"
    (proved (plant "t = (n % 7) + m;")) "0 proved";
  check "any remainder, plus 1: proved (its size is below the divisor's)"
    (proved (plant "t = (n % m) + 1;")) "1 proved";
  check "near miss: a remainder of either sign, plus 2"
    (proved (plant "t = (n % m) + 2;")) "0 proved";
  check "near miss: a divisor of only 0 gives no fact"
    (proved (plant "t = (n % 0) + 1;")) "0 proved";
  check "a remainder of a count, plus 1, and the count's step: proved"
    (proved (plant "let i: i64 = 0;\nwhile (i < n) { const left: i64 = i % n; t = left + 1; i = i + 1; }")) "2 proved";
  check "near miss: a remainder of a count, plus 2 (the step alone proved)"
    (proved (plant "let i: i64 = 0;\nwhile (i < n) { const left: i64 = i % n; t = left + 2; i = i + 1; }")) "1 proved";
  check "squares' scan: left + 1, right++, right - left and i's step proved"
    (proved (plant "let i: i64 = 0;\nwhile (i < n) {\nconst left: i64 = i % n;\nfor (let right: i64 = left + 1; right < n; right++) { t = right - left; }\ni = i + 1; }")) "4 proved";
  check "near miss: left of either sign (right - left could pass 2^53)"
    (proved (plant "let i: i64 = 0;\nwhile (i < n) {\nconst left: i64 = m % n;\nfor (let right: i64 = left + 1; right < n; right++) { t = right - left; }\ni = i + 1; }")) "3 proved";
  check "a length less 1: proved"
    (proved (plant "t = xs.length - 1;")) "1 proved";
  check "near miss: a length plus 1"
    (proved (plant "t = xs.length + 1;")) "0 proved";
  check "a local from 0 only stepped up, less 1: proved"
    (proved (plant "let c: i64 = 0;\nc++;\nt = c - 1;")) "1 proved";
  check "near miss: the local also written from a parameter"
    (proved (plant "let c: i64 = 0;\nc = n;\nc++;\nt = c - 1;")) "0 proved";
  check "near miss: the local also written by a compound of a value"
    (proved (plant "let c: i64 = 0;\nc += n;\nt = c - 1;")) "0 proved";
  check "near miss: two locals written from each other (a cycle has the type's range)"
    (proved (plant "let a: i64 = 0; let b: i64 = 0;\na = b; b = a;\nt = a + n;")) "0 proved";
  check "a conditional of two literals, plus 100: proved"
    (proved (plant "const s: i64 = n > 0 ? 5 : -5;\nt = s + 100;")) "1 proved";
  check "a negated remainder, plus 1: proved"
    (proved (plant "const s: i64 = -(n % 10);\nt = s + 1;")) "1 proved";
  check "near miss: an i32 sum of i32 remainders by a large literal"
    (proved (plant "const a: i32 = k % 2000000000;\nconst b: i32 = a + a;\nt = toI64(b);")) "0 proved";
  check "an i32 sum of i32 remainders by a small literal: proved"
    (proved (plant "const a: i32 = k % 1000;\nconst b: i32 = a + a;\nt = toI64(b);")) "1 proved";
  check "a compiled plant: the step elided, the sum checked"
    (census (plant "for (let i: i64 = 0; i < n; i++) { t = t + xs[0]; }")) "3 traps, 2 checked, 0 kept, 1 elided";
  Printf.printf "WASM RANGE FACTS: %d of %d cases\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
