(* Wrapped_remainders (wasm/lowering/wrapped_remainders.ml): which `i % n`
   a loop keeps as a wrapping counter, each rule beside its near miss, by
   the places of a plant's kept remainders; then what a compiled plant
   writes (the loop's `%` gone, the entry's one remainder) and its census.
   The runs (every start, sign and size of n, a zero n reached after a
   `continue`, a while's `continue` skipping the step, inlined copies, a
   proved loop's two copies) are oracles/wasm/extra's wrapped-remainders
   plants. Its line: `WASM WRAPPED REMAINDERS: N of N cases`. *)

open Middle
open Wasm_backend
open Wasm_lowering
open Lowering_facts

let failures = ref 0
let checks = ref 0

let check what got expected =
  incr checks;
  if got <> expected then begin
    incr failures;
    Printf.printf "FAIL %s\n  got      %s\n  expected %s\n" what got expected
  end

(* The kept remainders of [text], each by its place (line:column; the
   plant's body starts on line 3), or "none"; read past the lowering's
   refusals (a function inside a function), so the module's own rules are
   held where a refusal stands in front today. *)
let kept text =
  match Kava_program.read ~file:"plant.kava" text with
  | Error (refusal : Refusal.t) -> "kava refused: " ^ refusal.why
  | Ok read ->
      let facts = Program_facts.of_read ~exports:[] ~keep:[] read in
      let statements = read.compilers_tree.statements in
      let arrays = Constant_arrays.of_program facts (Call_graph.of_program facts read.compilers_tree) statements in
      let ranges = Range_facts.of_program facts ~arrays statements in
      let t = Wrapped_remainders.of_program facts ranges statements in
      let found = ref [] in
      Tree_nodes.iter
        (function
          | Tree_nodes.An_expression (Ast.Binary { operator = Ast.Remainder; position; _ } as e) when Wrapped_remainders.kept t e <> None ->
              found := Printf.sprintf "%d:%d" position.line position.column :: !found
          | _ -> ())
        statements;
      match List.rev !found with [] -> "none" | places -> String.concat ", " places

let count instructions wanted = Array.fold_left (fun n i -> if i = wanted then n + 1 else n) 0 instructions

(* A compiled plant's remainders, by kind, over every function. *)
let remainders text =
  match Program_module.compiled ~file:"plant.kava" ~exports:[] ~keep:[] ~free_body:Listing text with
  | Compiled c ->
      let all = Array.concat (List.map (fun (code : Wasm_module.code) -> code.body) c.wasm.codes) in
      Printf.sprintf "i64 rem %d, i32 rem %d" (count all (Wasm_instr.Numeric I64_rem_s)) (count all (Wasm_instr.Numeric I32_rem_s))
  | Kava_refused why -> "kava refused: " ^ why
  | Lowering_refused r -> r.what

let census text =
  match Program_module.compiled ~file:"plant.kava" ~exports:[] ~keep:[] ~free_body:Listing text with
  | Compiled c -> Printf.sprintf "%d traps, %d checked, %d kept, %d elided" c.census.traps c.census.checked c.census.kept c.census.elided
  | Kava_refused why -> "kava refused: " ^ why
  | Lowering_refused r -> r.what

(* A function f(xs, n, m, k) holding [body], called once. *)
let plant ?(before = "") body =
  before ^ "function f(xs: i64[], n: i64, m: i64, k: i32): i64 {\nlet t: i64 = 0;\n" ^ body
  ^ "\nreturn t;\n}\nfunction main(): void { console.log(f([1, 9, 4], 3, -2, 5)); }\nmain();"

let () =
  check "i from 0 up by one, % n: kept" (kept (plant "for (let i: i64 = 0; i < 10; i++) { t = t + i % n; }")) "3:47";
  check "near miss: a literal divisor (V8 multiplies)" (kept (plant "for (let i: i64 = 0; i < 10; i++) { t = t + i % 7; }")) "none";
  check "near miss: a step down" (kept (plant "for (let i: i64 = 10; i > 0; i--) { t = t + i % n; }")) "none";
  check "i from 5: kept" (kept (plant "for (let i: i64 = 5; i < 10; i++) { t = t + i % n; }")) "3:47";
  check "near miss: i from -3 (its range below 0)" (kept (plant "for (let i: i64 = -3; i < 10; i++) { t = t + i % n; }")) "none";
  check "i from an array's length, unknown but at least 0: kept" (kept (plant "for (let i: i64 = xs.length; i < 10; i++) { t = t + i % n; }")) "3:55";
  check "near miss: i from a parameter (any i64)" (kept (plant "let i: i64 = m;\nwhile (i < 10) { t = t + i % n; i = i + 1; }")) "none";
  check "a while whose last statement steps i: kept" (kept (plant "let i: i64 = 0;\nwhile (i < 10) { t = t + i % n; i = i + 1; }")) "4:28";
  check "near miss: a while that steps i first" (kept (plant "let i: i64 = 0;\nwhile (i < 10) { i = i + 1; t = t + i % n; }")) "none";
  check "near miss: an i32 index and divisor" (kept (plant "let s: i32 = 0;\nfor (let j: i32 = 0; j < k; j++) { s = s + j % k; }")) "none";
  check "near miss: a number's index (no range)" (kept (plant "let y: number = 3;\nfor (let x: number = 0; x < 10; x++) { if (x % y === 1) t = t + 1; }")) "none";
  check "near miss: the loop writes n" (kept (plant "let d: i64 = n;\nfor (let i: i64 = 0; i < 10; i++) { t = t + i % d; d = d + 1; }")) "none";
  check "n written before the loop: kept" (kept (plant "let d: i64 = n;\nd = d + 1;\nfor (let i: i64 = 0; i < 10; i++) { t = t + i % d; }")) "5:47";
  check "near miss: a closure writes i from outside the loop"
    (kept (plant "let i: i64 = 0;\nconst g = (): void => { i = 2; };\ng();\nfor (i = 0; i < 10; i++) { t = t + i % n; }")) "none";
  check "a closure that writes another local: kept"
    (kept (plant "let i: i64 = 0;\nlet c: i64 = 0;\nconst g = (): void => { c = 2; };\ng();\nfor (i = 0; i < 10; i++) { t = t + i % n; }")) "7:38";
  check "near miss: a closure writes n" (kept (plant "let d: i64 = n;\nconst g = (): void => { d = 2; };\ng();\nfor (let i: i64 = 0; i < 10; i++) { t = t + i % d; }")) "none";
  check "near miss: the % inside a function the loop declares"
    (kept (plant "for (let i: i64 = 0; i < 10; i++) { const g = (): i64 => i % n; t = t + g(); }")) "none";
  check "near miss: a top-level divisor" (kept (plant ~before:"let top: i64 = 3;\n" "for (let i: i64 = 0; i < 10; i++) { t = t + i % top; }")) "none";
  check "near miss: i % i" (kept (plant "for (let i: i64 = 0; i < 10; i++) { t = t + i % i; }")) "none";
  check "two remainders by one n in one loop: both kept, one counter"
    (kept (plant "for (let i: i64 = 0; i < 10; i++) { t = t + i % n + i % n; }")) "3:47, 3:55";
  check "a compiled kept %: no i32 path; the i64 remainders the runtime's one and the entry's"
    (remainders (plant "for (let i: i64 = 0; i < 10; i++) { t = t + i % n; }")) "i64 rem 2, i32 rem 0";
  check "near miss compiled: a step down keeps the guarded remainder"
    (remainders (plant "for (let i: i64 = 10; i > 0; i--) { t = t + i % n; }")) "i64 rem 2, i32 rem 1";
  check "a kept %'s census: its zero test checked, as the division's"
    (census (plant "for (let i: i64 = 0; i < 10; i++) { t = t + i % n; }"))
    (census (plant "for (let i: i64 = 10; i > 0; i--) { t = t + i % n; }"));
  check "test_programs/wasm/plants/wrapped-remainders.kava keeps all nine (the walk's order)"
    (kept (In_channel.with_open_bin "../test_programs/wasm/plants/wrapped-remainders.kava" In_channel.input_all)) "59:66, 51:53, 42:24, 37:11, 30:59, 20:51, 20:59, 14:54, 12:54";
  check "test_programs/wasm/plants/wrapped-remainders-exits.kava keeps every one by n, none by a literal (the walk's order)"
    (kept (In_channel.with_open_bin "../test_programs/wasm/plants/wrapped-remainders-exits.kava" In_channel.input_all)) "44:15, 51:22, 37:20, 30:19, 29:15, 26:20, 14:18";
  Printf.printf "WASM WRAPPED REMAINDERS: %d of %d cases\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
