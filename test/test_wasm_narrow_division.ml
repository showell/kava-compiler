(* Narrow_division (wasm/lowering/narrow_division.ml, W10): each division's
   instructions, written into a bare builder, held to the rule: an I32
   division divides as i32s alone, its quotient's -2^31 / -1 tested before
   the divide, a remainder with no such test; an I64 division by a
   divisor the wasm doesn't carry as a constant guarded at run time, its
   i32 path beside its i64 one, and by a literal, an unrolled item or an
   inlined constant parameter as i64s alone; the zero test first in each. Then the trap
   census of divisions the inliner copies. Its line:
   `WASM NARROW DIVISION: N of N cases`. *)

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

(* The instructions [operation] of [integer_type] writes, and the messages
   of its traps in the order they are tested. A trap is written as an if
   holding unreachable. *)
let written ?divisor ?(constant_divisor = false) operation integer_type =
  let code = Code.create () in
  let locals = ref 0 in
  let messages = ref [] in
  let trapped_when message =
    messages := message :: !messages;
    let label = Code.if_ code Block_type.Empty in
    Code.add code Wasm_instr.Unreachable;
    Code.end_ code label
  in
  let writer : Narrow_division.writer = { code; temporary = (fun _ -> incr locals; !locals); trapped_when } in
  Narrow_division.divided writer operation integer_type (Narrow_division.planned integer_type operation ~divisor ~constant_divisor) ~zero:"zero";
  (Array.to_list (Code.instructions code), List.rev !messages)

let count instructions wanted = List.length (List.filter (fun i -> i = wanted) instructions)

(* Where [wanted] first is, or -1. *)
let first instructions wanted =
  let rec at i = function [] -> -1 | x :: rest -> if x = wanted then i else at (i + 1) rest in
  at 0 instructions

let numeric op = Wasm_instr.Numeric op

(* The divisions' counts: i32.div_s, i32.rem_s, i64.div_s, i64.rem_s, and
   the ifs with an i64 value, the shape of W10's run-time guard. *)
let shape (instructions, messages) =
  Printf.sprintf "i32 div %d, i32 rem %d, i64 div %d, i64 rem %d, i64 if %d; traps %s"
    (count instructions (numeric I32_div_s)) (count instructions (numeric I32_rem_s))
    (count instructions (numeric I64_div_s)) (count instructions (numeric I64_rem_s))
    (count instructions (Wasm_instr.If (Block_type.Value Value_type.I64)))
    (String.concat "," messages)

let quotient floored : Narrow_division.operation = Quotient { floored; overflow = "overflow" }

(* A plan as text: which tests it writes. *)
let plan_text (plan : Narrow_division.plan) = Printf.sprintf "zero %b, overflow %b" plan.zero_tested plan.overflow_tested

let only n : Range_facts.range = { low = n; high = n }

(* The run-time guards (ifs with an i64 value) in [text]'s compiled
   module, every function's. *)
let guards text =
  match Program_module.compiled ~file:"plant.kava" ~exports:[] ~keep:[] ~free_body:Listing text with
  | Compiled c ->
      string_of_int
        (List.fold_left (fun n (code : Wasm_module.code) -> n + count (Array.to_list code.body) (Wasm_instr.If (Block_type.Value Value_type.I64))) 0 c.wasm.codes)
  | Kava_refused why -> "kava refused: " ^ why
  | Lowering_refused r -> r.what

let census text =
  match Program_module.compiled ~file:"plant.kava" ~exports:[] ~keep:[] ~free_body:Listing text with
  | Compiled c -> Printf.sprintf "%d traps, %d checked, %d kept, %d elided" c.census.traps c.census.checked c.census.kept c.census.elided
  | Kava_refused why -> "kava refused: " ^ why
  | Lowering_refused r -> r.what

let () =
  check "an i32's divTrunc: i32s alone, zero then overflow" (shape (written (quotient false) I32)) "i32 div 1, i32 rem 0, i64 div 0, i64 rem 0, i64 if 0; traps zero,overflow";
  check "an i32's divFloor: i32s alone, zero then overflow" (shape (written (quotient true) I32)) "i32 div 1, i32 rem 1, i64 div 0, i64 rem 0, i64 if 0; traps zero,overflow";
  check "an i32's %: i32s alone, no overflow test (-2^31 % -1 is 0)" (shape (written Remainder I32)) "i32 div 0, i32 rem 1, i64 div 0, i64 rem 0, i64 if 0; traps zero";
  check "an i64's divTrunc by a variable: guarded, both paths" (shape (written (quotient false) I64)) "i32 div 1, i32 rem 0, i64 div 1, i64 rem 0, i64 if 1; traps zero";
  check "an i64's divFloor by a variable: guarded, both paths" (shape (written (quotient true) I64)) "i32 div 1, i32 rem 1, i64 div 1, i64 rem 1, i64 if 1; traps zero";
  check "an i64's % by a variable: guarded, both paths" (shape (written Remainder I64)) "i32 div 0, i32 rem 1, i64 div 0, i64 rem 1, i64 if 1; traps zero";
  check "near miss: an i64's divTrunc by a literal 7: i64s alone, no guard, no test" (shape (written ~divisor:(only 7) (quotient false) I64)) "i32 div 0, i32 rem 0, i64 div 1, i64 rem 0, i64 if 0; traps ";
  check "near miss: an i64's divTrunc by a literal 0: i64s alone, its zero test" (shape (written ~divisor:(only 0) (quotient false) I64)) "i32 div 0, i32 rem 0, i64 div 1, i64 rem 0, i64 if 0; traps zero";
  check "an i64's divisor in a range of two values or more: guarded" (string_of_bool (Narrow_division.planned I64 Remainder ~divisor:(Some { low = 1; high = 2 }) ~constant_divisor:false).i64_guarded) "true";
  check "an i64's % by a name the wasm carries as a constant (an unrolled item): no guard, its zero test kept"
    (shape (written ~constant_divisor:true Remainder I64)) "i32 div 0, i32 rem 0, i64 div 0, i64 rem 1, i64 if 0; traps zero";
  check "the context changes the guard alone, never the tests"
    (plan_text (Narrow_division.planned I64 Remainder ~divisor:None ~constant_divisor:true)) (plan_text (Narrow_division.planned I64 Remainder ~divisor:None ~constant_divisor:false));
  check "an i32's division: never the guard (its i32 path is proved)" (string_of_bool (Narrow_division.planned I32 Remainder ~divisor:None ~constant_divisor:false).i64_guarded) "false";
  (* The order: the zero test before any divide, and an i32's overflow
     test before its divide. *)
  let instructions, _ = written (quotient false) I32 in
  let unreachable = first instructions Wasm_instr.Unreachable and divide = first instructions (numeric I32_div_s) in
  check "an i32's two tests come before its divide"
    (string_of_bool (unreachable >= 0 && divide > unreachable && count (List.filteri (fun i _ -> i < divide) instructions) Wasm_instr.Unreachable = 2)) "true";
  check "an i32's overflow test names -2^31 and -1"
    (Printf.sprintf "%d %d" (count instructions (Wasm_instr.I64_const (-2147483648L))) (count instructions (Wasm_instr.I64_const (-1L)))) "1 1";
  let instructions, _ = written Remainder I64 in
  check "the i64 guard: each operand biased by 2^30, the or below 2^31"
    (Printf.sprintf "%d %d %d" (count instructions (Wasm_instr.I64_const 0x4000_0000L)) (count instructions (Wasm_instr.I64_const 0x8000_0000L)) (count instructions (numeric I64_lt_u))) "2 1 1";
  check "the i64 zero test comes before the guard"
    (string_of_bool (let unreachable = first instructions Wasm_instr.Unreachable in unreachable >= 0 && unreachable < first instructions (Wasm_instr.If (Block_type.Value Value_type.I64)))) "true";
  (* The census of divisions the inliner copies: one trap each, checked once. *)
  check "an i32's divisions copied twice: one trap each, checked once"
    (census "function q(a: i32, b: i32): i32 { return divFloor(a, b) + a % b; }\nfunction main(): void { console.log(q(9, 2), q(-9, 2)); }\nmain();")
    "3 traps, 3 checked, 0 kept, 0 elided";
  check "an i64's divisions copied twice: one trap each, checked once"
    (census "function q(a: i64, b: i64): i64 { return divTrunc(a, b) + a % b; }\nfunction main(): void { console.log(q(9, 2), q(-9, 2)); }\nmain();")
    "3 traps, 3 checked, 0 kept, 0 elided";
  (* The plan: each test only where its divisor allows it, each beside its near miss. *)
  check "a divisor of any value: both an i32 quotient's tests" (plan_text (Narrow_division.planned I32 (quotient false) ~divisor:None ~constant_divisor:false)) "zero true, overflow true";
  check "a literal 4: no test" (plan_text (Narrow_division.planned I32 (quotient false) ~divisor:(Some (only 4)) ~constant_divisor:false)) "zero false, overflow false";
  check "a literal 0: the zero test" (plan_text (Narrow_division.planned I64 Remainder ~divisor:(Some (only 0)) ~constant_divisor:false)) "zero true, overflow false";
  check "a divisor of -1 alone: an i32 quotient's overflow test, no zero test" (plan_text (Narrow_division.planned I32 (quotient true) ~divisor:(Some (only (-1))) ~constant_divisor:false)) "zero false, overflow true";
  check "a divisor of -1 alone: an i32 remainder has no overflow test" (plan_text (Narrow_division.planned I32 Remainder ~divisor:(Some (only (-1))) ~constant_divisor:false)) "zero false, overflow false";
  check "a divisor of -1 alone: an i64 quotient has no overflow test" (plan_text (Narrow_division.planned I64 (quotient false) ~divisor:(Some (only (-1))) ~constant_divisor:false)) "zero false, overflow false";
  check "an i32's divTrunc by a literal 4: i32s alone, no test" (shape (written ~divisor:(only 4) (quotient false) I32)) "i32 div 1, i32 rem 0, i64 div 0, i64 rem 0, i64 if 0; traps ";
  check "an i64's % by a literal 4: i64s alone, no test" (shape (written ~divisor:(only 4) Remainder I64)) "i32 div 0, i32 rem 0, i64 div 0, i64 rem 1, i64 if 0; traps ";
  (* The census: a nonzero literal divisor's division is Elided, a
     variable's and a literal 0's Checked. *)
  check "a % by a literal 4, divTrunc by 3, divFloor by 2: elided (the two sums checked)"
    (census "function q(a: i64): i64 { return a % 4 + divTrunc(a, 3) + divFloor(a, 2); }\nconsole.log(q(-9));")
    "5 traps, 2 checked, 0 kept, 3 elided";
  check "near miss: a % by a variable, divTrunc by a literal 0: checked (and the sum)"
    (census "function q(a: i64, b: i64): i64 { return a % b + divTrunc(a, 0); }\nconsole.log(q(9, 2));")
    "3 traps, 3 checked, 0 kept, 0 elided";
  check "an i32's divTrunc by a literal 1 (-2^31 / 1 is no overflow) and %= by 5: elided (the sum checked)"
    (census "function q(a: i32): i32 { let x: i32 = a; x %= 5; return divTrunc(a, 1) + x; }\nconsole.log(q(-2147483647));")
    "3 traps, 1 checked, 0 kept, 2 elided";
  check "near miss: an i32's divTrunc by -1 (a negated literal, no fact): checked"
    (census "function q(a: i32): i32 { return divTrunc(a, -1); }\nconsole.log(q(5));")
    "1 traps, 1 checked, 0 kept, 0 elided";
  (* In compiled modules: a divisor in a loop kept as a loop takes the
     guard; an unrolled copy's item (Unrolled_loops) is a constant in each
     copy and takes none; a literal takes none. *)
  check "a for-of kept as a loop (9 items) dividing by its item: guarded"
    (guards "function main(): void { const ds: i64[] = [1, 2, 3, 4, 5, 6, 7, 8, 9]; let t: i64 = 0; for (const d of ds) t = t + divTrunc(100, d); console.log(t); }\nmain();") "1";
  check "the same, 3 items, unrolled: no guard in any copy"
    (guards "function main(): void { const ds: i64[] = [1, 2, 3]; let t: i64 = 0; for (const d of ds) t = t + divTrunc(100, d); console.log(t); }\nmain();") "0";
  check "a divisor in a counted loop: guarded (main itself and its inlined copy in _start)"
    (guards "function main(): void { let t: i64 = 0; for (let d: i64 = 1; d < 9; d++) t = t + 100 % d; console.log(t); }\nmain();") "2";
  check "an inlined constant parameter as the divisor: no guard in the copies (q itself, lowered alone, keeps its 1)"
    (guards "function q(a: i64, b: i64): i64 { return a % b; }\nfunction main(): void { let t: i64 = 0; for (let x: i64 = 1; x < 9; x++) t = t + q(x, 7); console.log(t); }\nmain();") "1";
  check "near miss: the same called with a variable: guarded in q itself, main's copy and _start's"
    (guards "function q(a: i64, b: i64): i64 { return a % b; }\nfunction main(): void { let t: i64 = 0; for (let x: i64 = 1; x < 9; x++) t = t + q(9, x); console.log(t); }\nmain();") "3";
  check "a top-level constant as the divisor (Constant_bindings): no guard"
    (guards "const M: i64 = 7;\nfunction main(): void { let t: i64 = 0; for (let d: i64 = 1; d < 9; d++) t = t + d % M; console.log(t); }\nmain();") "0";
  check "near miss: a top-level let as the divisor: guarded (main and its copy in _start)"
    (guards "let M: i64 = 7;\nfunction main(): void { let t: i64 = 0; for (let d: i64 = 1; d < 9; d++) t = t + d % M; console.log(t); }\nmain();") "2";
  check "a literal divisor: no guard"
    (guards "function main(): void { let t: i64 = 0; for (let d: i64 = 1; d < 9; d++) t = t + d % 7; console.log(t); }\nmain();") "0";
  Printf.printf "WASM NARROW DIVISION: %d of %d cases\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
