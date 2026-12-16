(* Narrow_division (wasm/lowering/narrow_division.ml, W10): each division's
   instructions, written into a bare builder, held to the rule: an I32
   division divides as i32s alone, its quotient's -2^31 / -1 tested before
   the divide, a remainder with no such test; an I64 division guarded, its
   i32 path beside its i64 one; the zero test first in each. Then the trap
   census of divisions the inliner copies. Its line:
   `WASM NARROW DIVISION: N of N cases`. *)

open Wasm_backend
open Wasm_lowering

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
let written operation integer_type =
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
  Narrow_division.divided writer operation integer_type ~zero:"zero";
  (Array.to_list (Code.instructions code), List.rev !messages)

let count instructions wanted = List.length (List.filter (fun i -> i = wanted) instructions)

(* Where [wanted] first is, or -1. *)
let first instructions wanted =
  let rec at i = function [] -> -1 | x :: rest -> if x = wanted then i else at (i + 1) rest in
  at 0 instructions

let numeric op = Wasm_instr.Numeric op

(* The divisions' counts: i32.div_s, i32.rem_s, i64.div_s, i64.rem_s, and
   the guard's if. *)
let shape (instructions, messages) =
  Printf.sprintf "i32 div %d, i32 rem %d, i64 div %d, i64 rem %d, guard %d; traps %s"
    (count instructions (numeric I32_div_s)) (count instructions (numeric I32_rem_s))
    (count instructions (numeric I64_div_s)) (count instructions (numeric I64_rem_s))
    (count instructions (Wasm_instr.If (Block_type.Value Value_type.I64)))
    (String.concat "," messages)

let quotient floored : Narrow_division.operation = Quotient { floored; overflow = "overflow" }

let census text =
  match Program_module.compiled ~file:"plant.kava" ~exports:[] ~free_body:Listing text with
  | Compiled c -> Printf.sprintf "%d traps, %d checked, %d kept" c.census.traps c.census.checked c.census.kept
  | Kava_refused why -> "kava refused: " ^ why
  | Lowering_refused r -> r.what

let () =
  check "an i32's divTrunc: i32s alone, zero then overflow" (shape (written (quotient false) I32)) "i32 div 1, i32 rem 0, i64 div 0, i64 rem 0, guard 0; traps zero,overflow";
  check "an i32's divFloor: i32s alone, zero then overflow" (shape (written (quotient true) I32)) "i32 div 1, i32 rem 1, i64 div 0, i64 rem 0, guard 0; traps zero,overflow";
  check "an i32's %: i32s alone, no overflow test (-2^31 % -1 is 0)" (shape (written Remainder I32)) "i32 div 0, i32 rem 1, i64 div 0, i64 rem 0, guard 0; traps zero";
  check "an i64's divTrunc: guarded, both paths" (shape (written (quotient false) I64)) "i32 div 1, i32 rem 0, i64 div 1, i64 rem 0, guard 1; traps zero";
  check "an i64's divFloor: guarded, both paths" (shape (written (quotient true) I64)) "i32 div 1, i32 rem 1, i64 div 1, i64 rem 1, guard 1; traps zero";
  check "an i64's %: guarded, both paths" (shape (written Remainder I64)) "i32 div 0, i32 rem 1, i64 div 0, i64 rem 1, guard 1; traps zero";
  check "the guard is on" (string_of_bool Narrow_division.is_i64_guarded) "true";
  (* The order: the zero test before any divide, an i32's overflow test
     before its divide, and the guard's 31-bit bound. *)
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
    (string_of_bool (first instructions Wasm_instr.Unreachable < first instructions (Wasm_instr.If (Block_type.Value Value_type.I64)))) "true";
  (* The census of divisions the inliner copies: one trap each, checked once. *)
  check "an i32's divisions copied twice: one trap each, checked once"
    (census "function q(a: i32, b: i32): i32 { return divFloor(a, b) + a % b; }\nfunction main(): void { console.log(q(9, 2), q(-9, 2)); }\nmain();")
    "3 traps, 3 checked, 0 kept";
  check "an i64's divisions copied twice: one trap each, checked once"
    (census "function q(a: i64, b: i64): i64 { return divTrunc(a, b) + a % b; }\nfunction main(): void { console.log(q(9, 2), q(-9, 2)); }\nmain();")
    "3 traps, 3 checked, 0 kept";
  Printf.printf "WASM NARROW DIVISION: %d of %d cases\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
