(* Kava's integer divisions, divTrunc, divFloor and `%` (and `%=`), with
   their traps (W10): an i32's divided as wasm i32s, which give the same
   answers and the same traps, and an i64's as i64s; the one home of that
   rule. Lower_traps records each
   division's trap and finds its messages, then calls [divided] here.

   Integers are i64 at run time, and a 32-bit divide is cheaper than a
   64-bit one on x86 (the races run node --no-liftoff, so the code is V8's
   TurboFan's, which emits one idiv per wasm division). The one fact used is
   the trap's integer type: an I32 division's operands are proved by kava's
   type to fit in i32.

   An I32 quotient. wasm's i32.div_s traps by itself on -2^31 / -1, whose
   answer 2^31 leaves i32's range, so that one case is tested before the
   divide and takes kava's overflow trap with its message; i32.rem_s gives
   0 for -2^31 % -1 and can't trap, which is kava's answer, so a remainder
   has no such test.

   An I64 division divides as i64s. W10 first guarded it at run time,
   taking the i32 path when both operands lay in [-2^30, 2^30); on the prod
   box (2026-12-17, the q201 measurement) plain i64 division made nibble 14%
   faster than the guard, and the focused division race moved inside its
   spread, so the guard is gone. The prod box divides i64s fast enough that
   the guard's test and branch cost more than they save.

   Which tests a division writes is one decision, [planned], from its
   divisor's range (Range_facts.divisor_range; a whole literal's today):
   the zero test only when the divisor may be 0, and an I32 quotient's
   overflow test only when it may be -1. A division with neither test
   can't trap, and Lower_traps records it Elided; [divided] writes what
   the plan says and never decides again.

   A zero divisor traps first in each, as before. A divFloor takes 1 from
   the truncated quotient when the division wasn't exact and its operands'
   signs differ: the remainder is not 0 and (remainder xor b) is negative,
   the remainder taking a's sign. An integer has no -0, and neither i32
   nor i64 has one, so `divTrunc(-1, 2)` is 0. *)

type operation =
  | Quotient of { floored : bool; overflow : string }  (* divTrunc or divFloor, with the division's overflow message *)
  | Remainder

(* The tests a division writes (the header's decision). *)
type plan = { zero_tested : bool; overflow_tested : bool }

(* The plan of a division of [integer_type] by a divisor of range
   [divisor] (None: any value of its type). *)
let planned (integer_type : Kava_integers.integer_type) operation ~(divisor : Range_facts.range option) : plan =
  let holds n : bool = match divisor with Some r -> r.low <= n && n <= r.high | None -> true in
  let overflow_tested : bool = match integer_type, operation with I32, Quotient _ -> holds (-1) | _ -> false in
  { zero_tested = holds 0; overflow_tested }

(* What a division needs of the function it is written into. *)
type writer = {
  code : Code.t;
  temporary : Value_type.t -> int;  (* a fresh local *)
  trapped_when : string -> unit;  (* under the i32 on the stack: when true, the trap with this message *)
}

let add w instruction = Code.add w.code instruction
let numeric w op = add w (Wasm_instr.Numeric op)
let local_get w n = add w (Wasm_instr.Local_get (Local_index.of_int n))
let local_set w n = add w (Wasm_instr.Local_set (Local_index.of_int n))
let local_tee w n = add w (Wasm_instr.Local_tee (Local_index.of_int n))
let i32_const w n = add w (Wasm_instr.I32_const (Wasm_i32.of_int32 n))

(* The i32 path: the i64 locals [a] and [b], each known to fit in i32 and
   never -2^31 / -1 for a quotient, divided as i32s; left as an i64. *)
let narrow w operation ~a ~b =
  (match operation with
   | Remainder | Quotient { floored = false; _ } ->
       local_get w a; numeric w Numeric_op.I32_wrap_i64;
       local_get w b; numeric w Numeric_op.I32_wrap_i64;
       numeric w (if operation = Remainder then Numeric_op.I32_rem_s else Numeric_op.I32_div_s)
   | Quotient { floored = true; _ } ->
       let a32 = w.temporary Value_type.I32 and b32 = w.temporary Value_type.I32 and r = w.temporary Value_type.I32 in
       local_get w a; numeric w Numeric_op.I32_wrap_i64; local_tee w a32;
       local_get w b; numeric w Numeric_op.I32_wrap_i64; local_tee w b32;
       numeric w Numeric_op.I32_div_s;
       local_get w a32; local_get w b32; numeric w Numeric_op.I32_rem_s;
       local_tee w r;
       i32_const w 0l; numeric w Numeric_op.I32_ne;
       local_get w r; local_get w b32; numeric w Numeric_op.I32_xor;
       i32_const w 0l; numeric w Numeric_op.I32_lt_s;
       numeric w Numeric_op.I32_and;
       numeric w Numeric_op.I32_sub);
  numeric w Numeric_op.I64_extend_i32_s

(* The i64 path: the i64 locals [a] and [b] divided as i64s. i64.div_s
   can't trap here: its one trap, -2^63 / -1, needs an operand kava's
   range (at most 2^53 - 1 in size) never holds. *)
let wide w operation ~a ~b =
  local_get w a; local_get w b;
  match operation with
  | Remainder -> numeric w Numeric_op.I64_rem_s
  | Quotient { floored = false; _ } -> numeric w Numeric_op.I64_div_s
  | Quotient { floored = true; _ } ->
      numeric w Numeric_op.I64_div_s;
      let r = w.temporary Value_type.I64 in
      local_get w a; local_get w b; numeric w Numeric_op.I64_rem_s;
      local_tee w r;
      add w (Wasm_instr.I64_const 0L); numeric w Numeric_op.I64_ne;
      local_get w r; local_get w b; numeric w Numeric_op.I64_xor;
      add w (Wasm_instr.I64_const 0L); numeric w Numeric_op.I64_lt_s;
      numeric w Numeric_op.I32_and;
      numeric w Numeric_op.I64_extend_i32_u;
      numeric w Numeric_op.I64_sub

(* The division of the two i64s on the stack (a under b), of
   [integer_type], with the tests [plan] names: left as an i64. *)
let divided w operation (integer_type : Kava_integers.integer_type) (plan : plan) ~zero =
  let b = w.temporary Value_type.I64 and a = w.temporary Value_type.I64 in
  local_set w b;
  local_set w a;
  if plan.zero_tested then begin
    local_get w b;
    numeric w Numeric_op.I64_eqz;
    w.trapped_when zero
  end;
  match integer_type with
  | I32 ->
      (match operation with
       | Quotient { overflow; _ } when plan.overflow_tested ->
           local_get w a; add w (Wasm_instr.I64_const (-2147483648L)); numeric w Numeric_op.I64_eq;
           local_get w b; add w (Wasm_instr.I64_const (-1L)); numeric w Numeric_op.I64_eq;
           numeric w Numeric_op.I32_and;
           w.trapped_when overflow
       | Quotient _ | Remainder -> ());
      narrow w operation ~a ~b
  | I64 -> wide w operation ~a ~b
