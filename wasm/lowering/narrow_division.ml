(* Kava's integer divisions narrowed to wasm's i32 divisions wherever they
   give the same answers and the same traps (W10): divTrunc, divFloor and
   `%` (and `%=`), the one home of that rule. Lower_traps records each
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

   An I64 division has no proof its operands fit, so it is guarded at run
   time: when both operands lie in [-2^30, 2^30) it takes the i32 path, else
   the i64 one. The bound is 31 bits, not i32's 32, on purpose: an i64's
   -2^31 / -1 is 2^31, a legal i64 answer, which i32.div_s would trap on, and
   a 31-bit bound leaves no operand at -2^31, so the i32 path can't trap and
   needs no test of its own. The test is one sum each, an or and one unsigned
   compare: x + 2^30 is in [0, 2^31) exactly when x is in [-2^30, 2^30) (no
   operand is near i64's ends, so the sum doesn't wrap, and a negative one is
   past 2^31 unsigned), and the or of two values in [0, 2^31) is below 2^31
   exactly when both are. [is_i64_guarded] is the guard's one switch: off,
   an I64 division is today's i64 code alone.

   A zero divisor traps first in each, as before. A divFloor takes 1 from
   the truncated quotient when the division wasn't exact and its operands'
   signs differ: the remainder is not 0 and (remainder xor b) is negative,
   the remainder taking a's sign. An integer has no -0, and neither i32
   nor i64 has one, so `divTrunc(-1, 2)` is 0. *)

type operation =
  | Quotient of { floored : bool; overflow : string }  (* divTrunc or divFloor, with the division's overflow message *)
  | Remainder

(* The I64 guard's switch: the races decide whether it stays. *)
let is_i64_guarded : bool = true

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
   [integer_type], checked: left as an i64. *)
let divided w operation (integer_type : Kava_integers.integer_type) ~zero =
  let b = w.temporary Value_type.I64 and a = w.temporary Value_type.I64 in
  local_set w b;
  local_set w a;
  local_get w b;
  numeric w Numeric_op.I64_eqz;
  w.trapped_when zero;
  match integer_type with
  | I32 ->
      (match operation with
       | Quotient { overflow; _ } ->
           local_get w a; add w (Wasm_instr.I64_const (-2147483648L)); numeric w Numeric_op.I64_eq;
           local_get w b; add w (Wasm_instr.I64_const (-1L)); numeric w Numeric_op.I64_eq;
           numeric w Numeric_op.I32_and;
           w.trapped_when overflow
       | Remainder -> ());
      narrow w operation ~a ~b
  | I64 when is_i64_guarded ->
      local_get w a; add w (Wasm_instr.I64_const 0x4000_0000L); numeric w Numeric_op.I64_add;
      local_get w b; add w (Wasm_instr.I64_const 0x4000_0000L); numeric w Numeric_op.I64_add;
      numeric w Numeric_op.I64_or;
      add w (Wasm_instr.I64_const 0x8000_0000L);
      numeric w Numeric_op.I64_lt_u;
      let label = Code.if_ w.code (Block_type.Value Value_type.I64) in
      narrow w operation ~a ~b;
      Code.else_ w.code label;
      wide w operation ~a ~b;
      Code.end_ w.code label
  | I64 -> wide w operation ~a ~b
