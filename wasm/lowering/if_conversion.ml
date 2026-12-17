(* If-conversion: the one home of the decision that a conditional
   (`t ? a : b`) or a logical (`l && r`, `l || r`) is lowered without a
   branch. V8 keeps a wasm `if` as a branch, which a data-dependent test
   mispredicts; a select or an i32.and it compiles to a cmov or plain bits.
   The races' studies (fib's carry, nibble's step) measured the gain; they
   also found that converting heavier code loses, so only light parts
   convert.

   [planned] reads the tree and says what Lower writes. The parts it
   converts (a conditional's arms, a logical's right side) are light: made
   only of literals, scalar locals and an inlined copy's scalar constants,
   combined by `!` of a boolean or an integer, unary `-` and `+`,
   `+ - *` and the comparisons of numbers, integers and booleans, where no
   trap's check is written (Lower_traps.is_written, which the range of a
   small product, say, makes false). So running a light part on a path the
   branch would have skipped prints nothing, stores nothing, calls nothing
   and can't trap. The test, or a logical's left side, runs once, first,
   as before; each part is still lowered once, in source order, so the
   trap census and its order don't change.

   [span_checked] then reads what Lower wrote for the light parts: any
   instruction that could trap, call, touch memory or branch there is
   kava's bug, stopped loudly (the tree's rule and the lowering disagree);
   past [most_instructions] the parts are too costly to run on every path,
   and Lower writes the branch form instead, with the same span. *)

open Ast

type plan =
  | Branch  (* today's form: an if *)
  | Integer_of_test of { negated : bool }  (* `t ? 1 : 0`: the test's i32 itself, its eqz when negated, widened to the kind *)
  | Selected  (* both arms, then the test, then select *)
  | Combined  (* `l && r` or `l || r`: both sides, then i32.and or i32.or *)

let is_scalar (kind : Value_kind.t option) : bool =
  match kind with Some (I64 | F64 | Boolean_i32) -> true | Some (Text_boxed | Array_boxed _ | Object_boxed _) | None -> false

(* Whether every trap kava proved at [position] has its check elided at
   the node's [operator] (true where there is none), so the node writes no
   check. *)
let every_check_elided (facts : Program_facts.t) census (position : Lexer.source_position) operator : bool =
  List.for_all (fun trap -> not (Lower_traps.is_written facts.small_products trap operator)) (Lower_traps.traps_at census position)

(* Whether [e] is light (the header). [constant_kind] is an inlined copy's
   parameter's kind when Lower reads it as its call's literal. *)
let rec is_light facts census ~constant_kind (e : expression) : bool =
  let light = is_light facts census ~constant_kind in
  match e with
  | Number _ | Boolean _ -> true
  | Name (("NaN" | "Infinity"), Global _, _) -> true
  | Name (_, Local { binding; _ }, _) -> (
      match constant_kind binding with
      | Some kind -> is_scalar (Some kind)
      | None -> is_scalar (Program_facts.binding_kind facts binding))
  (* A number's truth takes a local and five instructions (Lower.truth),
     always past the budget, so only a boolean's and an integer's. *)
  | Unary { operator = Not; operand; _ } ->
      light operand && (match operand with Boolean _ -> true | _ -> (match Node_kinds.natural facts operand with Some (Boolean_i32 | I64) -> true | _ -> false))
  | Unary { operator = Plus; operand; _ } -> light operand
  | Unary { operator = Negate; operand; position; _ } -> light operand && every_check_elided facts census position None
  | Binary { operator; left; right; position; _ } ->
      light left && light right && every_check_elided facts census position (Some operator)
      && (if Node_kinds.is_comparison operator then
            (match Node_kinds.compared facts left right with Compared kind -> is_scalar (Some kind) | Never_equal -> false)
          else
            match operator with
            | Add | Subtract | Multiply -> (match Node_kinds.natural facts e with Some (I64 | F64) | None -> true | Some _ -> false)
            | _ -> false)
  | _ -> false

(* Whether [e] is the literal [n] of [kind]'s own sort: a number for an
   integer or a number, a boolean for a boolean, so the test's 0 or 1 is
   the value Lower would have written (never a name, never a mixed one). *)
let is_literal (kind : Value_kind.t) n (e : expression) : bool =
  match kind, e with
  | (I64 | F64), Number (f, _) -> f = Float.of_int n
  | Boolean_i32, Boolean b -> b = (n = 1)
  | _ -> false

(* What Lower writes for [e] of [kind], its value's kind there (a
   logical's is a boolean's). *)
let planned (facts : Program_facts.t) census ~constant_kind ~(kind : Value_kind.t) (e : expression) =
  match e with
  | Logical ((And | Or), _, right) when is_light facts census ~constant_kind right -> Combined
  | Conditional (_, yes, no) when is_scalar (Some kind) ->
      if is_literal kind 1 yes && is_literal kind 0 no then Integer_of_test { negated = false }
      else if is_literal kind 0 yes && is_literal kind 1 no then Integer_of_test { negated = true }
      else if is_light facts census ~constant_kind yes && is_light facts census ~constant_kind no then Selected
      else Branch
  | _ -> Branch

(* The most instructions the light parts of one converted expression may
   run on every path: measured against fib's carry (two literals, 2) and
   nibble's `run === 0` (3), with room for one more operation each. *)
let most_instructions = 6

type span_verdict = Converted | Too_costly

let is_forbidden (instruction : Wasm_instr.t) : bool =
  match instruction with
  | Unreachable | Block _ | Loop _ | If _ | Else | End | Br _ | Br_if _ | Br_table _ | Return | Call _ | Call_indirect _
  | Global_set _ | Load _ | Store _ | Memory_size | Memory_grow | Memory_copy ->
      true
  | Numeric
      ( I32_div_s | I32_div_u | I32_rem_s | I32_rem_u | I64_div_s | I64_div_u | I64_rem_s | I64_rem_u
      | I32_trunc_f64_s | I32_trunc_f64_u | I64_trunc_f64_s | I64_trunc_f64_u ) ->
      true
  | _ -> false

(* The verdict on what Lower wrote for the light parts; a forbidden
   instruction there is kava's bug (the header). *)
let span_checked (span : Wasm_instr.t array) =
  if Array.exists is_forbidden span then failwith "kava bug: If_conversion: a light part lowered to an instruction that can trap, call, touch memory or branch";
  if Array.length span > most_instructions then Too_costly else Converted
