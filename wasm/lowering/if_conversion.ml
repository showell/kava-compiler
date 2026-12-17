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
   and Lower writes the branch form instead, with the same span.

   One right side of `&&` is no light part but is guarded: `g && a[k]`, a
   a boolean[] local and k an integer local or literal (squares' inner
   test). Its read runs on every path, through Lower_traps.item_read_guarded:
   the item check and-ed with the guard g, so it fires exactly when the
   branch form's would, and the address redirected to 0 when g is false;
   the value is masked by g. The tree's shape bounds its cost, so the plan
   is made from the tree alone (a second lowering of the read would meet its
   trap twice); span_checked exempts exactly the emitter's span from its
   scan, and counts its hot instructions, not its cold trap call, against
   [most_guarded_instructions].

   [planned_step] is the statements' entry: `if (c) x++` (or x--), x an
   integer in a wasm local, written as x + c (x - c) with the step's own
   check, c first. *)

open Ast

type plan =
  | Branch  (* today's form: an if *)
  | Integer_of_test of { negated : bool }  (* `t ? 1 : 0`: the test's i32 itself, its eqz when negated, widened to the kind *)
  | Selected  (* both arms, then the test, then select *)
  | Combined  (* `l && r` or `l || r`: both sides, then i32.and or i32.or *)
  | Guarded_read  (* `l && a[k]`: the guard l kept, a's item read under it (the header), then i32.and *)

let is_scalar (kind : Value_kind.t option) : bool =
  match kind with Some (I64 | F64 | Boolean_i32) -> true | Some (Text_boxed | Array_boxed _ | Object_boxed _) | None -> false

(* Whether every trap kava proved at [position] has its check elided at
   the node's [operator] (true where there is none), so the node writes no
   check. *)
let every_check_elided census (position : Lexer.source_position) operator : bool =
  List.for_all (fun trap -> not (Lower_traps.is_written census trap operator)) (Lower_traps.traps_at census position)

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
  | Unary { operator = Negate; operand; position; _ } -> light operand && every_check_elided census position None
  | Binary { operator; left; right; position; _ } ->
      light left && light right && every_check_elided census position (Some operator)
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

(* Whether [e] is a guarded read's right side: `a[k]`, a a boolean[] local
   (not an inlined constant) and k an integer local or a literal, and the
   read not one Loop_spans proved ([is_proved_read], by its position's
   offset), whose fast copy reads with no check. *)
let is_guardable_read facts ~constant_kind ~is_proved_read (e : expression) : bool =
  match e with
  | Index { receiver = Name (_, Local { binding; _ }, _); key; position; _ } ->
      constant_kind binding = None
      && (match Program_facts.binding_kind facts binding with Some (Array_boxed Kava_types.Boolean) -> true | _ -> false)
      && (match key with
          | Number _ -> true
          | Name (_, Local { binding = k; _ }, _) -> (match constant_kind k with Some kind -> kind = Value_kind.I64 | None -> Program_facts.binding_kind facts k = Some I64)
          | _ -> false)
      && not (is_proved_read position.offset)
  | _ -> false

(* What Lower writes for [e] of [kind], its value's kind there (a
   logical's is a boolean's). *)
let planned (facts : Program_facts.t) census ~constant_kind ~is_proved_read ~(kind : Value_kind.t) (e : expression) =
  match e with
  | Logical ((And | Or), _, right) when is_light facts census ~constant_kind right -> Combined
  | Logical (And, _, right) when is_guardable_read facts ~constant_kind ~is_proved_read right -> Guarded_read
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

(* The most hot instructions one guarded read runs on every path, its
   receiver and key included: measured against squares' two reads
   (study-squares v_bl2safe), each of which writes exactly this many (a
   local array and a local index: 2 + 2 for them, 7 for the guarded check,
   6 for the item's address, 4 for the redirect and the load). *)
let most_guarded_instructions = 21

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

(* Of an item's address: anything is_forbidden refuses but a load (today
   the items' address, read from the array's record). *)
let is_forbidden_in_address (instruction : Wasm_instr.t) : bool =
  match instruction with Load _ -> false | _ -> is_forbidden instruction

(* The verdict on what Lower wrote for the light parts, from the code's
   position [at]; a forbidden instruction there is kava's bug (the header).
   With [guarded], the positions Lower_traps.item_read_guarded reported:
   they must be in order and inside the span (so the exemption covers only
   what the emitter wrote, between the positions it took as it wrote). The
   read's own instructions are exempt from the scan; the item's address in
   it, Lower's, is scanned with only a load allowed; the cold trap call is
   left out of the count. *)
let span_checked ?(guarded : Lower_traps.guarded_read option) ~at (span : Wasm_instr.t array) =
  let length = Array.length span in
  (match guarded with
   | Some g ->
       if not (at <= g.start && g.start <= g.cold_start && g.cold_start <= g.cold_stop && g.cold_stop <= g.address_start
               && g.address_start <= g.address_stop && g.address_stop <= g.stop && g.stop <= at + length)
       then failwith "kava bug: If_conversion: the guarded read's positions are out of order or outside the span"
   | None -> ());
  let forbidden i =
    let p = i + at in
    match guarded with
    | Some g when p >= g.address_start && p < g.address_stop -> is_forbidden_in_address
    | Some g when p >= g.start && p < g.stop -> fun _ -> false
    | _ -> is_forbidden
  in
  Array.iteri
    (fun i instruction ->
      if forbidden i instruction then failwith "kava bug: If_conversion: a light part lowered to an instruction that can trap, call, touch memory or branch")
    span;
  match guarded with
  | None -> if length > most_instructions then Too_costly else Converted
  | Some g -> if length - (g.cold_stop - g.cold_start) > most_guarded_instructions then Too_costly else Converted

(* What Lower writes for an `if` statement: Test_added for `if (c) x++`
   or `if (c) x--` with no else, x an integer binding in a wasm local
   ([is_wasm_local]); Step_branch otherwise. c may be anything: it is
   evaluated once, fully, before x is read, as the branch form evaluates
   it, so the converted form matches the branch form even when c calls,
   traps or has side effects (and nothing c runs can write a wasm local of
   this function). Even a c that could write x (a closure, if one is ever
   accepted) is fine, since x is read after c in both forms. A number's
   step stays a branch (`x + 0` turns -0 into
   0). *)
type step_plan = Step_branch | Test_added

let planned_step facts ~constant_kind ~is_wasm_local (s : statement) =
  match s with
  | If (_, Expression (Update { target = To_name (_, Local { binding; _ }, _); _ }), Empty)
    when constant_kind binding = None
         && Program_facts.binding_kind facts binding = Some I64
         && is_wasm_local binding ->
      Test_added
  | _ -> Step_branch
