(* If-conversion's rule (moved to lowering_facts/ by the x86 design's X0;
   wasm's Converted_spans checks what wasm wrote): the one home of the
   decision that a conditional (`t ? a : b`) or a logical (`l && r`,
   `l || r`) is lowered without a branch. A data-dependent branch
   mispredicts; a select (x86's cmov) or plain bits don't. The races'
   studies (fib's carry, nibble's step) measured the gain on wasm; they
   also found that converting heavier code loses, so only light parts
   convert.

   [planned] reads the tree and says what a lowering writes. The parts it
   converts (a conditional's arms, a logical's right side) are light: made
   only of literals, scalar locals and an inlined copy's scalar constants,
   combined by `!` of a boolean or an integer, unary `-` and `+`,
   `+ - *` and the comparisons of numbers, integers and booleans, where no
   trap's check is written (Trap_census.is_written, which the range of a
   small product, say, makes false). So running a light part on a path the
   branch would have skipped prints nothing, stores nothing, calls nothing
   and can't trap. The test, or a logical's left side, runs once, first,
   as before; each part is still lowered once, in source order, so the
   trap census and its order don't change. A backend checks what it wrote
   for the light parts against this rule (wasm's Converted_spans).

   One right side of `&&` is no light part but is guarded: `g && a[k]`, a
   a boolean[] local and k an integer local or literal (squares' inner
   test). Its read runs on every path, the item check and-ed with the guard
   g, so it fires exactly when the branch form's would, and the address
   redirected to 0 when g is false; the value is masked by g. The tree's
   shape bounds its cost, so the plan is made from the tree alone (a second
   lowering of the read would meet its trap twice).

   [planned_step] is the statements' entry: `if (c) x++` (or x--), x an
   integer in a local of the target's, written as x + c (x - c) with the
   step's own check, c first. *)

open Ast

type plan =
  | Branch  (* today's form: an if *)
  | Integer_of_test of { negated : bool }  (* `t ? 1 : 0`: the test's i32 itself, its eqz when negated, widened to the kind *)
  | Selected  (* both arms, then the test, then select *)
  | Combined  (* `l && r` or `l || r`: both sides, then i32.and or i32.or *)
  | Guarded_read  (* `l && a[k]`: the guard l kept, a's item read under it (the header), then i32.and *)

let is_scalar (kind : Value_kind.t option) : bool =
  match kind with Some (Integer | Number | Boolean) -> true | Some (Text | Array _ | Object _ | Map _ | Set _) | None -> false

(* Whether every trap kava proved at [position] has its check elided at
   the node's [operator] (true where there is none), so the node writes no
   check. *)
let every_check_elided census (position : Lexer.source_position) operator : bool =
  List.for_all (fun trap -> not (Trap_census.is_written census trap operator)) (Trap_census.traps_at census position)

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
      light operand && (match operand with Boolean _ -> true | _ -> (match Node_kinds.natural facts operand with Some (Boolean | Integer) -> true | _ -> false))
  | Unary { operator = Plus; operand; _ } -> light operand
  | Unary { operator = Negate; operand; position; _ } -> light operand && every_check_elided census position None
  | Binary { operator; left; right; position; _ } ->
      light left && light right && every_check_elided census position (Some operator)
      && (if Node_kinds.is_comparison operator then
            (match Node_kinds.compared facts left right with Compared kind -> is_scalar (Some kind) | Never_equal -> false)
          else
            match operator with
            | Add | Subtract | Multiply -> (match Node_kinds.natural facts e with Some (Integer | Number) | None -> true | Some _ -> false)
            | _ -> false)
  | _ -> false

(* Whether [e] is the literal [n] of [kind]'s own sort: a number for an
   integer or a number, a boolean for a boolean, so the test's 0 or 1 is
   the value Lower would have written (never a name, never a mixed one). *)
let is_literal (kind : Value_kind.t) n (e : expression) : bool =
  match kind, e with
  | (Integer | Number), Number (f, _) -> f = Float.of_int n
  | Boolean, Boolean b -> b = (n = 1)
  | _ -> false

(* Whether [e] is a guarded read's right side: `a[k]`, a a boolean[] local
   (not an inlined constant) and k an integer local or a literal, and the
   read not one Loop_spans proved ([is_proved_read], by the node itself),
   whose fast copy reads with no check. *)
let is_guardable_read facts ~constant_kind ~is_proved_read (e : expression) : bool =
  match e with
  | Index { receiver = Name (_, Local { binding; _ }, _); key; _ } ->
      constant_kind binding = None
      && (match Program_facts.binding_kind facts binding with Some (Array Kava_types.Boolean) -> true | _ -> false)
      && (match key with
          | Number _ -> true
          | Name (_, Local { binding = k; _ }, _) -> (match constant_kind k with Some kind -> kind = Value_kind.Integer | None -> Program_facts.binding_kind facts k = Some Integer)
          | _ -> false)
      && not (is_proved_read e)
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

(* What Lower writes for an `if` statement: Test_added for `if (c) x++`
   or `if (c) x--` with no else, x an integer binding in a local of the
   target's ([is_target_local]); Step_branch otherwise. c may be anything: it is
   evaluated once, fully, before x is read, as the branch form evaluates
   it, so the converted form matches the branch form even when c calls,
   traps or has side effects (and nothing c runs can write a local of
   this function). Even a c that could write x (a closure, if one is ever
   accepted) is fine, since x is read after c in both forms. A number's
   step stays a branch (`x + 0` turns -0 into
   0). *)
type step_plan = Step_branch | Test_added

let planned_step facts ~constant_kind ~is_target_local (s : statement) =
  match s with
  | If (_, Expression (Update { target = To_name (_, Local { binding; _ }, _); _ }), Empty)
    when constant_kind binding = None
         && Program_facts.binding_kind facts binding = Some Integer
         && is_target_local binding ->
      Test_added
  | _ -> Step_branch
