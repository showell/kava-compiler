(* If-conversion's rule (moved to lowering_facts/ by the x86 design's X0):
   which conditionals (`t ? a : b`) and logicals (`l && r`, `l || r`)
   are SAFE to lower without a branch, the one home of that answer; each
   backend's budget decides whether converting PAYS. A data-dependent
   branch mispredicts; a select (x86's cmov) or plain bits don't. The
   races' studies (fib's carry, nibble's step) measured the gain on wasm;
   they also found that converting heavier code loses, so only light parts
   convert.

   [planned] reads the tree and says what a lowering writes. The parts it
   converts (a conditional's arms, a logical's right side) are light: made
   only of literals, scalar locals and an inlined copy's scalar constants,
   combined by `!` of a kind the backend's budget calls cheap
   (budget.light_truths), unary `-` and `+`, `+ - *` and the comparisons
   of numbers, integers and booleans, where no trap's check is written
   (Trap_census.is_written, which the range of a small product, say, makes
   false). So running a light part on a path the branch would have skipped
   prints nothing, stores nothing, calls nothing and can't trap: that much
   is neutral. The test, or a logical's left side, runs once, first, as
   before; each part is still lowered once, in source order, so the trap
   census and its order don't change.

   The budget is the backend's, at two points. Required: [light_truths],
   asked here, before anything is written. Optional: the backend's own
   measure of what it wrote for the light parts, which may still choose the
   branch form (wasm's Converted_spans: its instruction counts). A cost
   that allocates must be refused at the first point, never left to the
   second: wasm's truth of a number (Lower.truth) takes a new local, and
   rewinding the written code doesn't give the local back, so every `!n`
   left to the measure would leave a dead local and change the module.

   One right side of `&&` is no light part but is guarded: `g && a[k]`, a
   a boolean[] local and k an integer local or literal (squares' inner
   test). Its read runs on every path, the item check and-ed with the guard
   g, so it fires exactly when the branch form's would; the value is masked
   by g. BACKENDS' OBLIGATION: when g is false the item's address is
   redirected to an address the backend guarantees is readable for the
   item's load width and aligned as its load needs (wasm: 0, which its
   linear memory holds, read as a byte; x86: a mapped word of its own,
   never 0, which is unmapped there). The guard covers the item's address
   only: the length read of the check and the load of the items' pointer
   run on every path, so they rely on the receiver holding a live array
   whenever g is false, which holds because the receiver is a typed
   boolean[] local, and a typed local holds a value (LANGUAGE.md); a
   receiver that could still be 0 before its first write would break it.
   The tree's shape bounds its cost on wasm (Converted_spans'
   most_guarded_instructions), so the plan is made from the tree alone (a
   second lowering of the read would meet its trap twice). A backend that
   can't yet keep the obligation declines the form by its budget's
   [guarded_reads] (x86 until its guard word, the X3 design's 1b).

   [planned_step] is the statements' entry: `if (c) x++` (or x--), x an
   integer in a local of the target's, written as x + c (x - c) with the
   step's own check, c first. *)

open Ast

type plan =
  | Branch  (* a branch: the test, then the chosen part alone *)
  | Integer_of_test of { negated : bool }  (* `t ? 1 : 0`: the test's own 0 or 1 (its complement when negated), as the kind *)
  | Selected  (* both arms, then the test, then a select of one *)
  | Combined  (* `l && r` or `l || r`: both sides, then their bitwise and or or (a boolean is 0 or 1) *)
  | Guarded_read  (* `l && a[k]`: the guard l kept, a's item read under it (the header), then their and *)

(* A backend's budget for the light parts (the header): [light_truths], the
   kinds whose `!` is cheap enough to run on every path; [guarded_reads],
   whether it keeps a guarded read's obligation (the header), so
   `g && a[k]` may be planned a Guarded_read. *)
type budget = { light_truths : Value_kind.t -> bool; guarded_reads : bool }

let is_scalar (kind : Value_kind.t option) : bool =
  match kind with Some (Integer | Number | Boolean) -> true | Some (Text | Array _ | Object _ | Map _ | Set _) | None -> false

(* Whether every trap kava proved at [position] has its check elided at
   the node's [operator] (true where there is none), so the node writes no
   check. *)
let every_check_elided census (position : Lexer.source_position) operator : bool =
  List.for_all (fun trap -> not (Trap_census.is_written census trap operator)) (Trap_census.traps_at census position)

(* Whether [e] is light (the header). [constant_kind] is an inlined copy's
   parameter's kind when Lower reads it as its call's literal. *)
let rec is_light facts census ~(budget : budget) ~constant_kind (e : expression) : bool =
  let light = is_light facts census ~budget ~constant_kind in
  match e with
  | Number _ | Boolean _ -> true
  | Name (("NaN" | "Infinity"), Global _, _) -> true
  | Name (_, Local { binding; _ }, _) -> (
      match constant_kind binding with
      | Some kind -> is_scalar (Some kind)
      | None -> is_scalar (Program_facts.binding_kind facts binding))
  | Unary { operator = Not; operand; _ } ->
      light operand
      && (match operand with
          | Boolean _ -> budget.light_truths Value_kind.Boolean
          | _ -> (match Node_kinds.natural facts operand with Some kind -> budget.light_truths kind | None -> false))
  | Unary { operator = Plus; operand; _ } -> light operand
  | Unary { operator = Negate; operand; position; _ } -> light operand && every_check_elided census position None
  | Binary { operator; left; right; position; _ } ->
      light left && light right && every_check_elided census position (Some operator)
      && (if Node_kinds.is_comparison operator then
            (match Node_kinds.compared facts ~operator left right with Compared kind -> is_scalar (Some kind) | Never_equal -> false)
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
  | (Integer | Number), Number (f, _, _) -> f = Float.of_int n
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
let planned (facts : Program_facts.t) census ~(budget : budget) ~constant_kind ~is_proved_read ~(kind : Value_kind.t) (e : expression) =
  match e with
  | Logical ((And | Or), _, right) when is_light facts census ~budget ~constant_kind right -> Combined
  | Logical (And, _, right) when budget.guarded_reads && is_guardable_read facts ~constant_kind ~is_proved_read right -> Guarded_read
  | Conditional (_, yes, no) when is_scalar (Some kind) ->
      if is_literal kind 1 yes && is_literal kind 0 no then Integer_of_test { negated = false }
      else if is_literal kind 0 yes && is_literal kind 1 no then Integer_of_test { negated = true }
      else if is_light facts census ~budget ~constant_kind yes && is_light facts census ~budget ~constant_kind no then Selected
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
