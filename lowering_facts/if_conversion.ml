open Ast

type plan =
  | Branch
  | Integer_of_test of { negated : bool }
  | Selected
  | Combined
  | Guarded_read

type budget = { light_truths : Value_kind.t -> bool; guarded_reads : bool }

let is_scalar (kind : Value_kind.t option) : bool =
  match kind with Some (Integer | Number | Boolean) -> true | Some (Text | Array _ | Object _ | Map _ | Set _) | None -> false

let every_check_elided census (position : Lexer.source_position) operator : bool =
  List.for_all (fun trap -> not (Trap_census.is_written census trap operator)) (Trap_census.traps_at census position)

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

let is_literal (kind : Value_kind.t) n (e : expression) : bool =
  match kind, e with
  | (Integer | Number), Number (f, _, _) -> f = Float.of_int n
  | Boolean, Boolean b -> b = (n = 1)
  | _ -> false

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

type step_plan = Step_branch | Test_added

let planned_step facts ~constant_kind ~is_target_local (s : statement) =
  match s with
  | If (_, Expression (Update { target = To_name (_, Local { binding; _ }, _); _ }), Empty)
    when constant_kind binding = None
         && Program_facts.binding_kind facts binding = Some Integer
         && is_target_local binding ->
      Test_added
  | _ -> Step_branch
