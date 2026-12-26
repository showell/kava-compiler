open Ast
open Operators

type bound = Below | At_most | Above | At_least

type direction = Up | Down

type t = {
  index : Binding.t;
  test : expression;
  bound : bound;
  limit : expression;
  direction : direction;
  step : write;
  walked : statement list;
}

let same a b = Binding.compare a b = 0

let named (e : expression) = match e with Name (_, Local { binding; _ }, _) -> Some binding | _ -> None

let is_index i e : bool = match named e with Some b -> same b i | None -> false

let step_direction i (w : write) : direction option =
  let unit_step = function Add -> Some Up | Subtract -> Some Down | _ -> None in
  match w with
  | Update { target = To_name (_, Local { binding; _ }, _); step; _ } when same binding i -> Some (match step with Increment -> Up | Decrement -> Down)
  | Assign { target = To_name (_, Local { binding; _ }, _); operator = Combine op; value = Plain_value (Number (1.0, _, _)); _ } when same binding i -> unit_step op
  | Assign { target = To_name (_, Local { binding; _ }, _); operator = Set; value = Plain_value (Binary { operator = op; left; right = Number (1.0, _, _); _ }); _ }
    when same binding i && is_index i left ->
      unit_step op
  | _ -> None

let test_bound (operator : binary_operator) =
  match operator with Less -> Some Below | Less_or_equal -> Some At_most | Greater -> Some Above | Greater_or_equal -> Some At_least | _ -> None

let index_writes i walked =
  let count = ref 0 in
  Local_writes.iter (fun b _ -> if same b i then incr count) walked;
  !count

let of_loop (s : statement) : t option =
  let made test test_operator left limit step walked =
    match named left, test_bound test_operator with
    | Some i, Some bound -> (
        match step_direction i step with
        | Some direction when index_writes i walked = 1 -> Some { index = i; test; bound; limit; direction; step; walked }
        | _ -> None)
    | _ -> None
  in
  match s with
  | For { test = Some (Binary { operator; left; right; _ } as test); update = Some (Stepped_by update); body; _ } ->
      made test operator left right update [ Expression test; Effect update; body ]
  | While { test = Binary { operator; left; right; _ } as test; order = Test_first _; body = Block_statement { statements; _ }; _ } -> (
      match List.rev statements with
      | Effect step :: _ -> made test operator left right step (Expression test :: statements)
      | [] | _ :: _ -> None)
  | _ -> None
