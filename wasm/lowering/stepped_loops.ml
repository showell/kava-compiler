(* A loop whose index steps by one each trip, tested against a limit
   before each trip: the one recognizer Loop_spans and Range_facts read.

     for (...; i OP E; S) { ... }
     while (i OP E) { ...; S }

   OP is <, <=, > or >=; S, the for loop's update or the while's last
   statement, is a unit step of i, up (i++, ++i, i += 1, i = i + 1) or down
   (i--, --i, i -= 1, i = i - 1); and the trip's code (its test, its update
   and its body, nested loops and functions included) writes i exactly
   once, at S: every assignment, step and pattern that names i counts, a
   write inside the test too. A do-while, a step not last in a while's
   body, or any other shape is no such loop.

   What it gives its readers: at S, i is unchanged since the test held
   (nothing in the trip writes it but S), so i OP E held there for E's
   value at the test. Whether a call in the body can write i is the
   reader's question (Range_facts asks it; Loop_spans refuses calls). *)

open Ast

type bound = Below | At_most | Above | At_least  (* i < E, i <= E, i > E, i >= E *)

type direction = Up | Down

type t = {
  index : Binding.t;
  test : expression;  (* i OP E *)
  bound : bound;
  limit : expression;
  direction : direction;
  step : expression;  (* S, whose trap is the step's *)
  walked : statement list;  (* the trip's code: the test, the update and the body (never a for loop's init) *)
}

let same a b = Binding.compare a b = 0

let named (e : expression) = match e with Name (_, Local { binding; _ }, _) -> Some binding | _ -> None

let is_index i e : bool = match named e with Some b -> same b i | None -> false

(* The direction of S when it is a unit step of i. *)
let step_direction i (e : expression) : direction option =
  let unit_step = function Add -> Some Up | Subtract -> Some Down | _ -> None in
  match e with
  | Update { target = To_name (_, Local { binding; _ }, _); step; _ } when same binding i -> Some (match step with Increment -> Up | Decrement -> Down)
  | Assign { target = To_name (_, Local { binding; _ }, _); operator = Combine op; value = Number (1.0, _); _ } when same binding i -> unit_step op
  | Assign { target = To_name (_, Local { binding; _ }, _); operator = Set; value = Binary { operator = op; left; right = Number (1.0, _); _ }; _ }
    when same binding i && is_index i left ->
      unit_step op
  | _ -> None

let bound_of (operator : binary_operator) =
  match operator with Less -> Some Below | Less_or_equal -> Some At_most | Greater -> Some Above | Greater_or_equal -> Some At_least | _ -> None

(* How many times [walked] writes [i]. *)
let writes_of i walked =
  let count = ref 0 in
  let wrote b = if same b i then incr count in
  Tree_nodes.iter
    (function
      | Tree_nodes.An_expression (Assign { target = To_name (_, Local { binding; _ }, _); _ } | Update { target = To_name (_, Local { binding; _ }, _); _ }) -> wrote binding
      | Tree_nodes.A_pattern (Leaf (To_name (_, Local { binding; _ }, _))) -> wrote binding
      | _ -> ())
    walked;
  !count

(* The loop [s] is, or None. *)
let of_loop (s : statement) : t option =
  let made test test_operator left limit step walked =
    match named left, bound_of test_operator with
    | Some i, Some bound -> (
        match step_direction i step with
        | Some direction when writes_of i walked = 1 -> Some { index = i; test; bound; limit; direction; step; walked }
        | _ -> None)
    | _ -> None
  in
  match s with
  | For { test = Some (Binary { operator; left; right; _ } as test); update = Some update; body; _ } ->
      made test operator left right update [ Expression test; Expression update; body ]
  | While { test = Binary { operator; left; right; _ } as test; order = Test_first; body = Block_statement { statements; _ }; _ } -> (
      match List.rev statements with
      | Expression step :: _ -> made test operator left right step (Expression test :: statements)
      | [] | _ :: _ -> None)
  | _ -> None
