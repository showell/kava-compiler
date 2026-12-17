(* Top-level constants (the X2 design review's finding 8a): a top-level
   `const` whose initializer is a number literal, or one negated, holds that
   number at every read. kava refuses a read before its declaration runs
   (Early_calls, made sound: JavaScript throws there), and a `const` is never
   written again, so the literal is the only value any read can see. Each
   backend reads such a binding as its constant, never a load of the place
   that holds it: fib's BASE is an immediate in `carry * BASE` and
   `sum >= BASE`. The one home of the rule for every backend
   (Program_facts.constant_bindings); Small_products and Range_facts bound
   the same bindings by their ranges, which this needs no part of. *)

open Ast

type t = { values : (int, float) Hashtbl.t }  (* by Binding.to_int *)

(* The number a literal initializer holds, or one negated. *)
let literal_value (init : expression) : float option =
  match init with
  | Number (value, _, _) -> Some value
  | Unary { operator = Negate; operand = Number (value, _, _); _ } -> Some (-.value)
  | _ -> None

(* The program's top-level constants: its own statements' `const`
   declarations of one name, each with a literal. *)
let of_statements (statements : statement list) : t =
  let values = Hashtbl.create 8 in
  List.iter
    (fun (s : statement) ->
      match s with
      | Declare (Const, declarators) ->
          List.iter
            (fun (d : declarator) ->
              match d.pattern, Option.bind d.init literal_value with
              | Leaf (To_name (_, Local { binding; _ }, _)), Some value -> Hashtbl.replace values (Binding.to_int binding) value
              | _ -> ())
            declarators
      | _ -> ())
    statements;
  { values }

(* The number [binding] holds at every read, when it is a top-level
   constant. *)
let value t (binding : Binding.t) : float option = Hashtbl.find_opt t.values (Binding.to_int binding)
