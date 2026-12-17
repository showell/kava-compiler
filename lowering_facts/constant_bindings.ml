(* Names read as literals: the one home of which names a backend reads
   as a literal and of how each is written (the X2 design review's finding
   8a and the X2.0 code review's 5). Two sources, one question
   ([constant]):

   - A top-level `const` whose initializer is a number literal, or one
     negated, holds that number at every read. kava refuses a read before
     its declaration runs (Early_calls, made sound: JavaScript throws
     there), and a `const` is never written again, so the literal is the
     only value any read can see. fib's BASE is an immediate in
     `carry * BASE` and `sum >= BASE`, and a division by it gets the
     constant-divisor plan.
   - A name the backend's walk binds to a literal for a while ([carried],
     the walk's own scoped table): an inlined copy's Constant parameter
     (Inlining), an unrolled loop's item (wasm's Unrolled_loops).

   Every consumer asks [constant]: the read itself, Narrow_division's
   constant divisor (Lower.is_carried_constant), Inlining.plan's
   read_literal (an argument naming one is a Constant, its literal),
   If_conversion's constant_kind. A numeric constant is
   written as [number] says, its kind and its number; any other (an inlined
   boolean or string literal) is its literal lowered. Small_products and
   Range_facts bound the same top-level bindings by their ranges, which
   this needs no part of. *)

open Ast

(* A name's literal and the kind it is read as. *)
type constant = { literal : expression; kind : Value_kind.t }

(* The program's top-level constants, by Binding.to_int. *)
type t = { top : (int, constant) Hashtbl.t }

(* The names a backend's walk binds to a literal while it lowers their
   scope, by Binding.to_int: its own table, created per walk. *)
type carried = (int, constant) Hashtbl.t

(* The number a literal holds, or one negated. *)
let literal_value (literal : expression) : float option =
  match literal with
  | Number (value, _, _) -> Some value
  | Unary { operator = Negate; operand = Number (value, _, _); _ } -> Some (-.value)
  | _ -> None

(* The program's top-level constants: its own statements' `const`
   declarations of one name, each with a number literal, read as an
   integer where its binding is one ([kind_of]) and the literal whole, as a
   number where its binding is a number. *)
let of_statements ~(kind_of : Binding.t -> Value_kind.t option) (statements : statement list) : t =
  let top = Hashtbl.create 8 in
  List.iter
    (fun (s : statement) ->
      match s with
      | Declare (Const, declarators) ->
          List.iter
            (fun (d : declarator) ->
              match d.pattern, d.init with
              | Leaf (To_name (_, Local { binding; _ }, _)), Some literal -> (
                  match literal_value literal, kind_of binding with
                  | Some value, Some Value_kind.Integer when Float.is_integer value -> Hashtbl.replace top (Binding.to_int binding) { literal; kind = Value_kind.Integer }
                  | Some _, Some Value_kind.Number -> Hashtbl.replace top (Binding.to_int binding) { literal; kind = Value_kind.Number }
                  | _ -> ())
              | _ -> ())
            declarators
      | _ -> ())
    statements;
  { top }

let carried_table () : carried = Hashtbl.create 4

(* [binding] read as [c] from now on in the walk, or no longer. *)
let carry (carried : carried) (binding : Binding.t) (c : constant) = Hashtbl.replace carried (Binding.to_int binding) c
let dropped (carried : carried) (binding : Binding.t) = Hashtbl.remove carried (Binding.to_int binding)

(* What the walk carries for [binding] now, to put back after a scope. *)
let carried_now (carried : carried) (binding : Binding.t) : constant option = Hashtbl.find_opt carried (Binding.to_int binding)

(* What [binding] is read as, where the walk stands: the walk's carried
   literal, else the program's top-level constant, else none. *)
let constant t (carried : carried) (binding : Binding.t) : constant option =
  match Hashtbl.find_opt carried (Binding.to_int binding) with
  | Some c -> Some c
  | None -> Hashtbl.find_opt t.top (Binding.to_int binding)

(* How a numeric constant is written: its kind and its number, an immediate
   of that kind; None for a boolean's or a string's literal. *)
let number (c : constant) : (Value_kind.t * float) option =
  match c.kind, literal_value c.literal with
  | (Value_kind.Integer | Value_kind.Number), Some value -> Some (c.kind, value)
  | _ -> None
