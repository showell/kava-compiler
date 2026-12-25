open Ast

type constant = { literal : expression; kind : Value_kind.t }

type t = { top : (int, constant) Hashtbl.t }

type carried = (int, constant) Hashtbl.t

let literal_value (literal : expression) : float option =
  match literal with
  | Number (value, _, _) -> Some value
  | Unary { operator = Negate; operand = Number (value, _, _); _ } -> Some (-.value)
  | _ -> None

let of_statements ~(kind_of : Binding.t -> Value_kind.t option) (statements : statement list) : t =
  let top = Hashtbl.create 8 in
  List.iter
    (fun (s : statement) ->
      match s with
      | (Declare (Const, _) | Declare_owned { binding = Const; _ }) as declaring ->
          let declarators = Ast.declarators declaring in
          List.iter
            (fun (d : declarator) ->
              match d.pattern, d.init with
              | Leaf (To_name (_, Local { binding; _ }, _)), Some (Plain_value literal) -> (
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

let carry (carried : carried) (binding : Binding.t) (c : constant) = Hashtbl.replace carried (Binding.to_int binding) c
let dropped (carried : carried) (binding : Binding.t) = Hashtbl.remove carried (Binding.to_int binding)

let carried_now (carried : carried) (binding : Binding.t) : constant option = Hashtbl.find_opt carried (Binding.to_int binding)

let top_constant t (binding : Binding.t) : constant option = Hashtbl.find_opt t.top (Binding.to_int binding)

let constant t (carried : carried) (binding : Binding.t) : constant option =
  match Hashtbl.find_opt carried (Binding.to_int binding) with
  | Some c -> Some c
  | None -> top_constant t binding

let number (c : constant) : (Value_kind.t * float) option =
  match c.kind, literal_value c.literal with
  | (Value_kind.Integer | Value_kind.Number), Some value -> Some (c.kind, value)
  | _ -> None
