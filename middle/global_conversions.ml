(* JavaScript's two global conversions a kava program calls, `String(v)`
   and `Number(v)`, recognised in one place for every layer that gives
   them a meaning: the typing walk's answers, ownership's declared shapes,
   and the wasm lowering's passes. A call of either global name with
   exactly one argument, not spread, is one; a call of them with any other
   arguments is not, and the typing walk refuses it by the builtin table's
   arity rule before a later layer reads it. A local named `String` or
   `Number` shadows the global, so a call of it is not one. *)

type t =
  | String_of of Ast.expression  (* `String(v)`: v's text *)
  | Number_of of Ast.expression  (* `Number(v)`: v as a number *)

let called (e : Ast.expression) : t option =
  match e with
  | Call { callee = Name ("String", (Global _ | Undeclared), _); arguments = [ Single argument ]; _ } -> Some (String_of argument)
  | Call { callee = Name ("Number", (Global _ | Undeclared), _); arguments = [ Single argument ]; _ } -> Some (Number_of argument)
  | _ -> None
