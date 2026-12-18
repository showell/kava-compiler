type t =
  | String_of of Ast.expression
  | Number_of of Ast.expression

let called (e : Ast.expression) : t option =
  match e with
  | Call { callee = Name ("String", (Global _ | Undeclared), _); arguments = [ Single argument ]; _ } -> Some (String_of argument)
  | Call { callee = Name ("Number", (Global _ | Undeclared), _); arguments = [ Single argument ]; _ } -> Some (Number_of argument)
  | _ -> None
