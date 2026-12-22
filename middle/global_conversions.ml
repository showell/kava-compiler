let number_argument (e : Ast.expression) : Ast.expression option =
  match e with
  | Call { callee = Name ("Number", (Global _ | Undeclared), _); arguments = [ Single argument ]; _ } -> Some argument
  | _ -> None
