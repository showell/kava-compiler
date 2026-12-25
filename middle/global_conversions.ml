let number_argument (e : Ast.expression) : Ast.expression option =
  match e with
  | Call { callee = Name ("Number", (Global _ | Undeclared), _); arguments = [ (Single argument | Handed_argument argument | Inout_argument argument | Lent_argument { place = argument; _ }) ]; _ } -> Some argument
  | _ -> None
