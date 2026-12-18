let is_constant (e : Ast.expression) : bool = match e with Text _ | Template (_, [], _) -> true | _ -> false
