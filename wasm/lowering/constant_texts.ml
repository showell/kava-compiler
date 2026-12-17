(* A constant string: a text literal, or a template with nothing in it. The
   one definition, which String_counts (a constant is never counted, Static)
   and Scalar_sites (a record whose string fields hold only constants may be
   replaced) both ask. *)

let is_constant (e : Ast.expression) : bool = match e with Text _ | Template (_, [], _) -> true | _ -> false
