open Ast

let written (s : statement) : function_definition option =
  match s with
  | Expression (Call { callee = Member { key = "sort"; _ }; arguments = [ (Single (Function f) | Handed_argument (Function f) | Inout_argument (Function f) | Lent_argument { place = (Function f); _ }) ]; _ }) -> Some f
  | _ -> None

let iter_top_level (met : function_definition -> unit) (statements : statement list) =
  let rec statement (s : statement) =
    match written s with
    | Some f -> met f
    | None -> (
        match s with
        | If (_, yes, no) -> statement yes; statement no
        | While w -> statement w.body
        | For f -> statement f.init; statement f.body
        | For_of f -> statement f.body
        | Block_statement b -> List.iter statement b.statements
        | Labelled (_, inner) -> statement inner
        | Declare_owned owned -> statement (Ast.declared_view owned)
        | Switch sw -> List.iter (fun (c : case) -> List.iter statement c.statements) sw.cases
        | Function_declaration _ | Expression _ | Effect _ | Declare _ | Return _ | Break _ | Continue _ | Empty -> ())
  in
  List.iter statement statements
