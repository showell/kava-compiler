(* Roc's shapes to OCaml text, rule by rule. Only the trivial rules are
   written so far; every other construct is refused, with what it needs.
   A construct is refused for its own missing rule only: one whose part was
   refused gives no text ([None]) and no second refusal, so each refusal in
   the report is one rule to write. *)

open Syntax

type environment = {
  refusals : Refusal.collector;
  types : Checked_types.index;
  names : Names.t;
  module_name : string;
}

let refuse environment node ~kind ~needed =
  Refusal.refuse environment.refusals ~kind ~needed node;
  None

let ( let* ) = Option.bind

(* Every item's text, or none when any item is refused (each still walked,
   so that every refusal inside is reported). *)
let all texts = if List.mem None texts then None else Some (List.filter_map Fun.id texts)

let checked_type environment (node : _ located) =
  Option.bind node.span (Checked_types.expression_type environment.types)

(* The support library module for a number type the checker names. *)
let number_module = function
  | "U8" -> Some "U8"
  | "U32" -> Some "U32"
  | "U64" -> Some "U64"
  | "I64" -> Some "I64"
  | "F64" -> Some "F64"
  | _ -> None

(* A Roc string literal's text, its escapes decoded, or none for an escape
   this rule doesn't read. *)
let decode_roc_text raw =
  let out = Buffer.create (String.length raw) in
  let n = String.length raw in
  let rec from i =
    if i >= n then true
    else if raw.[i] <> '\\' then (Buffer.add_char out raw.[i]; from (i + 1))
    else if i + 1 >= n then false
    else
      let decoded = match raw.[i + 1] with
        | '\\' -> Some '\\' | '"' -> Some '"' | '\'' -> Some '\'' | 'n' -> Some '\n' | 't' -> Some '\t'
        | 'r' -> Some '\r' | '$' -> Some '$' | _ -> None
      in
      match decoded with Some c -> Buffer.add_char out c; from (i + 2) | None -> false
  in
  if from 0 then Some (Buffer.contents out) else None

let parenthesized text = "(" ^ text ^ ")"

(* An expression's own parts: the expressions directly inside it. *)
let parts (e : expression) =
  match e.shape with
  | Integer _ | Fraction _ | Character _ | Variable _ | Tag _ | Unread _ | Block _ -> []
  | String_literal pieces -> List.filter_map (function Text _ -> None | Interpolation e -> Some e) pieces
  | Call { callee; arguments } -> callee :: arguments
  | Method_call { receiver; arguments; _ } -> receiver :: arguments
  | Field_access { record; _ } -> [ record ]
  | Binary { left; right; _ } -> [ left; right ]
  | Not e | Parenthesized e | Try_or_return e | Crash e -> [ e ]
  | If { condition; then_branch; else_branch } -> condition :: then_branch :: Option.to_list else_branch
  | Match { scrutinee; branches } -> scrutinee :: List.map (fun (b : branch) -> b.body) branches
  | Lambda { body; _ } -> [ body ]
  | Record { base; fields } -> Option.to_list base @ List.map (fun f -> f.value) fields
  | List_literal items -> items

let statement_parts (s : statement) =
  match s.shape with
  | Let { bound = e; _ } | Var { initial = e; _ } | Assign { assigned = e; _ } | Return e | Expression_statement e -> [ e ]
  | While { condition; body } -> [ condition; body ]
  | For { items; body; _ } -> [ items; body ]
  | Annotation _ | Unread_statement _ -> []

let rec expression environment (e : expression) : string option =
  let read = expression environment in
  (* A refusal still walks the construct's parts, so every refusal inside
     it is reported too. *)
  let refuse ~kind ~needed =
    List.iter (fun part -> ignore (read part)) (parts e);
    refuse environment e ~kind ~needed
  in
  match e.shape with
  | Integer raw -> (
    match checked_type environment e with
    | Some ("U8" | "U32" | "U64" | "I64") -> Some raw
    | Some "F64" -> Some (raw ^ ".")
    | Some other -> refuse ~kind:("an integer literal of type " ^ other) ~needed:"a rule for this number type"
    | None -> refuse ~kind:"a literal with no checked type" ~needed:"the checker's type at this span")
  | Fraction raw -> (
    match checked_type environment e with
    | Some "F64" -> Some raw
    | _ -> refuse ~kind:"a fraction literal not of type F64" ~needed:"a rule for Dec literals")
  | Character raw -> (
    match decode_roc_text (String.sub raw 1 (String.length raw - 2)) with
    | Some decoded when String.length decoded = 1 -> Some (Printf.sprintf "(Char.code %C)" decoded.[0])
    | _ -> refuse ~kind:"a character literal with an escape" ~needed:"its escape's decoding")
  | String_literal [ Text raw ] | String_literal [ Text raw; Text "" ] -> (
    match decode_roc_text raw with
    | Some text -> Some (Printf.sprintf "%S" text)
    | None -> refuse ~kind:"a string with a \\u escape" ~needed:"the \\u escape's decoding")
  | String_literal _ ->
    refuse ~kind:"string interpolation" ~needed:"`^` over the parts, each interpolated value a Str"
  | Variable { qualifier = None; base } ->
    if String.length base > 0 && base.[0] = '$' then
      refuse ~kind:"a read of a `var` variable" ~needed:"the `var` rule: `ref` and `!x` (decided, not written)"
    else Some (fst (Names.value environment.names base))
  | Variable { qualifier = Some q; base } when q = environment.module_name -> Some (fst (Names.value environment.names base))
  | Variable { qualifier = Some q; _ } ->
    refuse ~kind:("a builtin or another module's value, " ^ q ^ ".*") ~needed:"the support library's name for it (docs/builtins.md)"
  | Tag "True" -> Some "true"
  | Tag "False" -> Some "false"
  | Tag tag -> Some tag
  | Call { callee = { shape = Tag tag; _ }; arguments } ->
    let* arguments = all (List.map read arguments) in
    let constructor = match tag with "Err" -> "Error" | other -> other in
    Some (constructor ^ " (" ^ String.concat ", " arguments ^ ")")
  | Call { callee = { shape = Variable _; _ } as callee; arguments } ->
    let callee = read callee in
    let arguments = all (List.map read arguments) in
    let* callee = callee in
    let* arguments = arguments in
    Some (String.concat " " (callee :: List.map parenthesized arguments))
  | Call _ -> refuse ~kind:"a call of a computed function" ~needed:"a rule for calling an expression"
  | Method_call _ ->
    refuse ~kind:"a method call"
      ~needed:"dispatch by the receiver's type: List -> Rlist, Str -> Rstr, a nominal type -> its module (decided)"
  | Field_access _ ->
    refuse ~kind:"a record field read"
      ~needed:"the record's declared OCaml type, so a field two record types share is read from the right one"
  | Binary { operator = (And | Or) as operator; left; right } ->
    let left = read left and right = read right in
    let* left = left in
    let* right = right in
    Some (parenthesized left ^ (if operator = And then " && " else " || ") ^ parenthesized right)
  | Binary { operator = Default_on_error; left; right } ->
    let left = read left and right = read right in
    let* left = left in
    let* right = right in
    Some (Printf.sprintf "(match %s with Ok value -> value | Error _ -> %s)" left right)
  | Binary { operator; left; right } -> (
    let operand_type = checked_type environment left in
    let left_text = read left and right_text = read right in
    let function_name =
      match operator with
      | Equal | Not_equal -> "is_eq" | Less -> "is_lt" | Less_or_equal -> "is_lte" | Greater -> "is_gt"
      | Greater_or_equal -> "is_gte" | Plus -> "plus" | Minus -> "minus" | Times -> "times"
      | And | Or | Default_on_error -> "unreachable"
    in
    let library =
      match (operand_type, operator) with
      | Some t, _ when number_module t <> None -> number_module t
      | Some "Str", (Equal | Not_equal) -> Some "Rstr"
      | _ -> None
    in
    match library with
    | None ->
      refuse
        ~kind:("an operator on " ^ Option.value operand_type ~default:"an untyped operand")
        ~needed:"the operand type's equality, order or checked arithmetic in the support library"
    | Some library ->
      let* left_text = left_text in
      let* right_text = right_text in
      let call = Printf.sprintf "%s.%s %s %s" library function_name (parenthesized left_text) (parenthesized right_text) in
      Some (if operator = Not_equal then "not (" ^ call ^ ")" else call))
  | Not inner ->
    let* inner = read inner in
    Some ("not " ^ parenthesized inner)
  | Parenthesized inner ->
    let* inner = read inner in
    Some (parenthesized inner)
  | If { condition; then_branch; else_branch } ->
    let condition = read condition and then_branch = read then_branch in
    let else_branch = Option.map read else_branch in
    let* condition = condition in
    let* then_branch = then_branch in
    (match else_branch with
     | None -> Some (Printf.sprintf "if %s then %s" condition (parenthesized then_branch))
     | Some else_branch ->
       let* else_branch = else_branch in
       Some (Printf.sprintf "if %s then %s else %s" condition (parenthesized then_branch) (parenthesized else_branch)))
  | Match _ -> refuse ~kind:"a match" ~needed:"pattern rules (tags, characters, wildcards) by the scrutinee's type"
  | Lambda _ ->
    refuse ~kind:"a lambda inside a function"
      ~needed:"the closure rule: refuse one capturing a `var` variable (decided), else `fun`"
  | Block statements -> block environment statements
  | Record { base = None; _ } ->
    refuse ~kind:"a record" ~needed:"a declared OCaml type for the record's shape (an alias's, or one named for its place)"
  | Record { base = Some _; _ } -> refuse ~kind:"a record update" ~needed:"`{ r with ... }` once the record has a declared type"
  | List_literal [] -> Some "Rlist.empty"
  | List_literal items ->
    let* items = all (List.map read items) in
    Some ("Rlist.of_list [ " ^ String.concat "; " items ^ " ]")
  | Try_or_return _ ->
    refuse ~kind:"`?`" ~needed:"the function's `Return` exception and its error type, each callee's error mapped in (decided)"
  | Crash message ->
    let* message = read message in
    Some ("Roc.Crash.crash " ^ message)
  | Unread _ -> None

(* A block: its statements in order, its value the last one's, or `()`
   (Roc's `{}`) when the last is no expression. *)
and block environment statements =
  let rec chain = function
    | [] -> Some "()"
    | [ { shape = Expression_statement last; _ } ] -> expression environment last
    | (first : statement) :: rest -> (
      let first_text = statement environment first in
      let rest_text = chain rest in
      let* first_text = first_text in
      let* rest_text = rest_text in
      Some (first_text ^ "\n" ^ rest_text))
  in
  if statements = [] then None
  else
    let* body = chain statements in
    Some ("begin\n" ^ body ^ "\nend")

and statement environment (s : statement) : string option =
  let refuse ~kind ~needed =
    List.iter (fun part -> ignore (expression environment part)) (statement_parts s);
    refuse environment s ~kind ~needed
  in
  match s.shape with
  | Let { pattern = { shape = Binding name; _ }; bound } ->
    let* bound = expression environment bound in
    let ocaml, _ = Names.value environment.names name in
    Some (Printf.sprintf "let %s = %s in" ocaml bound)
  | Let _ -> refuse ~kind:"a destructuring `=`" ~needed:"pattern rules for a binding"
  | Var _ -> refuse ~kind:"`var`" ~needed:"the `var` rule: `let x = ref ...` (decided, not written)"
  | Assign _ -> refuse ~kind:"an assignment to a `var`" ~needed:"the `var` rule: `x := ...` (decided, not written)"
  | Return _ -> refuse ~kind:"`return`" ~needed:"the function's `Return` exception, its body wrapped in a handler (decided)"
  | While _ -> refuse ~kind:"`while`" ~needed:"`while ... do ... done`, with the `var` rule"
  | For _ -> refuse ~kind:"`for`" ~needed:"an iteration over the list (Rlist.iter), with the `var` rule"
  | Annotation _ -> refuse ~kind:"a local annotation" ~needed:"a rule for annotations inside a block"
  | Expression_statement e ->
    let* text = expression environment e in
    Some (text ^ ";")
  | Unread_statement _ -> None

(* An OCaml type for a Roc type annotation. *)
let rec type_text environment (t : type_expression) : string option =
  let refuse = refuse environment t in
  match t.shape with
  | Type_name ("U8" | "U32" | "U64" | "I64") -> Some "int"
  | Type_name "F64" -> Some "float"
  | Type_name "Str" -> Some "Roc.Rstr.t"
  | Type_name "Bool" -> Some "bool"
  | Type_name name when String.length name > String.length environment.module_name
                        && String.sub name 0 (String.length environment.module_name + 1) = environment.module_name ^ "." ->
    Some (Names.type_name environment.names name)
  | Type_name name -> refuse ~kind:("the type " ^ name) ~needed:"a rule for this type"
  | Type_apply { constructor = "List"; arguments = [ item ] } ->
    let* item = type_text environment item in
    Some (item ^ " Roc.Rlist.t")
  | Type_apply { constructor = "Try"; arguments = [ ok; error ] } ->
    let ok = type_text environment ok and error = type_text environment error in
    let* ok = ok in
    let* error = error in
    Some (Printf.sprintf "(%s, %s) result" ok error)
  | Type_apply { constructor; _ } -> refuse ~kind:("the type " ^ constructor ^ "(...)") ~needed:"a rule for this type"
  | Type_function _ -> refuse ~kind:"a function type inside a type" ~needed:"a rule for function-typed fields"
  | Type_record fields ->
    let* fields =
      all (List.map (fun f -> Option.map (fun ty -> f.field_name ^ " : " ^ ty) (type_text environment f.field_type)) fields)
    in
    Some ("{ " ^ String.concat "; " fields ^ " }")
  | Type_tag_union tags ->
    let tag (t : tag_type) =
      match t.payload_types with
      | [] -> Some t.tag_name
      | payloads ->
        let* payloads = all (List.map (type_text environment) payloads) in
        Some (t.tag_name ^ " of " ^ String.concat " * " payloads)
    in
    let* tags = all (List.map tag tags) in
    Some (String.concat " | " tags)
  | Unread_type _ -> None

let type_declaration environment (d : type_declaration) =
  match d.type_parameters with
  | [] ->
    let* body = type_text environment d.definition in
    Some (Printf.sprintf "type %s = %s" (Names.type_name environment.names d.type_name) body)
  | _ -> refuse environment d.definition ~kind:"a type with parameters" ~needed:"a parameterized OCaml type"

let definition environment (d : definition) =
  let name, _ = Names.value environment.names d.definition_name in
  match d.definition_value.shape with
  | Lambda { parameters; body } ->
    let parameter (p : pattern) =
      match p.shape with
      | Binding n -> Some (fst (Names.value environment.names n))
      | _ -> refuse environment p ~kind:"a parameter that is a pattern" ~needed:"pattern rules for parameters"
    in
    let parameters = all (List.map parameter parameters) in
    let body = expression environment body in
    let* parameters = parameters in
    let* body = body in
    Some (Printf.sprintf "let %s %s =\n%s" name (String.concat " " parameters) body)
  | _ ->
    let* value = expression environment d.definition_value in
    Some (Printf.sprintf "let %s = %s" name value)
