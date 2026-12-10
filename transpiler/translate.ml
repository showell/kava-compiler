(* Roc's shapes to OCaml text, rule by rule. Only the trivial rules are
   written so far; every other construct is refused, with what it needs.
   A construct is refused for its own missing rule only: one whose part was
   refused gives no text ([None]) and no second refusal, so each refusal in
   the report is one rule to write. *)

open Syntax
open Refusal
open Checked_type

type environment = {
  refusals : Refusal.collector;
  types : Checked_types.index;
  names : Names.t;
  module_name : string;
  record_aliases : (string * string list) list;
      (** each record alias the module declares, by its Roc name, with its field names sorted *)
}

(* The record aliases a module declares, for [environment]. *)
let record_aliases (m : roc_module) =
  List.filter_map
    (fun (d : type_declaration) ->
      match d.definition.shape with
      | Type_record fields -> Some (d.type_name, List.sort compare (List.map (fun f -> f.field_name) fields))
      | _ -> None)
    m.type_declarations

(* The declared record alias a checked type is: by its name, or by its
   shape's field names when the checker printed the shape. *)
let record_alias environment (checked : Checked_type.t) =
  let prefix = environment.module_name ^ "." in
  match checked with
  | Named name when String.length name > String.length prefix && String.sub name 0 (String.length prefix) = prefix ->
    let base = String.sub name (String.length prefix) (String.length name - String.length prefix) in
    if List.mem_assoc base environment.record_aliases then Some base else None
  | Record { fields; record_is_open = false } ->
    let names = List.sort compare (List.map fst fields) in
    List.find_map (fun (alias, alias_fields) -> if alias_fields = names then Some alias else None) environment.record_aliases
  | _ -> None

(* Whether more than one declared record has the field, so a read of it
   must say which record type it reads. *)
let field_is_shared environment field =
  List.length (List.filter (fun (_, fields) -> List.mem field fields) environment.record_aliases) > 1

let refuse environment node kind =
  Refusal.refuse environment.refusals kind node;
  None

let ( let* ) = Option.bind

(* Every item's text, or none when any item is refused (each still walked,
   so that every refusal inside is reported). *)
let all texts = if List.mem None texts then None else Some (List.filter_map Fun.id texts)

let checked_type environment (node : _ located) =
  Option.bind node.span (Checked_types.expression_type environment.types)

(* An expression's type, looking through parentheses, which the checker
   gives no node of their own. *)
let rec value_type environment (e : expression) =
  match e.shape with Parenthesized inner -> value_type environment inner | _ -> checked_type environment e

(* The support library module for a builtin Roc module. *)
let library_module = function
  | "List" -> Some "Rlist"
  | "Str" -> Some "Rstr"
  | "Dict" -> Some "Rdict"
  | "Set" -> Some "Rset"
  | "Box" -> Some "Rbox"
  | ("U8" | "U32" | "U64" | "I64" | "F64") as number -> Some number
  | _ -> None

(* The library module a method call's receiver type dispatches to. *)
let receiver_module = function
  | Applied { constructor; _ } -> library_module constructor
  | Named name -> library_module name
  | _ -> None

(* The equality the library uses for a list's items, by their type. *)
let item_equality = function
  | Applied { constructor = "List"; arguments = [ Named item ] } -> (
    match library_module item with Some ("Rlist" | "Rdict" | "Rset" | "Rbox") | None -> None | Some m -> Some (m ^ ".is_eq"))
  | _ -> None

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

(* A `var` variable is spelled with its `$`, which OCaml's name drops. *)
let is_var name = String.length name > 0 && name.[0] = '$'

let var_name environment name =
  fst (Names.value environment.names (if is_var name then String.sub name 1 (String.length name - 1) else name))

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
  let refuse kind =
    List.iter (fun part -> ignore (read part)) (parts e);
    refuse environment e kind
  in
  match e.shape with
  | Integer raw -> (
    match checked_type environment e with
    | Some (Named ("U8" | "U32" | "U64" | "I64")) -> Some raw
    | Some (Named "F64") -> Some (raw ^ ".")
    | Some other -> refuse (Literal_of_type other)
    | None -> refuse Untyped_literal)
  | Fraction raw -> (
    match checked_type environment e with
    | Some (Named "F64") -> Some raw
    | Some other -> refuse (Literal_of_type other)
    | None -> refuse Untyped_literal)
  | Character raw -> (
    match decode_roc_text (String.sub raw 1 (String.length raw - 2)) with
    | Some decoded when String.length decoded = 1 -> Some (Printf.sprintf "(Char.code %C)" decoded.[0])
    | _ -> refuse Character_escape)
  | String_literal [ Text raw ] | String_literal [ Text raw; Text "" ] -> (
    match decode_roc_text raw with
    | Some text -> Some (Printf.sprintf "%S" text)
    | None -> refuse String_escape)
  | String_literal _ -> refuse String_interpolation
  | Variable { qualifier = None; base } ->
    if is_var base then Some ("!" ^ var_name environment base) else Some (fst (Names.value environment.names base))
  | Variable { qualifier = Some q; base } when q = environment.module_name -> Some (fst (Names.value environment.names base))
  | Variable { qualifier = Some q; base } ->
    (match library_module q with
     | Some library -> Some (library ^ "." ^ base)
     | None -> refuse (Builtin_value q))
  | Tag "True" -> Some "true"
  | Tag "False" -> Some "false"
  | Tag tag -> Some (Names.constructor environment.names tag)
  | Call { callee = { shape = Tag tag; _ }; arguments } ->
    let* arguments = all (List.map read arguments) in
    let constructor = match tag with "Err" -> "Error" | other -> Names.constructor environment.names other in
    Some (constructor ^ " (" ^ String.concat ", " arguments ^ ")")
  | Call { callee = { shape = Variable _; _ } as callee; arguments } ->
    let callee = read callee in
    let arguments = all (List.map read arguments) in
    let* callee = callee in
    let* arguments = arguments in
    Some (String.concat " " (callee :: List.map parenthesized arguments))
  | Call _ -> refuse Computed_call
  | Method_call { receiver; method_name; arguments } -> (
    let receiver_type = value_type environment receiver in
    match Option.bind receiver_type receiver_module with
    | None -> refuse (match receiver_type with Some t -> Method_on_type t | None -> Method_call)
    | Some library -> (
      let call extra texts =
        Some (String.concat " " ((library ^ "." ^ method_name) :: extra @ List.map parenthesized texts))
      in
      match (method_name, arguments) with
      | "sublist", [ { shape = Record { base = None; fields }; _ } ] -> (
        (* sublist's one argument is the record `{ start, len }`, which
           Rlist.sublist takes as labels. *)
        let start = List.find_opt (fun f -> f.label = "start") fields
        and len = List.find_opt (fun f -> f.label = "len") fields in
        match (start, len) with
        | Some start, Some len when List.length fields = 2 ->
          let receiver = read receiver and start = read start.value and len = read len.value in
          let* receiver = receiver in
          let* start = start in
          let* len = len in
          call [ parenthesized receiver; "~start:" ^ parenthesized start; "~len:" ^ parenthesized len ] []
        | _ -> refuse (Unknown_method { library; method_name }))
      | "sublist", _ -> refuse (Unknown_method { library; method_name })
      | ("contains" | "starts_with"), _ -> (
        match Option.bind receiver_type item_equality with
        | None -> refuse (Operator_on_type receiver_type)
        | Some equality ->
          let* texts = all (List.map read (receiver :: arguments)) in
          call [ "~eq:" ^ equality ] texts)
      | _ ->
        let* texts = all (List.map read (receiver :: arguments)) in
        call [] texts))
  | Field_access { record; field } -> (
    match checked_type environment record with
    | None -> refuse Field_read
    | Some checked -> (
      match record_alias environment checked with
      | None -> refuse (Anonymous_record checked)
      | Some alias ->
        let* text = read record in
        let receiver =
          if field_is_shared environment field then
            Printf.sprintf "(%s : %s)" text (Names.type_name environment.names alias)
          else parenthesized text
        in
        Some (receiver ^ "." ^ fst (Names.value environment.names field))))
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
      | Some (Named t), _ when number_module t <> None -> number_module t
      | Some (Named "Str"), (Equal | Not_equal) -> Some "Rstr"
      | _ -> None
    in
    match library with
    | None -> refuse (Operator_on_type operand_type)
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
  | Match _ -> refuse Match
  | Lambda _ -> refuse Inner_lambda
  | Block statements -> block environment statements
  | Record { base; fields } -> (
    match checked_type environment e with
    | None -> refuse (if base = None then Record_literal else Record_update)
    | Some checked -> (
      match record_alias environment checked with
      | None -> refuse (Anonymous_record checked)
      | Some alias ->
        let base = Option.map read base in
        let fields =
          all
            (List.map
               (fun f -> Option.map (fun v -> fst (Names.value environment.names f.label) ^ " = " ^ v) (read f.value))
               fields)
        in
        let* fields = fields in
        let* base = match base with None -> Some None | Some b -> Option.map Option.some b in
        let with_base = match base with None -> "" | Some b -> parenthesized b ^ " with " in
        Some
          (Printf.sprintf "({ %s%s } : %s)" with_base (String.concat "; " fields)
             (Names.type_name environment.names alias))))
  | List_literal [] -> Some "Rlist.empty"
  | List_literal items ->
    let* items = all (List.map read items) in
    Some ("Rlist.of_list [ " ^ String.concat "; " items ^ " ]")
  | Try_or_return _ -> refuse Try_suffix
  | Crash message ->
    let* message = read message in
    Some ("Crash.crash " ^ message)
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
  let refuse kind =
    List.iter (fun part -> ignore (expression environment part)) (statement_parts s);
    refuse environment s kind
  in
  match s.shape with
  | Let { pattern = { shape = Binding name; _ }; bound } ->
    let* bound = expression environment bound in
    let ocaml, _ = Names.value environment.names name in
    Some (Printf.sprintf "let %s = %s in" ocaml bound)
  | Let _ -> refuse Destructuring_let
  | Var { variable; initial } ->
    let* initial = expression environment initial in
    Some (Printf.sprintf "let %s = ref %s in" (var_name environment variable) (parenthesized initial))
  | Assign { variable; assigned } ->
    let* assigned = expression environment assigned in
    Some (Printf.sprintf "%s := %s;" (var_name environment variable) assigned)
  | Return _ -> refuse Return_statement
  | While { condition; body } ->
    let condition = expression environment condition and body = expression environment body in
    let* condition = condition in
    let* body = body in
    Some (Printf.sprintf "while %s do\n%s\ndone;" condition body)
  | For { item = { shape = Binding item; _ }; items; body } ->
    let items = expression environment items and body = expression environment body in
    let* items = items in
    let* body = body in
    Some (Printf.sprintf "Rlist.iter %s (fun %s ->\n%s);" (parenthesized items) (fst (Names.value environment.names item)) body)
  | For _ -> refuse For_loop
  | Annotation _ -> refuse Local_annotation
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
  | Type_name name -> refuse (Unknown_type name)
  | Type_apply { constructor = "List"; arguments = [ item ] } ->
    let* item = type_text environment item in
    Some (item ^ " Roc.Rlist.t")
  | Type_apply { constructor = "Try"; arguments = [ ok; error ] } ->
    let ok = type_text environment ok and error = type_text environment error in
    let* ok = ok in
    let* error = error in
    Some (Printf.sprintf "(%s, %s) result" ok error)
  | Type_apply { constructor; _ } -> refuse (Unknown_type constructor)
  | Type_function _ -> refuse Function_type_in_type
  | Type_record fields ->
    let* fields =
      all (List.map (fun f -> Option.map (fun ty -> f.field_name ^ " : " ^ ty) (type_text environment f.field_type)) fields)
    in
    Some ("{ " ^ String.concat "; " fields ^ " }")
  | Type_tag_union tags ->
    let tag (t : tag_type) =
      match t.payload_types with
      | [] -> Some (Names.constructor environment.names t.tag_name)
      | payloads ->
        let* payloads = all (List.map (type_text environment) payloads) in
        Some (Names.constructor environment.names t.tag_name ^ " of " ^ String.concat " * " payloads)
    in
    let* tags = all (List.map tag tags) in
    Some (String.concat " | " tags)
  | Unread_type _ -> None

let type_declaration environment (d : type_declaration) =
  match d.type_parameters with
  | [] ->
    let* body = type_text environment d.definition in
    Some (Printf.sprintf "type %s = %s" (Names.type_name environment.names d.type_name) body)
  | _ -> refuse environment d.definition Type_with_parameters

let definition environment (d : definition) =
  let name, _ = Names.value environment.names d.definition_name in
  match d.definition_value.shape with
  | Lambda { parameters; body } ->
    let parameter (p : pattern) =
      match p.shape with
      | Binding n -> Some (fst (Names.value environment.names n))
      | Record_pattern fields -> (
        let checked = Option.bind p.span (Checked_types.pattern_type environment.types) in
        match Option.bind checked (record_alias environment) with
        | None -> refuse environment p Pattern_parameter
        | Some alias ->
          let field (label, (bound : pattern)) =
            match bound.shape with
            | Binding n -> Some (fst (Names.value environment.names label) ^ " = " ^ fst (Names.value environment.names n))
            | _ -> refuse environment bound Pattern_parameter
          in
          let* fields = all (List.map field fields) in
          Some (Printf.sprintf "({ %s } : %s)" (String.concat "; " fields) (Names.type_name environment.names alias)))
      | _ -> refuse environment p Pattern_parameter
    in
    let parameters = all (List.map parameter parameters) in
    let body = expression environment body in
    let* parameters = parameters in
    let* body = body in
    Some (Printf.sprintf "let %s %s =\n%s" name (String.concat " " parameters) body)
  | _ ->
    let* value = expression environment d.definition_value in
    Some (Printf.sprintf "let %s = %s" name value)
