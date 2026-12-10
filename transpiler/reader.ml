(* roc-ast's flat tree (flat_tree.ml) to Roc's shapes (syntax.ml). Each
   node kind the reader knows has one reading here; any other node, or a
   known node whose children are not as expected, is read as [Unread_*]
   and refused, with every other refusal of the run. *)

open Syntax

type context = { refusals : Refusal.collector }

let located (node : Flat_tree.node) shape = { id = node.id; roc_kind = node.kind; span = node.span; shape }

(* The unread node, refused. *)
let unread context (node : Flat_tree.node) place make =
  let result = located node (make node.kind) in
  Refusal.refuse context.refusals (Refusal.Unread place) result;
  result

let attribute (node : Flat_tree.node) name = Flat_tree.attribute node name

(* The node's one child of kind [kind]'s children: `args`, `statements`. *)
let wrapped (node : Flat_tree.node) kind =
  match List.filter (fun (c : Flat_tree.node) -> c.kind = kind) node.children with
  | [ wrapper ] -> Some wrapper.children
  | _ -> None

let name_of raw =
  match String.rindex_opt raw '.' with
  | Some at when at > 0 ->
    { qualifier = Some (String.sub raw 0 at); base = String.sub raw (at + 1) (String.length raw - at - 1) }
  | _ -> { qualifier = None; base = raw }

let rec type_expression context (node : Flat_tree.node) : type_expression =
  let unread_type () = unread context node Refusal.In_type (fun k -> Unread_type k) in
  match (node.kind, node.children, attribute node "name") with
  | "ty", [], Some name -> located node (Type_name name)
  | "ty-var", [], None when attribute node "raw" <> None -> located node (Type_variable (Option.get (attribute node "raw")))
  | "ty-apply", { kind = "ty"; children = []; attributes = [ ("name", constructor) ]; _ } :: arguments, _ ->
    located node (Type_apply { constructor; arguments = List.map (type_expression context) arguments })
  | "ty-fn", (_ :: _ as all), _ ->
    let reversed = List.rev all in
    located node
      (Type_function
         {
           parameters = List.rev_map (type_expression context) (List.tl reversed);
           result = type_expression context (List.hd reversed);
         })
  | "ty-record", fields, _ ->
    let field (f : Flat_tree.node) =
      match (f.kind, f.children, attribute f "name") with
      | "anno-record-field", [ field_type ], Some field_name ->
        Some { field_name; field_type = type_expression context field_type }
      | _ -> None
    in
    let read = List.map field fields in
    if List.mem None read then unread_type () else located node (Type_record (List.filter_map Fun.id read))
  | "ty-tag-union", _, _ -> (
    match wrapped node "tags" with
    | Some tags when List.length node.children = 1 ->
      let tag (t : Flat_tree.node) =
        match (t.kind, t.children, attribute t "name") with
        | "ty", [], Some tag_name -> Some { tag_name; payload_types = [] }
        | "ty-apply", { kind = "ty"; children = []; attributes = [ ("name", tag_name) ]; _ } :: payloads, _ ->
          Some { tag_name; payload_types = List.map (type_expression context) payloads }
        | _ -> None
      in
      let read = List.map tag tags in
      if List.mem None read then unread_type () else located node (Type_tag_union (List.filter_map Fun.id read))
    | _ -> unread_type ())
  | _ -> unread_type ()

let rec pattern context (node : Flat_tree.node) : pattern =
  let unread_pattern () = unread context node Refusal.In_pattern (fun k -> Unread_pattern k) in
  match (node.kind, node.children, attribute node "raw") with
  | "p-ident", [], Some raw -> located node (Binding raw)
  | "p-underscore", [], None -> located node Wildcard
  | "p-tag", payloads, Some tag -> located node (Tag_pattern { tag; payloads = List.map (pattern context) payloads })
  | "p-single-quote", [], Some raw -> located node (Character_pattern raw)
  | "p-tuple", (_ :: _ :: _ as items), None -> located node (Tuple_pattern (List.map (pattern context) items))
  | "p-string", [ { kind = "p-string-text"; children = []; attributes = [ ("raw", text) ]; _ } ], _ ->
    located node (String_pattern text)
  | "p-string", [], _ -> located node (String_pattern "")
  | "p-alternatives", (_ :: _ :: _ as alternatives), None -> located node (Alternatives (List.map (pattern context) alternatives))
  | "p-record", fields, None ->
    let field (f : Flat_tree.node) =
      match (f.kind, f.children, attribute f "name", attribute f "rest") with
      | "field", [], Some name, Some "false" -> Some (name, located f (Binding name))
      | "field", [ bound ], Some name, Some "false" -> Some (name, pattern context bound)
      | _ -> None
    in
    let read = List.map field fields in
    if List.mem None read then unread_pattern () else located node (Record_pattern (List.filter_map Fun.id read))
  | _ -> unread_pattern ()

let binary_operator = function
  | "==" -> Some Equal
  | "!=" -> Some Not_equal
  | "<" -> Some Less
  | "<=" -> Some Less_or_equal
  | ">" -> Some Greater
  | ">=" -> Some Greater_or_equal
  | "+" -> Some Plus
  | "-" -> Some Minus
  | "*" -> Some Times
  | "and" -> Some And
  | "or" -> Some Or
  | "??" -> Some Default_on_error
  | _ -> None

let rec expression context (node : Flat_tree.node) : expression =
  let unread_expression () = unread context node Refusal.In_expression (fun k -> Unread k) in
  let raw = attribute node "raw" in
  let read = expression context in
  match (node.kind, node.children) with
  | "e-int", [] when raw <> None -> located node (Integer (Option.get raw))
  | "e-frac", [] when raw <> None -> located node (Fraction (Option.get raw))
  | "e-single-quote", [] when raw <> None -> located node (Character (Option.get raw))
  | "e-ident", [] when raw <> None -> located node (Variable (name_of (Option.get raw)))
  | "e-tag", [] when raw <> None -> located node (Tag (Option.get raw))
  | "e-string", parts ->
    let part (p : Flat_tree.node) =
      match (p.kind, p.children, attribute p "raw") with
      | "e-string-part", [], Some text -> Text text
      | _ -> Interpolation (read p)
    in
    located node (String_literal (List.map part parts))
  | "e-apply", callee :: arguments ->
    located node (Call { callee = read callee; arguments = List.map read arguments })
  | "e-method-call", _ -> (
    match (wrapped node "receiver", wrapped node "args", attribute node "method") with
    | Some [ receiver ], Some arguments, Some dotted
      when String.length dotted > 1 && dotted.[0] = '.' && List.length node.children = 2 ->
      located node
        (Method_call
           {
             receiver = read receiver;
             method_name = String.sub dotted 1 (String.length dotted - 1);
             arguments = List.map read arguments;
           })
    | _ -> unread_expression ())
  | "e-field-access", { kind = "receiver"; children = [ record ]; _ } :: (_ :: _ :: _ as segments)
    when List.for_all (fun (s : Flat_tree.node) -> s.kind = "segment" && attribute s "mode" = Some "required" && attribute s "field" <> None) segments
         && Option.is_some record.span ->
    (* `a.b.c`: nested reads, each inner one given the span its text has
       (the receiver's, then `.field` after it), so its type can be joined. *)
    let receiver_span = Option.get record.span in
    let rec nest (inner : expression) stop_column = function
      | [] -> inner
      | (s : Flat_tree.node) :: rest ->
        let field = Option.get (attribute s "field") in
        let stop_column = stop_column + 1 + String.length field in
        let span =
          if rest = [] then node.span
          else Some { receiver_span with stop = { receiver_span.stop with column = stop_column } }
        in
        nest { id = s.id; roc_kind = node.kind; span; shape = Field_access { record = inner; field } } stop_column rest
    in
    nest (read record) receiver_span.stop.column segments
  | "e-field-access", [ { kind = "receiver"; children = [ record ]; _ }; segment ] -> (
    match (segment.kind, attribute segment "mode", attribute segment "field") with
    | "segment", Some "required", Some field -> located node (Field_access { record = read record; field })
    | _ -> unread_expression ())
  | "e-binop", [ left; right ] -> (
    match Option.bind (attribute node "op") binary_operator with
    | Some operator -> located node (Binary { operator; left = read left; right = read right })
    | None -> unread_expression ())
  | "unary", [ operand ] when attribute node "value" = Some "!" -> located node (Not (read operand))
  | "unary", [ operand ] when attribute node "value" = Some "-" -> located node (Negate (read operand))
  | "e-tuple", [ inner ] -> located node (Parenthesized (read inner))
  | "e-tuple", (_ :: _ :: _ as items) -> located node (Tuple (List.map read items))
  | "e-if-then-else", [ condition; then_branch; else_branch ] ->
    located node
      (If { condition = read condition; then_branch = read then_branch; else_branch = Some (read else_branch) })
  | "e-if-without-else", [ condition; then_branch ] ->
    located node (If { condition = read condition; then_branch = read then_branch; else_branch = None })
  | "e-match", [ scrutinee; { kind = "branches"; children = branches; _ } ] ->
    let branch (b : Flat_tree.node) =
      match (b.kind, b.children) with
      | "branch", [ p; body ] -> Some { pattern = pattern context p; guard = None; body = read body }
      | "branch", [ p; { kind = "guard"; children = [ g ]; _ }; body ] ->
        Some { pattern = pattern context p; guard = Some (read g); body = read body }
      | _ -> None
    in
    let all = List.map branch branches in
    if List.mem None all then unread_expression ()
    else located node (Match { scrutinee = read scrutinee; branches = List.filter_map Fun.id all })
  | "e-lambda", [ { kind = "args"; children = parameters; _ }; body ] ->
    located node (Lambda { parameters = List.map (pattern context) parameters; body = read body })
  | "e-block", [ { kind = "statements"; children = statements; _ } ] ->
    located node (Block (List.map (statement context) statements))
  | "e-record", children ->
    let base = List.filter (fun (c : Flat_tree.node) -> c.kind = "ext") children in
    let fields = List.filter (fun (c : Flat_tree.node) -> c.kind = "field") children in
    let field (f : Flat_tree.node) =
      match (attribute f "field", f.children) with
      | Some label, [ value ] -> Some { label; value = read value }
      | Some label, [] ->
        (* `{ kind, place }`: the field's value is the variable of its name. *)
        Some { label; value = located f (Variable { qualifier = None; base = label }) }
      | _ -> None
    in
    let read_fields = List.map field fields in
    (match base with
     | ([] | [ { children = [ _ ]; _ } ])
       when List.length base + List.length fields = List.length children && not (List.mem None read_fields) ->
       let base = match base with [ { children = [ b ]; _ } ] -> Some (read b) | _ -> None in
       located node (Record { base; fields = List.filter_map Fun.id read_fields })
     | _ -> unread_expression ())
  | "e-list", items -> located node (List_literal (List.map read items))
  | "e-question-suffix", [ inner ] -> located node (Try_or_return (read inner))
  | "e-return", [ inner ] -> located node (Return_expression (read inner))
  | "e-crash", [ message ] -> located node (Crash (read message))
  | _ -> unread_expression ()

and statement context (node : Flat_tree.node) : statement =
  let read = expression context in
  match (node.kind, node.children) with
  | "s-decl", [ { kind = "p-ident"; children = []; attributes = [ ("raw", variable) ]; _ }; assigned ]
    when String.length variable > 0 && variable.[0] = '$' ->
    located node (Assign { variable; assigned = read assigned })
  | "s-decl", [ bound_to; bound ] -> located node (Let { pattern = pattern context bound_to; bound = read bound })
  | "s-var", [ initial ] when attribute node "name" <> None ->
    located node (Var { variable = Option.get (attribute node "name"); initial = read initial })
  | "s-return", [ returned ] -> located node (Return (read returned))
  | "s-while", [ condition; body ] -> located node (While { condition = read condition; body = read body })
  | "s-for", [ item; items; body ] ->
    located node (For { item = pattern context item; items = read items; body = read body })
  | "s-type-anno", [ annotation ] when attribute node "name" <> None ->
    located node
      (Annotation { annotated = Option.get (attribute node "name"); annotation = type_expression context annotation })
  | kind, _ when String.length kind > 2 && String.sub kind 0 2 = "e-" || kind = "unary" ->
    located node (Expression_statement (read node))
  | _ -> unread context node Refusal.In_statement (fun k -> Unread_statement k)

(* A type module: `Name :: [].{ declarations }`, the file's one statement. *)
let roc_module refusals (file : Flat_tree.file) =
  let context = { refusals } in
  let refuse_module node =
    ignore (unread context node Refusal.In_module (fun k -> Unread_statement k))
  in
  (* Imports name nothing the transpiler needs (a qualifier names its module);
     top-level expects are tests, counted for the module report. *)
  let top_level statements =
    List.filter (fun (s : Flat_tree.node) -> s.kind <> "s-import" && s.kind <> "s-expect") statements
  in
  let expect_count statements = List.length (List.filter (fun (s : Flat_tree.node) -> s.kind = "s-expect") statements) in
  match file.root.children with
  | [ { kind = "type-mod"; _ }; { kind = "statements"; children = statements; _ } ]
    when List.length (top_level statements) = 1 -> (
    let declaration = List.hd (top_level statements) in
    let expects = expect_count statements in
    match (declaration.kind, declaration.children) with
    | ( "s-type-decl",
        [ ({ kind = "header"; _ } as header); { kind = "ty-tag-union"; _ }; { kind = "associated"; children = items; _ } ] )
      when attribute header "name" <> None ->
      let module_name = Option.get (attribute header "name") in
      let annotations = Hashtbl.create 64 in
      let type_declarations = ref [] and definitions = ref [] and inner_expects = ref 0 in
      (* [prefix] is `Expression.` inside a nominal type's braces: its
         functions join the module's, named `Expression.is_eq`. *)
      let rec read_item prefix (item : Flat_tree.node) =
          match (item.kind, item.children) with
          | "s-expect", _ -> incr inner_expects
          | "s-type-decl", ({ kind = "header"; _ } as header) :: body :: associated
            when attribute header "name" <> None
                 && (match associated with [] | [ { kind = "associated"; _ } ] -> true | _ -> false) ->
            (* A nominal type's own functions (`Expression := [...].{ is_eq = ... }`)
               become the module's, named for the type (`Expression.is_eq`). *)
            let inner = prefix ^ Option.get (attribute header "name") ^ "." in
            List.iter (fun (a : Flat_tree.node) -> List.iter (read_item inner) a.children) associated;
            let parameters = Option.value (wrapped header "args") ~default:[] in
            type_declarations :=
              {
                type_declaration_span = item.span;
                named_for = None;
                type_name = Option.get (attribute header "name");
                type_parameters =
                  List.map
                    (fun (p : Flat_tree.node) ->
                      match (attribute p "raw", attribute p "name") with
                      | Some name, _ | None, Some name -> name
                      | None, None -> p.kind)
                    parameters;
                definition = type_expression context body;
              }
              :: !type_declarations
          | "s-type-anno", [ annotation ] when attribute item "name" <> None ->
            Hashtbl.replace annotations (prefix ^ Option.get (attribute item "name")) (type_expression context annotation)
          | "s-decl", [ { kind = "p-ident"; attributes = [ ("raw", name) ]; _ }; value ] ->
            definitions :=
              {
                definition_span = item.span;
                definition_name = prefix ^ name;
                annotation = Hashtbl.find_opt annotations (prefix ^ name);
                definition_value = expression context value;
              }
              :: !definitions
          | _ -> refuse_module item
      in
      List.iter (read_item "") items;
      Some
        {
          module_name;
          type_declarations = List.rev !type_declarations;
          definitions = List.rev !definitions;
          expects = expects + !inner_expects;
          imports =
            List.filter_map
              (fun (s : Flat_tree.node) -> if s.kind = "s-import" then attribute s "raw" else None)
              statements;
        }
    | _ ->
      refuse_module declaration;
      None)
  | _ ->
    refuse_module file.root;
    None
