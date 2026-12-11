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
  | "ty-tuple", (_ :: _ :: _ as items), _ -> located node (Type_tuple (List.map (type_expression context) items))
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
  | "p-int", [], Some raw -> located node (Integer_pattern raw)
  | "p-as", [ inner ], None when attribute node "name" <> None ->
    located node (As_pattern { inner = pattern context inner; name = Option.get (attribute node "name") })
  | "p-tuple", (_ :: _ :: _ as items), None -> located node (Tuple_pattern (List.map (pattern context) items))
  | "p-list", items, None when List.for_all (fun (i : Flat_tree.node) -> i.kind <> "p-list-rest") items ->
    located node (List_pattern (List.map (pattern context) items))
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
    (* An open pattern, `{ class, .. }`: its `..` (a last field with no name,
       binding nothing) reads as nothing. Every record pattern the
       translation writes is OCaml's open `{ f = p; _ }` already, which
       matches exactly the values Roc's open pattern matches. `{ .. }`
       alone names no field and stays unread: it would read as `{}`, unit. *)
    let fields =
      match List.rev fields with
      | { kind = "field"; children = []; attributes; _ } :: (_ :: _ as before)
        when List.assoc_opt "rest" attributes = Some "true" && List.assoc_opt "name" attributes = None ->
        List.rev before
      | _ -> fields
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
  | "/" -> Some Divide
  | "//" -> Some Divide_truncated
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
  | "e-typed-int", [] when raw <> None && attribute node "type" <> None ->
    (* `1.U64`: its digits; the checker's type at its span says which type. *)
    located node (Integer (Option.get raw))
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
  (* `crash why` as a statement (a block's last, for one): the crash read as
     the statement's expression, as an `e-` statement is. *)
  | "s-crash", [ message ] -> located node (Expression_statement (located node (Crash (read message))))
  | "s-while", [ condition; body ] -> located node (While { condition = read condition; body = read body })
  | "s-for", [ item; items; body ] ->
    located node (For { item = pattern context item; items = read items; body = read body })
  | "s-type-anno", [ annotation ] when attribute node "name" <> None ->
    located node
      (Annotation { annotated = Option.get (attribute node "name"); annotation = type_expression context annotation })
  | kind, _ when String.length kind > 2 && String.sub kind 0 2 = "e-" || kind = "unary" ->
    located node (Expression_statement (read node))
  | _ -> unread context node Refusal.In_statement (fun k -> Unread_statement k)

(* The module an import names: `import js.Lexer` (Lexer of the package
   `js`, kava's import of the front end) is Lexer, as the code qualifies it. *)
let imported_module raw =
  match String.index_opt raw '.' with
  | Some at when at > 0 && raw.[0] >= 'a' && raw.[0] <= 'z' -> String.sub raw (at + 1) (String.length raw - at - 1)
  | _ -> raw

(* Every name a pattern binds, at any depth. *)
let rec bound_names (p : pattern) =
  match p.shape with
  | Binding name -> [ name ]
  | Tag_pattern { payloads = items; _ } | Tuple_pattern items | List_pattern items | Alternatives items -> List.concat_map bound_names items
  | Record_pattern fields -> List.concat_map (fun (_, bound) -> bound_names bound) fields
  | As_pattern { inner; name } -> name :: bound_names inner
  | Wildcard | Character_pattern _ | String_pattern _ | Integer_pattern _ | Unread_pattern _ -> []

(* Every name the expression's patterns bind: lambda parameters, `=`,
   branches and `for` items. *)
let rec expression_bindings (e : expression) =
  let own =
    match e.shape with
    | Lambda { parameters; _ } -> List.concat_map bound_names parameters
    | Match { branches; _ } -> List.concat_map (fun (b : branch) -> bound_names b.pattern) branches
    | Block statements ->
      List.concat_map
        (fun (s : statement) ->
          (match s.shape with
           | Let { pattern; _ } | For { item = pattern; _ } -> bound_names pattern
           | _ -> [])
          @ List.concat_map expression_bindings (statement_parts s))
        statements
    | _ -> []
  in
  own @ List.concat_map expression_bindings (parts e)

(* [e] with each unqualified read of a name in [private_names] qualified by
   [module_name]: a file-level definition (after the module's `.{ }`) is read
   as one of the module's own, as `Module.name` reads one inside the braces. *)
let rec qualified_privates module_name private_names (e : expression) : expression =
  let again = qualified_privates module_name private_names in
  let again_statement (s : statement) : statement =
    let shape =
      match s.shape with
      | Let r -> Let { r with bound = again r.bound }
      | Var r -> Var { r with initial = again r.initial }
      | Assign r -> Assign { r with assigned = again r.assigned }
      | Return r -> Return (again r)
      | While { condition; body } -> While { condition = again condition; body = again body }
      | For r -> For { r with items = again r.items; body = again r.body }
      | Expression_statement r -> Expression_statement (again r)
      | (Annotation _ | Unread_statement _) as unchanged -> unchanged
    in
    { s with shape }
  in
  let shape =
    match e.shape with
    | Variable { qualifier = None; base } when List.mem base private_names -> Variable { qualifier = Some module_name; base }
    | (Integer _ | Fraction _ | Character _ | Variable _ | Tag _ | Unread _) as unchanged -> unchanged
    | String_literal pieces -> String_literal (List.map (function Text t -> Text t | Interpolation i -> Interpolation (again i)) pieces)
    | Call { callee; arguments } -> Call { callee = again callee; arguments = List.map again arguments }
    | Method_call r -> Method_call { r with receiver = again r.receiver; arguments = List.map again r.arguments }
    | Field_access r -> Field_access { r with record = again r.record }
    | Binary r -> Binary { r with left = again r.left; right = again r.right }
    | Not i -> Not (again i)
    | Negate i -> Negate (again i)
    | Tuple items -> Tuple (List.map again items)
    | Parenthesized i -> Parenthesized (again i)
    | If { condition; then_branch; else_branch } ->
      If { condition = again condition; then_branch = again then_branch; else_branch = Option.map again else_branch }
    | Match { scrutinee; branches } ->
      Match
        {
          scrutinee = again scrutinee;
          branches = List.map (fun (b : branch) -> { b with guard = Option.map again b.guard; body = again b.body }) branches;
        }
    | Lambda r -> Lambda { r with body = again r.body }
    | Block statements -> Block (List.map again_statement statements)
    | Record { base; fields } -> Record { base = Option.map again base; fields = List.map (fun f -> { f with value = again f.value }) fields }
    | List_literal items -> List_literal (List.map again items)
    | Try_or_return i -> Try_or_return (again i)
    | Return_expression i -> Return_expression (again i)
    | Crash i -> Crash (again i)
  in
  { e with shape }

(* [t] with each unqualified file-level type name qualified by [module_name]. *)
let rec qualified_private_types module_name private_types (t : type_expression) : type_expression =
  let again = qualified_private_types module_name private_types in
  let qualify name = if List.mem name private_types then module_name ^ "." ^ name else name in
  let shape =
    match t.shape with
    | Type_name name -> Type_name (qualify name)
    | Type_apply { constructor; arguments } -> Type_apply { constructor = qualify constructor; arguments = List.map again arguments }
    | Type_function { parameters; result } -> Type_function { parameters = List.map again parameters; result = again result }
    | Type_record fields -> Type_record (List.map (fun f -> { f with field_type = again f.field_type }) fields)
    | Type_tag_union tags -> Type_tag_union (List.map (fun t -> { t with payload_types = List.map again t.payload_types }) tags)
    | Type_tuple items -> Type_tuple (List.map again items)
    | (Type_variable _ | Unread_type _) as unchanged -> unchanged
  in
  { t with shape }

(* A type module: `Name :: [].{ declarations }`, the file's first statement,
   then any file-level definitions, types and annotations: the module's
   private ones, read as its own (each unqualified read of one qualified). *)
(* Whether a declaration is `Name : ...` (an alias) or `Name := ...` /
   `Name :: ...` (a type of its own). Roc's printer leaves the kind out of
   the tree, so it is read from [source] (the file's lines), between the
   header's end and the body's start; anything else there stops the run. *)
let type_kind ~source ~path (header : Flat_tree.node) (body : Flat_tree.node) =
  match (header.span, body.span) with
  | Some h, Some b ->
    let line n = if n >= 1 && n <= Array.length source then source.(n - 1) else Tool_output.malformed "%s has no line %d" path n in
    let piece n ~from ~until =
      let text = line n in
      let until = min until (String.length text) in
      if from > until then "" else String.sub text from (until - from)
    in
    let between =
      if h.stop.line = b.start.line then piece h.stop.line ~from:(h.stop.column - 1) ~until:(b.start.column - 1)
      else
        String.concat " "
          (piece h.stop.line ~from:(h.stop.column - 1) ~until:max_int
           :: List.init (b.start.line - h.stop.line - 1) (fun i -> line (h.stop.line + 1 + i))
          @ [ piece b.start.line ~from:0 ~until:(b.start.column - 1) ])
    in
    (match String.trim between with
     | ":" -> Alias
     | ":=" | "::" -> Nominal
     | other -> Tool_output.malformed "%s:%d: a type declaration's header and body are split by %S, not `:`, `:=` or `::`" path h.stop.line other)
  | _ -> Tool_output.malformed "%s: a type declaration with no span: whether it is `:` or `:=` can't be read" path

let roc_module refusals ~source (file : Flat_tree.file) =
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
  | [ { kind = "type-mod"; _ }; { kind = "statements"; children = statements; _ } ] when top_level statements <> [] -> (
    let declaration = List.hd (top_level statements) and file_level = List.tl (top_level statements) in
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
                type_kind = type_kind ~source ~path:file.path header body;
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
      let inside_types = List.map (fun (d : type_declaration) -> d.type_name) !type_declarations
      and inside_definitions = List.map (fun (d : definition) -> d.definition_name) !definitions in
      List.iter (read_item "") file_level;
      (* The file-level names: what was read after the braces' items. *)
      let private_types =
        List.filter (fun n -> not (List.mem n inside_types)) (List.map (fun (d : type_declaration) -> d.type_name) !type_declarations)
      and private_names =
        List.filter (fun n -> not (List.mem n inside_definitions)) (List.map (fun (d : definition) -> d.definition_name) !definitions)
      in
      (* A private name a pattern also binds would make an unqualified read
         ambiguous to this rewrite: refused, never guessed. *)
      List.iter
        (fun (d : definition) ->
          List.iter
            (fun name ->
              if List.mem name private_names then
                Refusal.refuse context.refusals (Refusal.Private_name_bound name) d.definition_value)
            (List.sort_uniq compare (expression_bindings d.definition_value)))
        !definitions;
      let definitions =
        List.rev_map
          (fun (d : definition) ->
            {
              d with
              definition_value = qualified_privates module_name private_names d.definition_value;
              annotation = Option.map (qualified_private_types module_name private_types) d.annotation;
            })
          !definitions
      and type_declarations =
        List.rev_map
          (fun (d : type_declaration) -> { d with definition = qualified_private_types module_name private_types d.definition })
          !type_declarations
      in
      Some
        {
          module_name;
          type_declarations;
          definitions;
          expects = expects + !inner_expects;
          imports =
            List.filter_map
              (fun (s : Flat_tree.node) -> if s.kind = "s-import" then Option.map imported_module (attribute s "raw") else None)
              statements;
        }
    | _ ->
      refuse_module declaration;
      None)
  | _ ->
    refuse_module file.root;
    None
