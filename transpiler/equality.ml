(* Equality on demand (docs/PLAN.md): `==` on a type with no hand-written
   is_eq is a generated `<type>_is_eq`, written into the module that
   declares the type (generated/equality.ml holds those of the modules past
   their cutover, which take no new code): records field by field, unions by
   an exhaustive match, lists through `Rlist.equal ~eq:`, Bool through its
   own. Only the types the layer compares are generated, with the declared
   types their parts need. This module is also the one home of the run's
   shape matching: which declared type a checked shape is. *)

open Syntax

(* A declared type of the run, by its qualified Roc name (`Lexer.TokenKind`). *)
type declared = { qualified : string; module_name : string; declaration : type_declaration }

(* Roc's builtin type names, which no module qualifies. *)
let builtin_types = [ "U8"; "U32"; "U64"; "I64"; "F64"; "Str"; "Bool"; "Dec" ]

let declared_types (modules : roc_module list) =
  List.concat_map
    (fun (m : roc_module) ->
      List.map
        (fun (d : type_declaration) -> { qualified = m.module_name ^ "." ^ d.type_name; module_name = m.module_name; declaration = d })
        m.type_declarations)
    modules

(* A name as written in [module_name]: its own types qualified, Roc's builtin
   types and type constructors (List, Box, Try, ...) as they are. *)
let qualify ~module_name n =
  if String.contains n '.' || List.mem n builtin_types || List.mem n [ "List"; "Box"; "Try"; "Dict"; "Set" ] then n
    (* a lowercase name is a type variable, never a module's type *)
  else if String.length n > 0 && n.[0] >= 'a' && n.[0] <= 'z' then n
  else module_name ^ "." ^ n

let tags_of d = match d.declaration.definition.shape with Type_tag_union tags -> Some tags | _ -> None

(* Who owns a union or a record: the one declared type that is it, or
   several (ambiguous), or none. *)
type owner = Owned_by of string | Ambiguous of string list | Unowned

(* The one rule for which declared record owns some fields, whether the
   fields are a checked type's ([resolve]) or a written one's
   ([record_owner]): the declared records with exactly these field names
   ([names], sorted) whose field types agree with them ([types_agree], the
   caller's reading of its own kind of types). Names alone never decide: a
   record whose names match one declaration and whose types match none is
   unowned. *)
let owning_record declared ~names ~types_agree =
  let fits d =
    match d.declaration.definition.shape with
    | Type_record declared_fields -> List.sort compare (List.map (fun f -> f.field_name) declared_fields) = names && types_agree d declared_fields
    | _ -> false
  in
  match List.filter fits declared with
  | [] -> Unowned
  | [ d ] -> Owned_by d.qualified
  | many -> Ambiguous (List.map (fun d -> d.qualified) many)

(* Whether a declared payload type agrees with the checker's: names by their
   qualified names, applications part by part, a union or record the checker
   printed as its shape by the declared type it is (or narrows); only a type
   variable on either side agrees with anything. *)
let rec payload_agrees ?(declared = []) ~module_name (declared_payload : type_expression) (checked : Checked_type.t) =
  let agrees = payload_agrees ~declared ~module_name in
  match (declared_payload.shape, checked) with
  | Type_variable _, _ | _, Checked_type.Type_variable _ -> true
  | _, Checked_type.Constrained { constrained; _ } -> agrees declared_payload constrained
  | Type_name a, Checked_type.Named b -> qualify ~module_name a = b
  | Type_apply { constructor; arguments }, Checked_type.Applied { constructor = c; arguments = checked_arguments } ->
    qualify ~module_name constructor = c
    && List.length arguments = List.length checked_arguments
    && List.for_all2 agrees arguments checked_arguments
  | Type_name a, Checked_type.Tag_union { tags; _ } -> (
    match resolve declared checked with
    | Some q -> q = qualify ~module_name a
    | None -> narrowing_of declared tags = Some (qualify ~module_name a))
  | Type_name a, Checked_type.Record _ -> resolve declared checked = Some (qualify ~module_name a)
  (* an inline record payload: the same fields, each agreeing *)
  | Type_record fields, Checked_type.Record { fields = checked_fields; _ } ->
    List.length fields = List.length checked_fields
    && List.for_all
         (fun f -> match List.assoc_opt f.field_name checked_fields with Some c -> agrees f.field_type c | None -> false)
         fields
  | _ -> false

(* The one declared union a narrowed union (`[Unresolved]` of a Slot,
   `[Name(c, ...)]` of an Expression) narrows: each tag in it, with payloads
   that agree; none when no union or more than one does. *)
and narrowing_of declared (tags : (string * Checked_type.t list) list) =
  let fits d =
    match tags_of d with
    | Some declared_tags ->
      List.for_all
        (fun (tag, payloads) ->
          List.exists
            (fun (t : tag_type) ->
              t.tag_name = tag
              && List.length t.payload_types = List.length payloads
              && List.for_all2 (payload_agrees ~declared ~module_name:d.module_name) t.payload_types payloads)
            declared_tags)
        tags
    | None -> false
  in
  match List.filter fits declared with [ d ] -> Some d.qualified | _ -> None

(* The declared type a checked type is: by name, or the union (its tags and
   payloads) or record (its fields) exactly one declared type has. *)
and resolve declared (t : Checked_type.t) =
  let one fits = match List.filter fits declared with [ d ] -> Some d.qualified | _ -> None in
  match t with
  | Checked_type.Named name when List.exists (fun d -> d.qualified = name) declared -> Some name
  | Checked_type.Constrained { constrained; _ } -> resolve declared constrained
  | Checked_type.Tag_union { tags; union_is_open = false } ->
    let names = List.sort compare (List.map fst tags) in
    one (fun d ->
        match tags_of d with
        | Some declared_tags ->
          List.sort compare (List.map (fun t -> t.tag_name) declared_tags) = names
          && List.for_all
               (fun (tag, payloads) ->
                 List.exists
                   (fun (t : tag_type) ->
                     t.tag_name = tag
                     && List.length t.payload_types = List.length payloads
                     && List.for_all2 (payload_agrees ~declared ~module_name:d.module_name) t.payload_types payloads)
                   declared_tags)
               tags
        | None -> false)
  | Checked_type.Record { fields; record_is_open = false } -> (
    (* Several records may have these field names (KavaState.contracted_parameters'
       and KavaTypes.Alias's `shape`): the one whose field types agree. *)
    let types_agree d _ = payload_agrees ~declared ~module_name:d.module_name d.declaration.definition t in
    match owning_record declared ~names:(List.sort compare (List.map fst fields)) ~types_agree with
    | Owned_by q -> Some q
    | Ambiguous _ | Unowned -> None)
  | _ -> None

(* Who owns a union written in a declaration of [module_name] (its tags and
   their payload types): the one declared union of the same tags and
   payload types, or several (ambiguous), or none. *)

(* A type expression as text, its names qualified by the module it is written
   in: two written types are the same when their keys are. *)
let rec type_key ~module_name (t : type_expression) =
  match t.shape with
  | Type_name n -> qualify ~module_name n
  | Type_apply { constructor; arguments } ->
    qualify ~module_name constructor ^ "(" ^ String.concat ", " (List.map (type_key ~module_name) arguments) ^ ")"
  | Type_variable v -> "'" ^ v
  | Type_function { parameters; result } ->
    String.concat ", " (List.map (type_key ~module_name) parameters) ^ " -> " ^ type_key ~module_name result
  | Type_record fields -> "{" ^ String.concat ", " (List.map (fun f -> f.field_name ^ ": " ^ type_key ~module_name f.field_type) fields) ^ "}"
  | Type_tag_union tags -> "[" ^ String.concat ", " (List.map (fun t -> t.tag_name ^ "(" ^ String.concat ", " (List.map (type_key ~module_name) t.payload_types) ^ ")") tags) ^ "]"
  | Type_tuple items -> "(" ^ String.concat ", " (List.map (type_key ~module_name) items) ^ ")"
  | Unread_type k -> "?" ^ k

(* A union's identity: its tags and their payload types, in any order. *)
let union_key ~module_name (tags : tag_type list) =
  List.sort compare (List.map (fun (t : tag_type) -> t.tag_name ^ "(" ^ String.concat ", " (List.map (type_key ~module_name) t.payload_types) ^ ")") tags)

let union_owner declared ~module_name (tags : tag_type list) =
  let wanted = union_key ~module_name tags in
  let fits d = match tags_of d with Some declared_tags -> union_key ~module_name:d.module_name declared_tags = wanted | None -> false in
  match List.filter fits declared with
  | [] -> Unowned
  | [ d ] -> Owned_by d.qualified
  | many -> Ambiguous (List.map (fun d -> d.qualified) many)

(* Who owns a record written in a declaration of [module_name] (its field
   names and their types), as [union_owner] for a union: the one declared
   record of the same fields, or several, or none. *)
let record_owner declared ~module_name (fields : record_field_type list) =
  let key_of ~module_name (fields : record_field_type list) =
    List.sort compare (List.map (fun f -> f.field_name ^ ": " ^ type_key ~module_name f.field_type) fields)
  in
  let wanted = key_of ~module_name fields in
  let types_agree d declared_fields = key_of ~module_name:d.module_name declared_fields = wanted in
  owning_record declared ~names:(List.sort compare (List.map (fun f -> f.field_name) fields)) ~types_agree

(* The generated function's name: `token_kind_is_eq` for Lexer.TokenKind. *)
let function_name qualified =
  let base =
    match String.rindex_opt qualified '.' with
    | Some at -> String.sub qualified (at + 1) (String.length qualified - at - 1)
    | None -> qualified
  in
  Names.snake_case base ^ "_is_eq"

(* Where generated code goes: a generated module's text, or equality.ml. *)
type place = Module of string | Equality_module

(* How code in [from] refers to a type's derived equality: its declaring
   module's, or equality.ml's for a module past its cutover. *)
(* A derived equality's provenance (Provenance.Module_value), as its
   binder and its unqualified reads both carry it. *)
let provenance qualified = Provenance.Module_value (qualified ^ ".derived_is_eq")

let reference ~cut_over ~from names qualified =
  let roc_module = String.sub qualified 0 (String.index qualified '.') in
  match from with
  | Equality_module -> Provenance.emit ~provenance:(provenance qualified) (function_name qualified)
  | Module m when List.mem roc_module cut_over -> ignore m; Provenance.emit ~provenance:(provenance qualified) ("Equality." ^ function_name qualified)
  | Module m when m = roc_module -> Provenance.emit ~provenance:(provenance qualified) (function_name qualified)
  | Module _ -> Provenance.emit ~provenance:(provenance qualified) (Names.ocaml_module names roc_module ^ "." ^ function_name qualified)

(* ---- `=` for derived equality (the owner's decision 2) ----

   OCaml's structural `=` replaces a derived `<type>_is_eq` only where it
   is provably Roc's derived equality. `structural_refusal` is the one
   rule, and `decide_structural` the one entry, run once a run over the
   compared types (main.ml). A declared type is structural when every part
   of it is:
   - U8, U32, U64, I64, Str and Bool: the library's is_eq is `=` on int,
     string and bool (roc_builtins/);
   - F64: F64.is_eq is IEEE `=` (roc_builtins/f64.ml), and `=` on a float inside a
     value is IEEE too (nan equals nothing, -0.0 equals 0.0);
   - List(item) and Box(item), item structural: an Rlist's shape is its
     length's alone (roc_builtins/rlist.ml, built by appends from empty; test_roc
     holds two lists built differently `=`), so `=` is Rlist.equal ~eq:`=`;
   - a record or a union of the run, each field or payload structural
     (a recursive type is checked once).
   Refused, with why: a type with a hand-written is_eq (names.txt), which
   `=` would skip; a function (`=` raises); a type variable; a type of a
   cut-over module (its OCaml is hand-owned, and its Roc declaration
   doesn't prove the OCaml has no other field); anything else (Dict, Set,
   Dec, Try: no rule). The string builders never reach a compared type
   (main.ml's builders_for keeps every compared type's Str a Str), so no
   Rbuilder, which `=` raises on, is ever inside one. *)
let rec structural_refusal ~cut_over names declared ?(seen = []) qualified =
  if List.mem qualified seen then None
  else
    match List.find_opt (fun d -> d.qualified = qualified) declared with
    | None -> Some (qualified ^ " is no declared type of the run")
    | Some _ when Names.is_renamed names (qualified ^ ".is_eq") ->
      (* The compared type itself or a part: one rule. *)
      Some (qualified ^ " has a hand-written is_eq, which `=` would skip")
    | Some d when List.mem d.module_name cut_over ->
      Some (qualified ^ " is a cut-over module's type, whose OCaml is hand-owned: its Roc declaration doesn't prove `=`")
    | Some d ->
      let module_name = d.module_name in
      let seen = qualified :: seen in
      let rec part (t : type_expression) =
        match t.shape with
        | Type_name ("U8" | "U32" | "U64" | "I64" | "F64" | "Str" | "Bool") -> None
        | Type_name n -> structural_refusal ~cut_over names declared ~seen (qualify ~module_name n)
        | Type_apply { constructor = "List" | "Box"; arguments = [ item ] } -> part item
        | Type_function _ -> Some ("it holds a function (" ^ type_key ~module_name t ^ "), which `=` raises on")
        | Type_variable v -> Some ("it holds the type variable " ^ v ^ ", whose equality is its use's")
        | Type_record fields -> List.find_map (fun f -> part f.field_type) fields
        | Type_tuple items -> List.find_map part items
        | Type_tag_union tags -> List.find_map (fun (g : tag_type) -> List.find_map part g.payload_types) tags
        | Type_apply _ | Unread_type _ -> Some ("it holds " ^ type_key ~module_name t ^ ", which no rule proves")
      in
      Option.map (fun why -> if String.starts_with ~prefix:qualified why then why else qualified ^ ": " ^ why) (part d.declaration.definition)

(* The compared types' equality, decided once for the run: those [`=`]
   writes, and those that keep a derived `_is_eq`, each with why. *)
type structural = { structural_types : string list; derived_kept : (string * string) list }

let decide_structural ~cut_over names declared compared =
  List.fold_left
    (fun t q ->
      match structural_refusal ~cut_over names declared q with
      | None -> { t with structural_types = t.structural_types @ [ q ] }
      | Some why -> { t with derived_kept = t.derived_kept @ [ (q, why) ] })
    { structural_types = []; derived_kept = [] }
    compared

(* OCaml's `=` as a function, where an equality is passed or applied. *)
let structural_equality = "( = )"

(* A declared type's hand-written is_eq, named in names.txt
   (`Lexer.TokenKind.is_eq token_kind_is_eq`), as code calls it
   (`Lexer.token_kind_is_eq`): the one answer for a type written in a
   declaration (equality_of) and for a checked type (translate.ml's
   derived_equality). No derived equality is generated for such a type. *)
let hand_written names q =
  let key = q ^ ".is_eq" in
  if Names.is_renamed names key then
    let roc_module = String.sub q 0 (String.index q '.') in
    Some (Provenance.emit ~provenance:(Provenance.Module_value key) (Names.ocaml_module names roc_module ^ "." ^ fst (Names.value names key)))
  else None

(* The equality code in [from] uses for a type written in [module_name]'s
   declarations: the library's, a hand-written is_eq named in names.txt,
   `=` for a [structural] type, or a derived one, which joins [refs] (the
   derived ones this one calls). *)
let rec equality_of ?(structural = []) ~cut_over ~from names ~module_name ~refs declared (t : type_expression) =
  let equality_of = equality_of ~structural ~cut_over ~from names ~module_name ~refs declared in
  match t.shape with
  | Type_name ("U8" | "U32" | "U64" | "I64" | "F64" as number) -> Some (number ^ ".is_eq")
  | Type_name "Str" -> Some "Rstr.is_eq"
  | Type_name "Bool" -> Some "Bool.equal"
  | Type_name n ->
    let q = qualify ~module_name n in
    if hand_written names q <> None then hand_written names q
    else if List.mem q structural then Some structural_equality
    else if List.exists (fun d -> d.qualified = q) declared then begin
      if not (List.mem q !refs) then refs := !refs @ [ q ];
      Some (reference ~cut_over ~from names q)
    end
    else None
  | Type_apply { constructor = "List"; arguments = [ item ] } -> Option.map (fun eq -> "(Rlist.equal ~eq:" ^ eq ^ ")") (equality_of item)
  | Type_apply { constructor = "Box"; arguments = [ boxed ] } -> equality_of boxed
  | Type_tuple [ first; second ] -> (
    (* A pair: each item by its own equality (roc_builtins/rtuple.ml); another arity has none. *)
    match (equality_of first, equality_of second) with
    | Some eq1, Some eq2 -> Some ("(Rtuple.equal2 ~eq1:" ^ eq1 ^ " ~eq2:" ^ eq2 ^ ")")
    | _ -> None)
  | _ -> None

let ( let* ) = Option.bind

let all xs = if List.mem None xs then None else Some (List.filter_map Fun.id xs)

(* One derived function's text with the derived equalities it calls, or
   none when a part has no equality. *)
let function_text ?structural ~cut_over ~from names declared d =
  let module_name = d.module_name in
  let refs = ref [] in
  (* In its own module a type and its constructors need no qualifier. *)
  let qualifier = if from = Module module_name then "" else Names.ocaml_module names module_name ^ "." in
  let path = qualifier ^ Names.type_name names d.declaration.type_name in
  let eq t = equality_of ?structural ~cut_over ~from names ~module_name ~refs declared t in
  let field_name field =
    let key = d.qualified ^ ":" ^ field in
    if Names.is_renamed names key then fst (Names.value names key) else fst (Names.value names field)
  in
  let constructor tag =
    let key = d.qualified ^ ":" ^ tag in
    qualifier ^ if Names.is_renamed names key then fst (Names.value names key) else Names.constructor names tag
  in
  let a = Provenance.generated "a" and b = Provenance.generated "b" in
  let body =
    match d.declaration.definition.shape with
    | Type_record fields ->
      let* parts =
        all
          (List.map
             (fun f ->
               let name = field_name f.field_name in
               Option.map (fun e -> Printf.sprintf "%s %s.%s %s.%s" e a.read name b.read name) (eq f.field_type))
             fields)
      in
      Some (if parts = [] then "true" else String.concat "\n&& " parts)
    | Type_tag_union tags ->
      let case (t : tag_type) =
        let c = constructor t.tag_name in
        match t.payload_types with
        | [] -> Some (Printf.sprintf "| %s, %s -> true" c c)
        | [ { shape = Type_record fields; _ } ] ->
          let x = Provenance.generated "x" and y = Provenance.generated "y" in
          let* parts =
            all
              (List.map (fun f -> Option.map (fun e -> Printf.sprintf "%s %s.%s %s.%s" e x.read f.field_name y.read f.field_name) (eq f.field_type)) fields)
          in
          Some (Printf.sprintf "| %s %s, %s %s -> %s" c x.binder c y.binder (if parts = [] then "true" else String.concat " && " parts))
        | payloads ->
          let* equalities = all (List.map eq payloads) in
          let named prefix = List.mapi (fun i _ -> Provenance.generated (Printf.sprintf "%s%d" prefix (i + 1))) payloads in
          let xs = named "x" and ys = named "y" in
          let tuple (names : Provenance.generated list) = "(" ^ String.concat ", " (List.map (fun (n : Provenance.generated) -> n.binder) names) ^ ")" in
          Some
            (Printf.sprintf "| %s %s, %s %s -> %s" c (tuple xs) c (tuple ys)
               (String.concat " && "
                  (List.mapi (fun i e -> Printf.sprintf "%s %s %s" e (List.nth xs i).Provenance.read (List.nth ys i).Provenance.read) equalities)))
      in
      let* cases = all (List.map case tags) in
      let catch_all = if List.length tags > 1 then [ "| _ -> false" ] else [] in
      Some (Printf.sprintf "match (%s, %s) with\n" a.read b.read ^ String.concat "\n" (cases @ catch_all))
    | _ -> None
  in
  Option.map
    (fun body ->
      ( Printf.sprintf "%s (%s : %s) (%s : %s) =\n%s"
          (Provenance.emit ~provenance:(provenance d.qualified) (function_name d.qualified))
          a.binder path b.binder path body,
        !refs ))
    body

(* Every declared type whose derived equality the layer needs: [roots] and
   what their parts need; Error of the types it can't derive (undeclared,
   or a part with no equality). *)
let closure names declared roots =
  let wanted = ref roots in
  let finished = Hashtbl.create 16 in
  let failed = ref [] in
  let rec loop () =
    match List.find_opt (fun q -> not (Hashtbl.mem finished q)) !wanted with
    | None -> ()
    | Some q ->
      Hashtbl.replace finished q ();
      (match List.find_opt (fun d -> d.qualified = q) declared with
       | None -> failed := !failed @ [ q ]
       | Some d -> (
         match function_text ~cut_over:[] ~from:Equality_module names declared d with
         | Some (_, refs) -> List.iter (fun r -> if not (List.mem r !wanted) then wanted := !wanted @ [ r ]) refs
         | None -> failed := !failed @ [ q ]));
      loop ()
  in
  loop ();
  if !failed = [] then Ok !wanted else Error !failed

(* The derived equalities [from] holds (the needed types it declares, or for
   equality.ml those of the modules past their cutover), as one `let ...
   and ...`, `let rec` only when one of them calls one of the group. *)
let held_in ~cut_over ~from q =
  let roc_module = String.sub q 0 (String.index q '.') in
  match from with Equality_module -> List.mem roc_module cut_over | Module m -> roc_module = m

let functions_text ?(structural = []) ~cut_over ~from names declared needed =
  let own = List.filter (fun q -> held_in ~cut_over ~from q && not (List.mem q structural)) needed in
  let texts =
    List.filter_map
      (fun q ->
        Option.bind (List.find_opt (fun d -> d.qualified = q) declared) (fun d -> function_text ~structural ~cut_over ~from names declared d))
      own
  in
  let recursive = List.exists (fun (_, refs) -> List.exists (fun r -> List.mem r own) refs) texts in
  match texts with
  | [] -> None
  | (first, _) :: rest ->
    Some ((if recursive then "let rec " else "let ") ^ first ^ String.concat "" (List.map (fun (t, _) -> "\n\nand " ^ t) rest))

(* The declared types of [modules] (main.ml gives each module's environment
   those of the modules it sees: itself and those it imports, directly or
   through others), so a twin shape a module it never imports declares
   (Compile.program_error beside Inspect.line_of_error, both
   `[Unsupported(Str)]`, for a tag of ValueRules; Edits.order_of_result
   beside Inspect's `[After, Before, Same]`) is never a candidate. *)
let declared_in ~modules declared = List.filter (fun d -> List.mem d.module_name modules) declared

(* The declared types a module may name: its own and those of the modules it
   imports. Ownership of a shape follows the import order, so naming never
   makes a module depend on one that depends on it. *)
let visible_to (m : roc_module) declared =
  List.filter (fun d -> d.module_name = m.module_name || List.mem d.module_name m.imports) declared
