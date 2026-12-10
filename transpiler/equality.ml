(* Equality on demand (docs/PLAN.md): `==` on a type with no hand-written
   is_eq is a generated `<type>_is_eq`, written into the module that
   declares the type (generated/equality.ml holds those of the modules past
   their cutover, which take no new code): records field by field, unions by
   an exhaustive match, lists through `Rlist.equal ~eq:`, Bool through its
   own. Only the types the layer compares are generated, with the declared
   types their parts need. *)

open Syntax

(* A declared type of the run, by its qualified Roc name (`Lexer.TokenKind`). *)
type declared = { qualified : string; module_name : string; declaration : type_declaration }

(* Whether a declared payload type agrees with the checker's: names compared
   when both are names (a declared unqualified name is its module's). *)

let declared_types (modules : roc_module list) =
  List.concat_map
    (fun (m : roc_module) ->
      List.map
        (fun (d : type_declaration) -> { qualified = m.module_name ^ "." ^ d.type_name; module_name = m.module_name; declaration = d })
        m.type_declarations)
    modules

(* The declared type a checked type is: by name, or the union or record
   shape exactly one declared type has. *)
let rec payload_agrees ?(declared = []) ~module_name (declared_payload : type_expression) (checked : Checked_type.t) =
  let qualify n =
    if String.contains n '.' || List.mem n [ "U8"; "U32"; "U64"; "I64"; "F64"; "Str"; "Bool"; "Dec" ] then n
    else module_name ^ "." ^ n
  in
  match (declared_payload.shape, checked) with
  | Type_name a, Checked_type.Named b -> qualify a = b
  (* a union payload the checker printed as its shape: the declared union it is *)
  | Type_name a, Checked_type.Tag_union { tags; _ } when declared <> [] -> (
    match resolve declared checked with
    | Some q -> q = qualify a
    | None -> (
      (* narrowed (`[Unresolved]` for a Slot): its tags are among the declared union's *)
      match List.find_opt (fun d -> d.qualified = qualify a) declared with
      | Some { declaration = { definition = { shape = Type_tag_union declared_tags; _ }; _ }; _ } ->
        List.for_all (fun (tag, _) -> List.exists (fun (t : tag_type) -> t.tag_name = tag) declared_tags) tags
      | _ -> false))
  | Type_name a, Checked_type.Record _ when declared <> [] -> resolve declared checked = Some (qualify a)
  | _ -> true

and resolve declared (t : Checked_type.t) =
  let payload_agrees = payload_agrees ~declared in
  let one fits = match List.filter fits declared with [ d ] -> Some d.qualified | _ -> None in
  match t with
  | Checked_type.Named name when List.exists (fun d -> d.qualified = name) declared -> Some name
  | Checked_type.Tag_union { tags; union_is_open = false } ->
    let names = List.sort compare (List.map fst tags) in
    one (fun d ->
        match d.declaration.definition.shape with
        | Type_tag_union declared_tags ->
          List.sort compare (List.map (fun t -> t.tag_name) declared_tags) = names
          (* and each payload agrees where both name a builtin: Named(Str) is not Named(U64) *)
          && List.for_all
               (fun (tag, payloads) ->
                 List.exists
                   (fun (t : tag_type) ->
                     t.tag_name = tag
                     && List.length t.payload_types = List.length payloads
                     && List.for_all2 (payload_agrees ~module_name:d.module_name) t.payload_types payloads)
                   declared_tags)
               tags
        | _ -> false)
  | Checked_type.Record { fields; record_is_open = false } ->
    let names = List.sort compare (List.map fst fields) in
    one (fun d ->
        match d.declaration.definition.shape with
        | Type_record declared_fields -> List.sort compare (List.map (fun f -> f.field_name) declared_fields) = names
        | _ -> false)
  | _ -> None

(* The generated function's name: `token_kind_is_eq` for Lexer.TokenKind. *)
let function_name qualified =
  let base =
    match String.rindex_opt qualified '.' with
    | Some at -> String.sub qualified (at + 1) (String.length qualified - at - 1)
    | None -> qualified
  in
  Names.snake_case base ^ "_is_eq"

let ocaml_module roc_module = String.capitalize_ascii (Names.snake_case roc_module)

(* Where a derived equality lives: its declaring module's text, or
   equality.ml for a module past its cutover; [from] is the module whose
   code refers to it. *)
let reference ~cut_over ~from qualified =
  let roc_module = String.sub qualified 0 (String.index qualified '.') in
  if List.mem roc_module cut_over then (if from = "equality" then "" else "Equality.") ^ function_name qualified
  else if roc_module = from then function_name qualified
  else ocaml_module roc_module ^ "." ^ function_name qualified

(* The equality generated code uses for a type written in [module_name]'s
   declarations: the library's, a hand-written is_eq named in names.txt, or
   a derived one, which then joins [wanted]. [from] is where the code goes. *)
let rec equality_of ?(cut_over = []) ?(from = "") names ~module_name ~wanted declared (t : type_expression) =
  let equality_of = equality_of ~cut_over ~from in
  let qualify n = if String.contains n '.' then n else module_name ^ "." ^ n in
  match t.shape with
  | Type_name ("U8" | "U32" | "U64" | "I64" | "F64" as number) -> Some (number ^ ".is_eq")
  | Type_name "Str" -> Some "Rstr.is_eq"
  | Type_name "Bool" -> Some "Bool.equal"
  | Type_name n ->
    let q = qualify n in
    let hand_written = q ^ ".is_eq" in
    if Names.is_renamed names hand_written then
      let roc_module = String.sub q 0 (String.index q '.') in
      Some (ocaml_module roc_module ^ "." ^ fst (Names.value names hand_written))
    else if List.exists (fun d -> d.qualified = q) declared then begin
      if not (List.mem q !wanted) then wanted := !wanted @ [ q ];
      Some (if from = "" then function_name q else reference ~cut_over ~from q)
    end
    else None
  | Type_apply { constructor = "List"; arguments = [ item ] } ->
    Option.map (fun eq -> "(Rlist.equal ~eq:" ^ eq ^ ")") (equality_of names ~module_name ~wanted declared item)
  | Type_apply { constructor = "Box"; arguments = [ boxed ] } -> equality_of names ~module_name ~wanted declared boxed
  | _ -> None

let ( let* ) = Option.bind

let all xs = if List.mem None xs then None else Some (List.filter_map Fun.id xs)

(* One derived function's text, or none when a part has no equality. *)
let function_text ?(cut_over = []) ?(from = "") names ~wanted declared d =
  let module_name = d.module_name in
  (* In its own module a type and its constructors need no qualifier. *)
  let qualifier = if from = module_name then "" else ocaml_module module_name ^ "." in
  let path = qualifier ^ Names.type_name names d.declaration.type_name in
  let eq t = equality_of ~cut_over ~from names ~module_name ~wanted declared t in
  let field_name field =
    let key = d.qualified ^ ":" ^ field in
    if Names.is_renamed names key then fst (Names.value names key) else fst (Names.value names field)
  in
  let constructor tag =
    let key = d.qualified ^ ":" ^ tag in
    qualifier ^ if Names.is_renamed names key then fst (Names.value names key) else Names.constructor names tag
  in
  let body =
    match d.declaration.definition.shape with
    | Type_record fields ->
      let* parts =
        all
          (List.map
             (fun f ->
               let name = field_name f.field_name in
               Option.map (fun e -> Printf.sprintf "%s a.%s b.%s" e name name) (eq f.field_type))
             fields)
      in
      Some (if parts = [] then "true" else String.concat "\n&& " parts)
    | Type_tag_union tags ->
      let case (t : tag_type) =
        let c = constructor t.tag_name in
        match t.payload_types with
        | [] -> Some (Printf.sprintf "| %s, %s -> true" c c)
        | [ { shape = Type_record fields; _ } ] ->
          let* parts =
            all
              (List.map (fun f -> Option.map (fun e -> Printf.sprintf "%s x.%s y.%s" e f.field_name f.field_name) (eq f.field_type)) fields)
          in
          Some (Printf.sprintf "| %s x, %s y -> %s" c c (if parts = [] then "true" else String.concat " && " parts))
        | payloads ->
          let* equalities = all (List.map eq payloads) in
          let tuple prefix = "(" ^ String.concat ", " (List.mapi (fun i _ -> Printf.sprintf "%s%d" prefix (i + 1)) payloads) ^ ")" in
          Some
            (Printf.sprintf "| %s %s, %s %s -> %s" c (tuple "x") c (tuple "y")
               (String.concat " && " (List.mapi (fun i e -> Printf.sprintf "%s x%d y%d" e (i + 1) (i + 1)) equalities)))
      in
      let* cases = all (List.map case tags) in
      let catch_all = if List.length tags > 1 then [ "| _ -> false" ] else [] in
      Some ("match (a, b) with\n" ^ String.concat "\n" (cases @ catch_all))
    | _ -> None
  in
  Option.map (fun body -> Printf.sprintf "%s (a : %s) (b : %s) =\n%s" (function_name d.qualified) path path body) body

(* generated/equality.ml's text for [roots] and what their parts need: Ok of
   the text (none when nothing is compared), or Error of the types it can't
   derive. *)
let module_text names declared roots =
  let wanted = ref roots in
  let finished = Hashtbl.create 16 in
  let texts = ref [] and failed = ref [] in
  let rec loop () =
    match List.find_opt (fun q -> not (Hashtbl.mem finished q)) !wanted with
    | None -> ()
    | Some q ->
      Hashtbl.replace finished q ();
      (match List.find_opt (fun d -> d.qualified = q) declared with
       | None -> failed := q :: !failed
       | Some d -> (
         match function_text names ~wanted declared d with Some t -> texts := t :: !texts | None -> failed := q :: !failed));
      loop ()
  in
  loop ();
  match (List.rev !texts, !failed) with
  | [], [] -> Ok None
  | first :: rest, [] ->
    Ok
      (Some
         ("(* Generated by the transpiler (transpiler/equality.ml): Roc's derived\n\
          \   equality for the types the layer compares. Never edited by hand. *)\n\n\
           open Roc\n\nlet rec " ^ first
         ^ String.concat "" (List.map (fun t -> "\n\nand " ^ t) rest)
         ^ "\n"))
  | _, failed -> Error (List.rev failed)
(* Every declared type whose derived equality the layer needs: [roots] and
   what their parts need. *)
let closure names declared roots =
  let wanted = ref roots in
  let finished = Hashtbl.create 16 in
  let rec loop () =
    match List.find_opt (fun q -> not (Hashtbl.mem finished q)) !wanted with
    | None -> ()
    | Some q ->
      Hashtbl.replace finished q ();
      (match List.find_opt (fun d -> d.qualified = q) declared with
       | Some d -> ignore (function_text names ~wanted declared d)
       | None -> ());
      loop ()
  in
  loop ();
  !wanted

(* The derived equalities [from] holds (the needed types it declares, or
   for `equality` those of the modules past their cutover), as one
   `let rec ... and ...`, or none. *)
let functions_text ~cut_over ~from names declared needed =
  let here q =
    let roc_module = String.sub q 0 (String.index q '.') in
    if from = "equality" then List.mem roc_module cut_over else roc_module = from
  in
  let own = List.filter here needed in
  let texts =
    List.filter_map
      (fun q ->
        Option.bind (List.find_opt (fun d -> d.qualified = q) declared) (fun d ->
            function_text ~cut_over ~from names ~wanted:(ref needed) declared d))
      own
  in
  (* `let rec` only when some body calls a function of the group. *)
  let names_here = List.map function_name own in
  let calls_one text name =
    let body = match String.index_opt text '=' with Some at -> String.sub text at (String.length text - at) | None -> text in
    let n = String.length name in
    let rec from i = i + n <= String.length body && (String.sub body i n = name || from (i + 1)) in
    from 0
  in
  let recursive = List.exists (fun t -> List.exists (calls_one t) names_here) texts in
  match texts with
  | [] -> None
  | first :: rest ->
    Some ((if recursive then "let rec " else "let ") ^ first ^ String.concat "" (List.map (fun t -> "\n\nand " ^ t) rest))
