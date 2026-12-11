(* Local anonymous records (docs/PLAN.md): a record a function builds whose
   shape no declared type has becomes a named record type, by place plus
   role, from the checker's types, with a marker. The name is
   `<function>_<its fields>`, and names.txt may name it better
   (`Parser.labelled_jump_after_label jump_label`). port/pairs.txt opts a
   shape into a pair instead; Str.split_first's record is the library's. *)

open Syntax

let snake_join parts = String.concat "_" (List.filter (fun p -> p <> "") parts)

let builtin = Equality.builtin_types

(* A checked type as a type expression a declaration can hold: names,
   applications, and unions or records the run declares. *)
let rec expression_of ?(name_union = fun _ -> None) ~declared ~like (t : Checked_type.t) : type_expression option =
  let named n = Some { like with shape = Type_name n } in
  match t with
  | Checked_type.Named n when List.mem n builtin || String.contains n '.' -> named n
  | Checked_type.Applied { constructor; arguments } ->
    let converted = List.map (expression_of ~name_union ~declared ~like) arguments in
    if List.mem None converted then None
    else Some { like with shape = Type_apply { constructor; arguments = List.filter_map Fun.id converted } }
  | Checked_type.Tag_union { tags; union_is_open = false } -> (
    match Equality.resolve declared t with
    | Some q -> named q
    | None -> Option.bind (name_union tags) named)
  | Checked_type.Record _ -> Option.bind (Equality.resolve declared t) named
  | _ -> None

(* A declared record whose fields have these types under other names (a
   generic one's type variables taking any type): the shape census's
   "same types, different names" (`jump_label` and
   `ParserBasics.Parsed(Ast.Label)`). *)
let same_field_types ~declared ~module_name (field_types : type_expression list) =
  let keys = List.map (Equality.type_key ~module_name) field_types in
  let rec matches wanted candidates =
    match wanted with
    | [] -> candidates = []
    | key :: rest ->
      List.exists
        (fun (c : string) ->
          (String.length c > 0 && c.[0] = '\'' || c = key)
          && matches rest (let removed = ref false in List.filter (fun x -> if x = c && not !removed then (removed := true; false) else true) candidates))
        candidates
  in
  List.find_map
    (fun (dd : Equality.declared) ->
      match dd.declaration.definition.shape with
      | Type_record fields when List.length fields = List.length keys && List.length fields > 1 ->
        let theirs = List.map (fun f -> Equality.type_key ~module_name:dd.module_name f.field_type) fields in
        if matches keys theirs && dd.module_name <> module_name then
          Some (if dd.declaration.type_parameters = [] then dd.qualified else dd.qualified ^ "(" ^ String.concat ", " dd.declaration.type_parameters ^ ")")
        else None
      | _ -> None)
    declared

(* The new declarations for [m]'s reached definitions, given the shapes
   already declared (own and imported, by sorted field names). *)
let name_types names ~types ~declared ~known_shapes ~pairs (m : roc_module) =
  let shapes = Hashtbl.create 16 in
  (* A record that is a tag's one payload is that tag's inline record; the
     bare tag inside an option's `Err(...)` is no type of its own. *)
  let payloads = Hashtbl.create 16 in
  let optional_errors = Hashtbl.create 16 in
  List.iter
    (fun (d : definition) ->
      List.iter
        (fun (e : expression) ->
          match e.shape with
          | Call { callee = { shape = Tag "Err"; _ }; arguments = [ payload ] }
            when Checked_type.is_local_optional_result (Option.bind e.span (Checked_types.expression_type types)) ->
            Hashtbl.replace optional_errors payload.id ()
          | _ -> ())
        (Reachability.subexpressions d.definition_value))
    m.definitions;
  List.iter
    (fun (d : definition) ->
      List.iter
        (fun (e : expression) ->
          match e.shape with
          | Call { callee = { shape = Tag _; _ }; arguments = [ payload ] } -> Hashtbl.replace payloads payload.id ()
          | _ -> ())
        (Reachability.subexpressions d.definition_value))
    m.definitions;
  let added = ref [] in
  List.iter
    (fun (d : definition) ->
      List.iter
        (fun (e : expression) ->
          match e.shape with
          | (Tag _ | Call { callee = { shape = Tag _; _ }; _ }) when (match e.shape with Tag ("True" | "False" | "Ok" | "Err") | Call { callee = { shape = Tag ("Ok" | "Err"); _ }; _ } -> false | _ -> true) -> (
            (* A local union no declared type has (`Err(NotStatic)`,
               `Refused("...")`): a named variant, `<function>_<its tags>`. *)
            match Option.bind e.span (Checked_types.expression_type types) with
            | Some (Checked_type.Tag_union { tags; _ } as t)
              when tags <> [] && Equality.resolve declared t = None
                   (* the bare tag of an option's Err is no type: the option has None *)
                   && not (Hashtbl.mem optional_errors e.id)
                   (* not a narrowing of a declared union (`[Unresolved]` of a Slot) *)
                   && Equality.narrowing_of declared tags = None
                   && List.for_all (fun (_, payloads) -> List.for_all (fun p -> expression_of ~declared ~like:e p <> None) payloads) tags ->
              let tag_names = List.sort compare (List.map fst tags) in
              let tag_key = "|" :: tag_names in
              if not (Hashtbl.mem shapes tag_key) then begin
                let mechanical = snake_join (d.definition_name :: List.map Names.snake_case tag_names) in
                let key = m.module_name ^ "." ^ mechanical in
                let name = if Names.is_renamed names key then fst (Names.value names key) else mechanical in
                Hashtbl.replace shapes tag_key name;
                added :=
                  {
                    type_declaration_span = e.span;
                    named_for = Some (Printf.sprintf "the union %s builds" d.definition_name);
                    type_kind = Alias;
                    type_name = name;
                    type_parameters = [];
                    definition =
                      { e with
                        shape =
                          Type_tag_union
                            (List.map
                               (fun t ->
                                 { tag_name = t;
                                   payload_types = List.filter_map (fun p -> expression_of ~declared ~like:e p) (List.assoc t tags) })
                               tag_names) };
                  }
                  :: !added
              end
            | _ -> ())
          | Record { base = None; fields = _ :: _ } when not (Hashtbl.mem payloads e.id) -> (
            match Option.bind e.span (Checked_types.expression_type types) with
            | Some (Checked_type.Record { fields; record_is_open = false } as checked) ->
              let field_names = List.sort compare (List.map fst fields) in
              let known =
                List.mem field_names known_shapes
                || List.exists (fun pair -> List.sort compare pair = field_names) pairs
                || field_names = [ "after"; "before" ]
                (* sublist's `{ start, len }`, which Rlist.sublist takes as labels *)
                || field_names = [ "len"; "start" ]
                || Hashtbl.mem shapes field_names
              in
              if not known then begin
                let mechanical = snake_join (d.definition_name :: field_names) in
                let key = m.module_name ^ "." ^ mechanical in
                let name = if Names.is_renamed names key then fst (Names.value names key) else mechanical in
                (* A field's union no declared type has (`[Named(Str), Unlabelled]`)
                   is its own named variant, `<record>_<field>`. *)
                let unions = ref [] in
                let converted =
                  List.map
                    (fun (f, t) ->
                      let name_union tags =
                        let tag_key = "|" :: List.sort compare (List.map fst tags) in
                        match Hashtbl.find_opt shapes tag_key with
                        | Some existing -> Some (m.module_name ^ "." ^ existing)
                        | None ->
                        let payloads = List.map (fun (tag, ps) -> (tag, List.map (fun p -> expression_of ~declared ~like:e p) ps)) tags in
                        if List.exists (fun (_, ps) -> List.mem None ps) payloads then None
                        else
                          let mechanical = snake_join [ name; f ] in
                          let key = m.module_name ^ "." ^ mechanical in
                          let union_name = if Names.is_renamed names key then fst (Names.value names key) else mechanical in
                          Hashtbl.replace shapes tag_key union_name;
                          unions :=
                            {
                              type_declaration_span = e.span;
                              named_for = Some (Printf.sprintf "the union in %s's field %s" name f);
                              type_kind = Alias;
                              type_name = union_name;
                              type_parameters = [];
                              definition =
                                { e with
                                  shape =
                                    Type_tag_union
                                      (List.map (fun (tag, ps) -> { tag_name = tag; payload_types = List.filter_map Fun.id ps }) payloads) };
                            }
                            :: !unions;
                          Some (m.module_name ^ "." ^ union_name)
                      in
                      (f, expression_of ~name_union ~declared ~like:e t))
                    fields
                in
                if not (List.exists (fun (_, t) -> t = None) converted) then begin
                  added := !unions @ !added;
                  Hashtbl.replace shapes field_names name;
                  ignore checked;
                  added :=
                    {
                      type_declaration_span = e.span;
                      named_for =
                        Some
                          (Printf.sprintf "the record %s builds%s" d.definition_name
                             (match same_field_types ~declared ~module_name:m.module_name (List.map (fun (_, t) -> Option.get t) converted) with
                              | Some q -> "; it has the field types of " ^ q ^ " under other names"
                              | None -> ""));
                      type_kind = Alias;
                      type_name = name;
                      type_parameters = [];
                      definition =
                        { e with shape = Type_record (List.map (fun (f, t) -> { field_name = f; field_type = Option.get t }) converted) };
                    }
                    :: !added
                end
              end
            | _ -> ())
          | _ -> ())
        (Reachability.subexpressions d.definition_value))
    m.definitions;
  List.rev !added
