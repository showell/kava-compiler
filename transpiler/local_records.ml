(* Local anonymous records (docs/PLAN.md): a record a function builds whose
   shape no declared type has becomes a named record type, by place plus
   role, from the checker's types, with a marker. The name is
   `<function>_<its fields>`, and names.txt may name it better
   (`Parser.labelled_jump_after_label jump_label`). port/pairs.txt opts a
   shape into a pair instead; Str.split_first's record is the library's. *)

open Syntax

let snake_join parts = String.concat "_" (List.filter (fun p -> p <> "") parts)

let builtin = Equality.builtin_types

(* A checked type as a written one, each node made [like] the given one:
   each closed union or record the declared type it resolves to
   (Equality.resolve); a closed union none does, [unresolved_union]'s
   (none by default); none for what has no written form (a type variable,
   an open row, a record no type declares). The one converter from checked
   types to written ones: a local record's fields and union payloads are
   declared by it, and translate.ml types a lambda's Early_return by it.
   [names] is the names it may write (a local declaration only builtins and
   qualified ones). *)
let rec written_of_checked ?(names = fun _ -> true) ?(unresolved_union = fun _ -> None) ~declared ~like (t : Checked_type.t) : type_expression option =
  let convert = written_of_checked ~names ~unresolved_union ~declared ~like in
  let written shape = Some { like with shape } in
  let all_written items = let items = List.map convert items in if List.mem None items then None else Some (List.filter_map Fun.id items) in
  match t with
  | Checked_type.Named n -> if names n then written (Type_name n) else None
  | Checked_type.Applied { constructor; arguments } -> Option.bind (all_written arguments) (fun arguments -> written (Type_apply { constructor; arguments }))
  | Checked_type.Tuple items -> Option.bind (all_written items) (fun items -> written (Type_tuple items))
  | Checked_type.Function { parameters; result } ->
    Option.bind (all_written parameters) (fun parameters -> Option.bind (convert result) (fun result -> written (Type_function { parameters; result })))
  | Checked_type.Constrained { constrained; _ } -> convert constrained
  | Checked_type.Record { record_is_open = false; _ } | Checked_type.Tag_union { union_is_open = false; _ } when Equality.resolve declared t <> None ->
    written (Type_name (Option.get (Equality.resolve declared t)))
  | Checked_type.Tag_union { tags; union_is_open = false } -> unresolved_union tags
  | Checked_type.Record _ | Checked_type.Tag_union _ | Checked_type.Type_variable _ -> None

(* [written_of_checked] for a local declaration: only builtin and qualified
   names, a union no type declares named by [name_union]. *)
let declarable ?(name_union = fun _ -> None) ~declared ~like t =
  written_of_checked ~names:(fun n -> List.mem n builtin || String.contains n '.')
    ~unresolved_union:(fun tags -> Option.map (fun n -> { like with shape = Type_name n }) (name_union tags))
    ~declared ~like t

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
  (* A record that is a tag's one payload is that tag's inline record, but
     not a Try's, which is the library's result, never a union of the run's
     (Vm.array_reduce!'s `Ok({ accumulated, taken })`): known by the call's
     checked type (Try, or the closed union of `Ok` and `Err` the checker
     prints for one), so a module's own union's `Ok` tag is a payload like
     any other; the bare tag inside an option's `Err(...)` is no type of its
     own. *)
  let is_try (t : Checked_type.t option) =
    match t with
    | Some (Checked_type.Applied { constructor = "Try"; _ }) -> true
    | Some (Checked_type.Tag_union { tags; union_is_open = false }) ->
      List.sort compare (List.map fst tags) = [ "Err"; "Ok" ] && List.for_all (fun (_, payloads) -> List.length payloads = 1) tags
    | _ -> false
  in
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
          | Call { callee = { shape = Tag _; _ }; arguments = [ payload ] } when not (is_try (Option.bind e.span (Checked_types.expression_type types))) ->
            Hashtbl.replace payloads payload.id ()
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
                   && List.for_all (fun (_, payloads) -> List.for_all (fun p -> declarable ~declared ~like:e p <> None) payloads) tags ->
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
                                   payload_types = List.filter_map (fun p -> declarable ~declared ~like:e p) (List.assoc t tags) })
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
                        let payloads = List.map (fun (tag, ps) -> (tag, List.map (fun p -> declarable ~declared ~like:e p) ps)) tags in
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
                      (f, declarable ~name_union ~declared ~like:e t))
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
