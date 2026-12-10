(* Local anonymous records (docs/PLAN.md): a record a function builds whose
   shape no declared type has becomes a named record type, by place plus
   role, from the checker's types, with a marker. The name is
   `<function>_<its fields>`, and names.txt may name it better
   (`Parser.labelled_jump_after_label jump_label`). port/pairs.txt opts a
   shape into a pair instead; Str.split_first's record is the library's. *)

open Syntax

let snake_join parts = String.concat "_" (List.filter (fun p -> p <> "") parts)

let builtin = [ "U8"; "U32"; "U64"; "I64"; "F64"; "Str"; "Bool" ]

(* A checked type as a type expression a declaration can hold: names,
   applications, and unions or records the run declares. *)
let rec expression_of ~declared ~like (t : Checked_type.t) : type_expression option =
  let named n = Some { like with shape = Type_name n } in
  match t with
  | Checked_type.Named n when List.mem n builtin || String.contains n '.' -> named n
  | Checked_type.Applied { constructor; arguments } ->
    let converted = List.map (expression_of ~declared ~like) arguments in
    if List.mem None converted then None
    else Some { like with shape = Type_apply { constructor; arguments = List.filter_map Fun.id converted } }
  | Checked_type.Tag_union _ | Checked_type.Record _ -> Option.bind (Equality.resolve declared t) named
  | _ -> None

(* The new declarations for [m]'s reached definitions, given the shapes
   already declared (own and imported, by sorted field names). *)
let name_types names ~types ~declared ~known_shapes ~pairs (m : roc_module) =
  let shapes = Hashtbl.create 16 in
  (* A record that is a tag's one payload is that tag's inline record. *)
  let payloads = Hashtbl.create 16 in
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
          | Tag tag when tag <> "True" && tag <> "False" -> (
            (* A local union of bare tags no declared type has (`Err(NotStatic)`):
               a named variant, `<function>_<its tags>`. *)
            match Option.bind e.span (Checked_types.expression_type types) with
            | Some (Checked_type.Tag_union { tags; _ } as t)
              when tags <> [] && List.for_all (fun (_, payloads) -> payloads = []) tags && Equality.resolve declared t = None ->
              let tag_names = List.sort compare (List.map fst tags) in
              if not (Hashtbl.mem shapes tag_names) then begin
                let mechanical = snake_join (d.definition_name :: List.map Names.snake_case tag_names) in
                let key = m.module_name ^ "." ^ mechanical in
                let name = if Names.is_renamed names key then fst (Names.value names key) else mechanical in
                Hashtbl.replace shapes tag_names name;
                added :=
                  {
                    type_declaration_span = e.span;
                    named_for = Some (Printf.sprintf "the union %s builds" d.definition_name);
                    type_name = name;
                    type_parameters = [];
                    definition = { e with shape = Type_tag_union (List.map (fun t -> { tag_name = t; payload_types = [] }) tag_names) };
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
                let converted = List.map (fun (f, t) -> (f, expression_of ~declared ~like:e t)) fields in
                if not (List.exists (fun (_, t) -> t = None) converted) then begin
                  let mechanical = snake_join (d.definition_name :: field_names) in
                  let key = m.module_name ^ "." ^ mechanical in
                  let name = if Names.is_renamed names key then fst (Names.value names key) else mechanical in
                  Hashtbl.replace shapes field_names name;
                  ignore checked;
                  added :=
                    {
                      type_declaration_span = e.span;
                      named_for = Some (Printf.sprintf "the record %s builds" d.definition_name);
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
