(* Names for anonymous types (docs/PLAN.md): a record or a union with no
   alias becomes a declared OCaml type, named for where it sits plus its
   role, and port/names.txt may name it better.

   - A union in a record alias's field: `<record>_<field>` (Case's `test`
     is `case_test`), keyed in names.txt as `Ast.Case.test`.
   - A record in a reachable function's annotation: `<function>_<role>`,
     the role the field of a generic alias that holds it (`printed` in
     `At({ ... })`), else `argument` or `result`; keyed as
     `AstLines.add_name.printed`. One shape (its field names) gets one name,
     the first place it is met. *)

open Syntax

let snake_join parts = String.concat "_" (List.filter (fun p -> p <> "") parts)

(* The new declaration's name: names.txt's, else the mechanical one. *)
let chosen names ~key ~mechanical =
  if Names.is_renamed names key then fst (Names.value names key) else mechanical

let synthetic ~name ~named_for ~(like : _ located) definition =
  { type_declaration_span = like.span; named_for = Some named_for; type_kind = Alias; type_name = name; type_parameters = []; definition }

(* Field names of a record shape, sorted: the shape's identity. *)
let shape_of fields = List.sort compare (List.map (fun f -> f.field_name) fields)

let name_types ?(declared = []) names (m : roc_module) =
  let ambiguous = ref [] in
  let added = ref [] in
  let shapes = Hashtbl.create 16 in
  let reference (like : _ located) name = { like with shape = Type_name (m.module_name ^ "." ^ name) } in
  (* The anonymous types in a declared record's fields, [owner] the record's
     OCaml name and [key] its names.txt key: a union in a field is
     `<owner>_<field>`, unless a declared union of its shape owns it; a
     record in a field is the declared record of its shape, else
     `<owner>_<field>`, one name a shape; a list of anonymous records in a field is
     `<owner>_<field>`, the record each item is, whose own fields are named
     the same way (KavaState.Contracted's `parameters`, each a `{ name, shape
     }` whose `shape` is a union: `contracted_parameters`, then
     `contracted_parameters_shape`). One walk, for a record alias and a
     list alias's item alike. *)
  let field_records = Hashtbl.create 16 in
  (* The unions this module names, by Equality.union_key: one name a shape. *)
  let union_names = Hashtbl.create 16 in
  let rec name_fields ~owner ~key ~record_name fields =
    let field f =
      let mechanical = snake_join [ owner; Names.snake_case f.field_name ] in
      let field_key = key ^ "." ^ f.field_name in
      match f.field_type.shape with
      | Type_tag_union tags ->
        { f with field_type = field_union ~mechanical ~key:field_key ~named_for:(Printf.sprintf "the union in %s's field %s" record_name f.field_name) f.field_type tags }
      | Type_record (_ :: _ as record_fields) ->
        let named_for = Printf.sprintf "the record in %s's field %s" record_name f.field_name in
        { f with field_type = field_record ~field_key ~mechanical ~named_for f.field_type record_fields }
      | Type_apply { constructor = "List"; arguments = [ ({ shape = Type_record (_ :: _ as item_fields); _ } as item) ] } ->
        let named_for = Printf.sprintf "the record each item of %s's field %s is" record_name f.field_name in
        let item = field_record ~field_key ~mechanical ~named_for item item_fields in
        { f with field_type = { f.field_type with shape = Type_apply { constructor = "List"; arguments = [ item ] } } }
      | _ -> f
    in
    List.map field fields
  (* A union in a field, or in a tag's payload inside one: the one declared
     union of its shape, else `<owner>_<field>` (a payload's `<union>_<tag>`:
     Bytecode.Program's `frame`, `[Declared([Slot(U64), Boxed(U64)]),
     Undeclared]`, is `program_frame`, and its Declared's union
     `program_frame_declared`), one name a shape. *)
  and field_union ~mechanical ~key ~named_for (union : type_expression) tags =
    let tags =
      List.map
        (fun (g : tag_type) ->
          { g with
            payload_types =
              List.map
                (fun (p : type_expression) ->
                  match p.shape with
                  | Type_tag_union inner ->
                    let mechanical = snake_join [ mechanical; Names.snake_case g.tag_name ] in
                    field_union ~mechanical ~key:(key ^ "." ^ g.tag_name)
                      ~named_for:(Printf.sprintf "the union in %s's payload" g.tag_name) p inner
                  | _ -> p)
                g.payload_types })
        tags
    in
    let union = { union with shape = Type_tag_union tags } in
    (* One owner per shape, as for an annotation's union (below). *)
    match Equality.union_owner declared ~module_name:m.module_name tags with
    | Equality.Owned_by q -> { union with shape = Type_name q }
    | Equality.Ambiguous candidates ->
      ambiguous := (union, candidates) :: !ambiguous;
      union
    | Equality.Unowned -> (
      let union_key = Equality.union_key ~module_name:m.module_name tags in
      match Hashtbl.find_opt union_names union_key with
      | Some name -> reference union name
      | None ->
        let name = chosen names ~key ~mechanical in
        Hashtbl.replace union_names union_key name;
        added := synthetic ~name ~like:union ~named_for union :: !added;
        reference union name)
  (* A record in a field, or each item of a field's list: the one declared
     record of its fields and types (KavaState.ExpectSpan's `first` and
     `past` are each a Lexer.TokenPlace, EdgeGuarded's `guards` each a
     KavaChecks.EdgeGuard), else `<owner>_<field>`, one name a shape, its
     own fields named beneath it. *)
  and field_record ~field_key ~mechanical ~named_for (record : type_expression) record_fields =
    match Equality.record_owner declared ~module_name:m.module_name record_fields with
    | Equality.Owned_by q -> { record with shape = Type_name q }
    | Equality.Ambiguous candidates ->
      ambiguous := (record, candidates) :: !ambiguous;
      record
    | Equality.Unowned -> (
      let shape_key = Equality.type_key ~module_name:m.module_name record in
      match Hashtbl.find_opt field_records shape_key with
      | Some name -> reference record name
      | None ->
        let name = chosen names ~key:field_key ~mechanical in
        Hashtbl.replace field_records shape_key name;
        let record_fields = name_fields ~owner:name ~key:field_key ~record_name:name record_fields in
        added := synthetic ~name ~like:record ~named_for { record with shape = Type_record record_fields } :: !added;
        reference record name)
  in
  let type_declarations =
    List.map
      (fun (d : type_declaration) ->
        let key = m.module_name ^ "." ^ d.type_name in
        match d.definition.shape with
        | Type_record fields ->
          let fields = name_fields ~owner:(Names.snake_case d.type_name) ~key ~record_name:d.type_name fields in
          { d with definition = { d.definition with shape = Type_record fields } }
        | Type_apply { constructor = "List"; arguments = [ ({ shape = Type_record item_fields; _ } as item) ] } ->
          (* A list alias of anonymous records: its item is `<alias>_item`. *)
          let mechanical = snake_join [ Names.snake_case d.type_name; "item" ] in
          let item_key = key ^ ".item" in
          let name = chosen names ~key:item_key ~mechanical in
          let item_fields = name_fields ~owner:name ~key:item_key ~record_name:name item_fields in
          added :=
            synthetic ~name ~like:item ~named_for:(Printf.sprintf "the record each item of %s is" d.type_name)
              { item with shape = Type_record item_fields }
            :: !added;
          { d with definition = { d.definition with shape = Type_apply { constructor = "List"; arguments = [ reference item name ] } } }
        | _ -> d)
      m.type_declarations
  in
  (* Records in functions' annotations. *)
  let generic_role constructor =
    (* The field of one of the module's generic record aliases that holds its type variable. *)
    let base = match String.rindex_opt constructor '.' with Some at -> String.sub constructor (at + 1) (String.length constructor - at - 1) | None -> constructor in
    List.find_map
      (fun (d : type_declaration) ->
        if d.type_name <> base then None
        else
          match d.definition.shape with
          | Type_record fields ->
            List.find_map (fun f -> match f.field_type.shape with Type_variable _ -> Some f.field_name | _ -> None) fields
          | _ -> None)
      type_declarations
  in
  let rec name_records function_name role (t : type_expression) : type_expression =
    match t.shape with
    | Type_record (_ :: _ as fields) -> (
      (* `{}` is unit, no record. One owner per shape, as for a field's
         record: a record the run already declares or named, of these
         fields and types, is that type (KavaOwnershipWalk's
         `owned_append`'s `name` is KavaOwnershipNames.name_assigned's
         argument, which Roc's structural records let it pass on). *)
      let shape = shape_of fields in
      match (Hashtbl.find_opt shapes shape, Equality.record_owner declared ~module_name:m.module_name fields) with
      | Some name, _ -> reference t name
      | None, Equality.Owned_by q -> { t with shape = Type_name q }
      | None, Equality.Ambiguous candidates ->
        ambiguous := (t, candidates) :: !ambiguous;
        t
      | None, Equality.Unowned ->
        let mechanical = snake_join [ function_name; role ] in
        let name = chosen names ~key:(m.module_name ^ "." ^ function_name ^ "." ^ role) ~mechanical in
        Hashtbl.replace shapes shape name;
        let fields = List.map (fun f -> { f with field_type = name_records function_name f.field_name f.field_type }) fields in
        added :=
          synthetic ~name ~like:t ~named_for:(Printf.sprintf "the record %s takes as %s" function_name role) { t with shape = Type_record fields }
          :: !added;
        reference t name)
    | Type_apply { constructor = "Try"; arguments = [ ok; error ] } ->
      (* A Try's error union is `<place>_error` (a named ordinary variant). *)
      { t with shape = Type_apply { constructor = "Try"; arguments = [ name_records function_name role ok; name_records function_name "error" error ] } }
    | Type_tag_union tags -> (
      (* A payload record the run already declares, of its fields and types,
         is that type (KavaOwnershipHolds.visiting_of's `Visits({ numbers,
         container, shape })` is a KavaOwnershipTypes.ItemsCallback, which
         its caller passes on in `Items(items)`); any other stays the
         tag's inline record. *)
      let tags =
        List.map
          (fun (g : tag_type) ->
            { g with
              payload_types =
                List.map
                  (fun (p : type_expression) ->
                    match p.shape with
                    | Type_record (_ :: _ as fields) -> (
                      match Equality.record_owner declared ~module_name:m.module_name fields with
                      | Equality.Owned_by q -> { p with shape = Type_name q }
                      (* Several owners (Ambiguous) is left inline on
                         purpose, unlike an annotation's, which is refused:
                         the inline record is the tag's own, and a mismatch
                         with a caller's declared record is a build error,
                         never a silent one. *)
                      | Equality.Ambiguous _ | Equality.Unowned -> p)
                    | _ -> p)
                  g.payload_types })
          tags
      in
      let t = { t with shape = Type_tag_union tags } in
      (* One owner per shape: a union the run already declares or named (its
         tags and payload types) is that type; two such is refused. *)
      match Equality.union_owner declared ~module_name:m.module_name tags with
      | Equality.Owned_by q -> { t with shape = Type_name q }
      | Equality.Ambiguous candidates ->
        ambiguous := (t, candidates) :: !ambiguous;
        t
      | Equality.Unowned -> (
      (* And within the module: a shape it named already is that name
         (KavaCostSize's `parse` and `atom_of` both fail with [NotASum]). *)
      let key = Equality.union_key ~module_name:m.module_name tags in
      match Hashtbl.find_opt union_names key with
      | Some name -> reference t name
      | None ->
      let mechanical = snake_join [ function_name; role ] in
      let name = chosen names ~key:(m.module_name ^ "." ^ function_name ^ "." ^ role) ~mechanical in
      Hashtbl.replace union_names key name;
      added := synthetic ~name ~like:t ~named_for:(Printf.sprintf "the union %s takes as %s" function_name role) t :: !added;
      reference t name))
    | Type_apply { constructor; arguments } ->
      let role = Option.value (generic_role constructor) ~default:role in
      { t with shape = Type_apply { constructor; arguments = List.map (name_records function_name role) arguments } }
    | Type_function { parameters; result } ->
      { t with
        shape = Type_function { parameters = List.map (name_records function_name "argument") parameters; result = name_records function_name "result" result } }
    | _ -> t
  in
  let definitions =
    List.map
      (fun d -> { d with annotation = Option.map (name_records d.definition_name "argument") d.annotation })
      m.definitions
  in
  (* Aliases of applications (`Assigning : Try(..., [NotAssignment, ...])`): their unions too. *)
  let type_declarations =
    List.map
      (fun (d : type_declaration) ->
        match d.definition.shape with
        | Type_apply _ -> { d with definition = name_records (Names.snake_case d.type_name) "value" d.definition }
        | _ -> d)
      type_declarations
  in
  ({ m with type_declarations = type_declarations @ List.rev !added; definitions }, List.rev !added, List.rev !ambiguous)
