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
  { type_declaration_span = like.span; named_for = Some named_for; type_name = name; type_parameters = []; definition }

(* Field names of a record shape, sorted: the shape's identity. *)
let shape_of fields = List.sort compare (List.map (fun f -> f.field_name) fields)

let name_types ?(known = []) names (m : roc_module) =
  let added = ref [] in
  let shapes = Hashtbl.create 16 in
  let reference (like : _ located) name = { like with shape = Type_name (m.module_name ^ "." ^ name) } in
  (* Unions in record aliases' fields. *)
  let type_declarations =
    List.map
      (fun (d : type_declaration) ->
        match d.definition.shape with
        | Type_record fields ->
          let field f =
            match f.field_type.shape with
            | Type_tag_union _ ->
              let mechanical = snake_join [ Names.snake_case d.type_name; Names.snake_case f.field_name ] in
              let name = chosen names ~key:(m.module_name ^ "." ^ d.type_name ^ "." ^ f.field_name) ~mechanical in
              added :=
                synthetic ~name ~like:f.field_type ~named_for:(Printf.sprintf "the union in %s's field %s" d.type_name f.field_name)
                  f.field_type
                :: !added;
              { f with field_type = reference f.field_type name }
            | _ -> f
          in
          { d with definition = { d.definition with shape = Type_record (List.map field fields) } }
        | Type_apply { constructor = "List"; arguments = [ ({ shape = Type_record _; _ } as item) ] } ->
          (* A list alias of anonymous records: its item is `<alias>_item`. *)
          let mechanical = snake_join [ Names.snake_case d.type_name; "item" ] in
          let name = chosen names ~key:(m.module_name ^ "." ^ d.type_name ^ ".item") ~mechanical in
          added := synthetic ~name ~like:item ~named_for:(Printf.sprintf "the record each item of %s is" d.type_name) item :: !added;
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
      (* `{}` is unit, no record. *)
      let shape = shape_of fields in
      match Hashtbl.find_opt shapes shape with
      | Some name -> reference t name
      | None ->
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
    | Type_tag_union tags
      when List.exists
             (fun ((_ : string), known_tags) -> known_tags = List.sort compare (List.map (fun (t : tag_type) -> t.tag_name) tags))
             known ->
      (* A union another module already declares (or names): that type, the same shape. *)
      let q, _ =
        List.find
          (fun ((_ : string), known_tags) -> known_tags = List.sort compare (List.map (fun (t : tag_type) -> t.tag_name) tags))
          known
      in
      { t with shape = Type_name q }
    | Type_tag_union _ ->
      let mechanical = snake_join [ function_name; role ] in
      let name = chosen names ~key:(m.module_name ^ "." ^ function_name ^ "." ^ role) ~mechanical in
      added := synthetic ~name ~like:t ~named_for:(Printf.sprintf "the union %s takes as %s" function_name role) t :: !added;
      reference t name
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
  ({ m with type_declarations = type_declarations @ List.rev !added; definitions }, List.rev !added)
