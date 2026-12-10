(* The shape census (docs/PLAN.md, "The transpiler is a one-time tool"):
   what the improvement lane can merge or simplify, found from the layer's
   declared types and reached functions, as a ranked list:

   - duplicate shapes: two declared records (or unions) of the same fields
     and types (Lexer.TokenPlace and Ast.Where);
   - same types, different names: two records whose field types match one
     for one under other field names;
   - loose fields: a record holding every field of another, laid flat;
   - repack-only functions: a function whose value is a record built only
     from one parameter's fields.

   A finding port/cut_over_shapes.txt already answers is left out: loose
   fields a cut-over record holds in one field, and a repack of them, which
   the translation reads as that field. *)

open Syntax

type finding = { rank : int; kind : string; detail : string }

let record_fields (d : Equality.declared) =
  match d.declaration.definition.shape with
  | Type_record fields -> Some (List.map (fun f -> (f.field_name, Equality.type_key ~module_name:d.module_name f.field_type)) fields)
  | _ -> None

let union_tags (d : Equality.declared) =
  match d.declaration.definition.shape with
  | Type_tag_union tags ->
    Some (List.sort compare (List.map (fun (t : tag_type) -> t.tag_name ^ "(" ^ String.concat ", " (List.map (Equality.type_key ~module_name:d.module_name) t.payload_types) ^ ")") tags))
  | _ -> None

let pairs list = List.concat (List.mapi (fun i a -> List.filteri (fun j _ -> j > i) list |> List.map (fun b -> (a, b))) list)

(* Whether the table groups exactly [fields] in [holder]. *)
let grouped (shapes : Cut_over_shapes.t) ~holder fields =
  List.exists
    (fun (g : Cut_over_shapes.group) -> g.holder = holder && List.sort compare g.grouped_fields = List.sort compare fields)
    shapes.groups

let findings ?(shapes = Cut_over_shapes.none) (declared : Equality.declared list) (reached : (string * definition) list) =
  let records = List.filter_map (fun d -> Option.map (fun f -> (d, List.sort compare f)) (record_fields d)) declared in
  let unions = List.filter_map (fun d -> Option.map (fun t -> (d, t)) (union_tags d)) declared in
  let duplicates =
    List.filter_map
      (fun ((a, fa), (b, fb)) ->
        if fa = fb && fa <> [] then Some { rank = 3; kind = "duplicate-shape"; detail = Printf.sprintf "%s and %s: the same record" a.Equality.qualified b.Equality.qualified }
        else None)
      (pairs records)
    @ List.filter_map
        (fun ((a, ta), (b, tb)) ->
          if ta = tb && List.length ta > 1 then Some { rank = 3; kind = "duplicate-shape"; detail = Printf.sprintf "%s and %s: the same union" a.Equality.qualified b.Equality.qualified }
          else None)
        (pairs unions)
  in
  let renamed =
    List.filter_map
      (fun ((a, fa), (b, fb)) ->
        let types f = List.sort compare (List.map snd f) and names f = List.sort compare (List.map fst f) in
        if List.length fa > 1 && types fa = types fb && names fa <> names fb then
          Some { rank = 2; kind = "same-types-other-names"; detail = Printf.sprintf "%s and %s" a.Equality.qualified b.Equality.qualified }
        else None)
      (pairs records)
  in
  let loose =
    List.concat_map
      (fun (a, fa) ->
        List.filter_map
          (fun (b, fb) ->
            if a != b && List.length fb >= 2 && List.length fa > List.length fb && List.for_all (fun f -> List.mem f fa) fb
               && not (grouped shapes ~holder:a.Equality.qualified (List.map fst fb)) then
              Some { rank = 2; kind = "loose-fields"; detail = Printf.sprintf "%s holds %s's fields (%s) flat" a.Equality.qualified b.Equality.qualified (String.concat ", " (List.map fst fb)) }
            else None)
          records)
      records
  in
  let repack_only =
    List.filter_map
      (fun (module_name, (d : definition)) ->
        match d.definition_value.shape with
        | Lambda { parameters = [ { shape = Binding p; _ } ]; body = { shape = Record { base = None; fields = _ :: _ as fields }; _ } }
          when List.for_all
                 (fun f -> match f.value.shape with Field_access { record = { shape = Variable { qualifier = None; base }; _ }; _ } -> base = p | _ -> false)
                 fields
               && not
                    (match d.annotation with
                     | Some { shape = Type_function { parameters = [ { shape = Type_name t; _ } ]; _ }; _ } ->
                       grouped shapes ~holder:(Equality.qualify ~module_name t) (List.map (fun f -> f.label) fields)
                     | _ -> false) ->
          Some { rank = 1; kind = "repack-only"; detail = Printf.sprintf "%s.%s builds a record from %s's fields alone" module_name d.definition_name p }
        | _ -> None)
      reached
  in
  List.stable_sort (fun a b -> compare b.rank a.rank) (duplicates @ renamed @ loose @ repack_only)

let print findings =
  Printf.printf "census: %d findings\n" (List.length findings);
  List.iter (fun f -> Printf.printf "census: %d\t%s\t%s\n" f.rank f.kind f.detail) findings
