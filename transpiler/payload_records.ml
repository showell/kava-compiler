(* Payload records: a tag whose one payload is a record is OCaml's inline
   record (`Patterned of { items; rest }`), which no value may hold whole:
   OCaml refuses `Patterned patterns -> f patterns` ("the type of the
   inlined record could escape"). So a declared union's tag whose payload
   reached code holds whole, a pattern binding it to a name
   (Compile.function_made's `Patterned(patterns)`) or a build from a value
   that is no record literal or update (`Patterned(x)`), gets a record type
   of its own, `<union>_<tag>` (port/names.txt's `Module.Union.Tag` names
   it better), declared beside the union in its module, and the payload is
   that type (or the record the run declares of its fields and types, if
   one does). A record pattern and a literal still read and build it, as
   OCaml's `C { f = p }` takes a record argument as it takes an inline one.
   A union of a cut-over module (its OCaml is hand-owned) is left as it is.
   One entry, [name], once a run (main.ml), before the run's declared types
   are listed. *)

open Syntax

(* A tag of a declared union, its payload held whole somewhere. *)
type held = { union : string; tag : string }

let snake_join parts = String.concat "_" (List.filter (fun p -> p <> "") parts)

(* The declared union a checked type is, by name or by shape. *)
let union_of ~declared (t : Checked_type.t option) =
  match t with
  | Some (Checked_type.Named q) when List.exists (fun (d : Equality.declared) -> d.qualified = q) declared -> Some q
  | Some (Checked_type.Tag_union { tags; union_is_open = false } as shape) -> (
    match Equality.resolve declared shape with Some q -> Some q | None -> Equality.narrowing_of declared tags)
  | _ -> None

(* Whether [q]'s tag [tag] has one payload, a record written in place. *)
let has_record_payload ~declared q tag =
  match List.find_opt (fun (d : Equality.declared) -> d.qualified = q) declared with
  | Some { declaration = { definition = { shape = Type_tag_union tags; _ }; _ }; _ } ->
    List.exists (fun (g : tag_type) -> g.tag_name = tag && match g.payload_types with [ { shape = Type_record (_ :: _); _ } ] -> true | _ -> false) tags
  | _ -> false

(* The tags [d] holds the payload of whole. *)
let held_in ~declared ~(index : Checked_types.index) (d : definition) =
  let held union_type tag =
    match union_of ~declared union_type with
    | Some q when has_record_payload ~declared q tag -> Some { union = q; tag }
    | _ -> None
  in
  let from_patterns =
    List.filter_map
      (fun (p : pattern) ->
        match p.shape with
        | Tag_pattern { tag; payloads = [ { shape = Binding _; _ } ] } -> held (Option.bind p.span (Checked_types.pattern_type index)) tag
        | _ -> None)
      (Options.patterns_of d)
  in
  let from_builds =
    List.filter_map
      (fun (e : expression) ->
        match e.shape with
        | Call { callee = { shape = Tag tag; _ }; arguments = [ value ] }
          when tag <> "Ok" && tag <> "Err" && (match value.shape with Record _ -> false | _ -> true) ->
          held (Option.bind e.span (Checked_types.expression_type index)) tag
        | _ -> None)
      (Reachability.subexpressions d.definition_value)
  in
  from_patterns @ from_builds

(* The run's modules with each held payload a record type of its own, and
   what was named: (the tag, the new type's qualified name). [modules] are
   each module with its checked types and reached definitions; [seen_by]
   the modules each sees (imports.ml), whose declared types alone its
   code's unions are resolved against, so a twin shape in a module it never
   imports takes no mark. *)
let name names ~cut_over ~seen_by ~(declared : Equality.declared list) (modules : (roc_module * Checked_types.index * definition list) list) =
  let held =
    List.sort_uniq compare
      (List.concat_map
         (fun ((m : roc_module), index, reached) ->
           List.concat_map (held_in ~declared:(Equality.declared_in ~modules:(seen_by m.module_name) declared) ~index) reached)
         modules)
  in
  let named = ref [] in
  let rewrite (m : roc_module) =
    if List.mem m.module_name cut_over then m
    else
      let added = ref [] in
      let declaration (d : type_declaration) =
        let q = m.module_name ^ "." ^ d.type_name in
        match d.definition.shape with
        | Type_tag_union tags when List.exists (fun h -> h.union = q) held ->
          let tag (g : tag_type) =
            match g.payload_types with
            | [ ({ shape = Type_record (_ :: _ as fields); _ } as record) ] when List.mem { union = q; tag = g.tag_name } held -> (
              match Equality.record_owner (Equality.visible_to m declared) ~module_name:m.module_name fields with
              | Equality.Owned_by owner ->
                (* A record the module or one it imports declares
                   already, of these fields and types. *)
                named := !named @ [ ({ union = q; tag = g.tag_name }, owner) ];
                { g with payload_types = [ { record with shape = Type_name owner } ] }
              | Equality.Ambiguous _ | Equality.Unowned ->
              let key = q ^ "." ^ g.tag_name in
              let mechanical = snake_join [ Names.snake_case d.type_name; Names.snake_case g.tag_name ] in
              let type_name = if Names.is_renamed names key then fst (Names.value names key) else mechanical in
              added :=
                !added
                @ [ { type_declaration_span = d.type_declaration_span; named_for = Some (Printf.sprintf "the record %s's %s holds" d.type_name g.tag_name);
                      type_kind = Alias; type_name; type_parameters = []; definition = record } ];
              named := !named @ [ ({ union = q; tag = g.tag_name }, m.module_name ^ "." ^ type_name) ];
              { g with payload_types = [ { record with shape = Type_name (m.module_name ^ "." ^ type_name) } ] })
            | _ -> g
          in
          { d with definition = { d.definition with shape = Type_tag_union (List.map tag tags) } }
        | _ -> d
      in
      let type_declarations = List.map declaration m.type_declarations in
      { m with type_declarations = !added @ type_declarations }
  in
  let rewritten = List.map (fun (m, _, _) -> rewrite m) modules in
  (* The scope, wider than the case that asked for it: every record the
     transpiler named (any declaration with named_for: an annotation's
     anonymous record, a local record, an argument record), in every module
     not cut over, whose fields and field types are those of exactly one new
     payload record that module sees (Equality.record_owner over the visible
     ones), becomes an alias of that payload record. The case that asked:
     Instructions.boxed_updated_argument, the annotation's `{ ... }` of
     Bytecode's UpdateBoxed payload, named before the payload was, so a
     payload passed whole is the argument's type. Sound however wide: two
     OCaml records of the same fields and types are interchangeable but for
     their names, so an alias changes no value and no code, only which name
     the type checker accepts; a record the module declared itself (no
     named_for), and a twin of two payload records (no one owner), are left
     alone. *)
  let new_payloads = List.filter_map (fun (_, owner) -> if List.exists (fun (d : Equality.declared) -> d.qualified = owner) declared then None else Some owner) !named in
  let payload_declared = List.filter (fun (d : Equality.declared) -> List.mem d.qualified new_payloads) (Equality.declared_types rewritten) in
  let aliased (m : roc_module) =
    if List.mem m.module_name cut_over || payload_declared = [] then m
    else
      let declaration (d : type_declaration) =
        match (d.named_for, d.definition.shape) with
        | Some _, Type_record (_ :: _ as fields) when not (List.mem (m.module_name ^ "." ^ d.type_name) new_payloads) -> (
          match Equality.record_owner (Equality.visible_to m payload_declared) ~module_name:m.module_name fields with
          | Equality.Owned_by owner when owner <> m.module_name ^ "." ^ d.type_name ->
            { d with definition = { d.definition with shape = Type_name owner } }
          | _ -> d)
        | _ -> d
      in
      { m with type_declarations = List.map declaration m.type_declarations }
  in
  (List.map aliased rewritten, !named)
