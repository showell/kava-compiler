(* The run's one visibility rule: a module sees itself and the modules it
   imports, directly or through others, so its code's types are theirs
   alone, and a shape only a module it never imports declares is no type of
   its (main.ml's local records and translation environments, the second
   merge's owners in duplicate_unions.ml, payload_records.ml's unions).
   [imports_of] gives a module's imports as the run holds them, [] for a
   module outside the run, whose own imports are therefore not followed
   ([outside_run] names those). *)

(* The modules [from] sees, [from] first. [memo], when given, keeps each
   answer, so a pass that asks many times walks the graph once a module. *)
let seen_by ?memo ~imports_of from =
  match Option.bind memo (fun memo -> Hashtbl.find_opt memo from) with
  | Some seen -> seen
  | None ->
    let rec reach seen = function
      | [] -> List.rev seen
      | m :: rest -> if List.mem m seen then reach seen rest else reach (m :: seen) (imports_of m @ rest)
    in
    let seen = reach [] [ from ] in
    Option.iter (fun memo -> Hashtbl.replace memo from seen) memo;
    seen

(* Of the modules [from] sees, those outside the run ([in_run] false): the
   closure stops at each, since the run doesn't hold its imports. *)
let outside_run ~in_run ~imports_of from = List.filter (fun m -> not (in_run m)) (seen_by ~imports_of from)

(* The types [m] named itself ([named]: its anonymous and local types) that
   are twins of a type the run declares in a module [m] doesn't see, when
   [m]'s closure stops at a module outside the run: each as a line saying
   why and how to fix it. A twin of an unseen module's type is the rule's
   aim when [m] truly can't name that type (Inspect's own `[After, Before,
   Same]`); past a module outside the run it may be one [m] holds values of
   through that module (Ast's, from Parser.program_of, with only Parser
   imported), and the twin then fails OCaml's build with no reason given,
   so the run stops here, saying it. *)
let twins_past_the_run ~in_run ~imports_of ~(declared : Equality.declared list) (m : Syntax.roc_module) (named : Syntax.type_declaration list) =
  match outside_run ~in_run ~imports_of m.module_name with
  | [] -> []
  | outside ->
    let seen = seen_by ~imports_of m.module_name in
    let unseen = List.filter (fun (d : Equality.declared) -> not (List.mem d.module_name seen)) declared in
    List.filter_map
      (fun (d : Syntax.type_declaration) ->
        let owners =
          match d.definition.shape with
          | Syntax.Type_record fields -> Equality.record_owner unseen ~module_name:m.module_name fields
          | Syntax.Type_tag_union tags -> Equality.union_owner unseen ~module_name:m.module_name tags
          | _ -> Equality.Unowned
        in
        let twin_of =
          match owners with Equality.Owned_by q -> [ q ] | Equality.Ambiguous qs -> qs | Equality.Unowned -> []
        in
        if twin_of = [] then None
        else
          Some
            (Printf.sprintf
               "%s names its own %s.%s, the shape of %s, which %s doesn't see; its imports reach %s, outside the run, whose own imports the run doesn't follow, so if %s holds that type through %s it can't name it: import the type's module in %s's Roc, or put %s in the run (a cut-over module in front_end/, or a target)"
               m.module_name m.module_name d.type_name (String.concat " or " twin_of) m.module_name (String.concat ", " outside)
               m.module_name (String.concat ", " outside) m.module_name (String.concat ", " outside)))
      named
