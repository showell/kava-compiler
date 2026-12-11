(* Open unions closed by an annotation (docs/PLAN.md, "Generalized local
   lambdas", rule 5): an annotated definition whose body's values Roc left
   open (`name = match ... { ... => Named(word); _ => Patterned }`, put in a
   record the result's List(KavaChecks.Parameter) holds). Each open union in
   it with exactly the tags and payloads of one union the annotation reaches
   is that union. A node is rewritten only when that closes it whole. One
   entry ([close]), run by main.ml once a module after generalized_lambdas.ml,
   writing into the module's checked types. *)

open Syntax

(* The declared unions an annotation reaches: those it names, and those
   the declared types it names hold, transitively. *)
let unions_reached declared ~module_name (annotation : type_expression) =
  let seen = ref [] in
  let rec walk ~module_name (t : type_expression) =
    let named n =
      let q = Equality.qualify ~module_name n in
      match List.find_opt (fun (d : Equality.declared) -> d.qualified = q) declared with
      | Some d when not (List.mem d !seen) ->
        seen := d :: !seen;
        walk ~module_name:d.module_name d.declaration.definition
      | _ -> ()
    in
    match t.shape with
    | Type_name n -> named n
    | Type_apply { constructor; arguments } -> named constructor; List.iter (walk ~module_name) arguments
    | Type_function { parameters; result } -> List.iter (walk ~module_name) parameters; walk ~module_name result
    | Type_record fields -> List.iter (fun f -> walk ~module_name f.field_type) fields
    | Type_tag_union tags -> List.iter (fun (g : tag_type) -> List.iter (walk ~module_name) g.payload_types) tags
    | Type_tuple items -> List.iter (walk ~module_name) items
    | Type_variable _ | Unread_type _ -> ()
  in
  walk ~module_name annotation;
  List.filter (fun (d : Equality.declared) -> match d.declaration.definition.shape with Type_tag_union _ -> true | _ -> false) !seen

(* [t] with each open union that has exactly the tags (and payloads) of one
   of [unions] closed as that union, and a constraint dropped once nothing
   it constrains is left. *)
let rec closed unions (t : Checked_type.t) : Checked_type.t =
  let c = closed unions in
  match t with
  | Tag_union { tags; union_is_open } -> (
    let tags = List.map (fun (n, ps) -> (n, List.map c ps)) tags in
    let shut = Checked_type.Tag_union { tags; union_is_open = false } in
    if not union_is_open then shut
    else
      match List.filter (fun (u : Equality.declared) -> Equality.resolve [ u ] shut = Some u.qualified) unions with
      | [ u ] -> Named u.qualified
      | _ -> Tag_union { tags; union_is_open })
  | Constrained { constrained; constraints } ->
    let inner = c constrained in
    if Generalized_lambdas.is_generalized inner then Constrained { constrained = inner; constraints } else inner
  | Record { fields; record_is_open } -> Record { fields = List.map (fun (l, f) -> (l, c f)) fields; record_is_open }
  | Applied { constructor; arguments } -> Applied { constructor; arguments = List.map c arguments }
  | Function { parameters; result } -> Function { parameters = List.map c parameters; result = c result }
  | Tuple items -> Tuple (List.map c items)
  | Named _ | Type_variable _ -> t

let inside (span : Span.t) (outer : Span.t) =
  compare (outer.start.line, outer.start.column) (span.start.line, span.start.column) <= 0
  && compare (span.stop.line, span.stop.column) (outer.stop.line, outer.stop.column) <= 0

(* The pass's one entry: each annotated definition of [definitions] (of
   module [module_name]) with its open unions closed by its annotation, in
   [index]; only the nodes inside the definition's own span. *)
let close ~module_name ~index ~declared (definitions : definition list) =
  List.iter
    (fun (d : definition) ->
      match (d.annotation, d.definition_span) with
      | Some annotation, Some outer ->
        let unions = unions_reached declared ~module_name annotation in
        let rewrites =
          Hashtbl.fold
            (fun span typed acc ->
              if not (inside span outer) then acc
              else
                let changed = ref false in
                let typed =
                  List.map
                    (fun (x : Checked_types.typed) ->
                      if Generalized_lambdas.is_generalized x.checked then
                        let t = closed unions x.checked in
                        if Generalized_lambdas.is_generalized t then x else (changed := true; { x with checked = t })
                      else x)
                    typed
                in
                if !changed then (span, typed) :: acc else acc)
            index []
        in
        List.iter (fun (span, typed) -> Hashtbl.replace index span typed) rewrites
      | _ -> ())
    definitions
