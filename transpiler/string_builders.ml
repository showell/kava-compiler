(* String builders: the one rule that makes generated code build its strings
   in linear time. Roc appends in place to a Str it holds uniquely; the
   translation's `^` copies the whole string each time, so a Str grown one
   line at a time (AstLines' `Lines.out`) is quadratic in OCaml.

   The rule recognizes what the code does: a Str field of a record type (a
   place) whose every write is either a seed, a Str that does not come from
   the place, or an append, `Str.concat(own, s)` (or `own.concat(s)`, or an
   interpolation that starts with `own`), where `own` is the place's own
   value: that field read from a record, or a name a record pattern binds to
   it. Every other read of the place must be a final one: in a definition
   that appends to it nowhere, that no building definition calls, and not in
   a loop of a definition that builds it (final_read_reasons). Such a place becomes the support library's
   Rbuilder (roc_builtins/rbuilder.ml): the field's type is `Rbuilder.t`, a seed is
   `Rbuilder.of_string`, an append `Rbuilder.append`, a final read
   `Rbuilder.contents`. Rbuilder is a value, so the translation keeps Roc's
   meaning whatever the code does; the shape is what makes it fast.

   A place written by an append or a prepend that misses the shape is
   declined, with the reason, and stays a Str: a prepend, a read mid-build,
   the own value used any other way, a field name any other record shape of
   the run has (declared, nested, or written in an annotation), a type the
   run compares, or a pair or cut-over shape. `decide` is the one entry. translate.ml
   puts a `string-builder-declined` marker on the field's declaration.

   Fields only: a Str `var` grown in a loop has no customer yet
   (transpiler/README.md). *)

open Syntax

type place = { roc_type : string; field : string }

type t = {
  builders : place list;
  declined : (place * string) list;
  appends : ((string * int) * (expression * expression)) list;
      (** each append's written value, by its module and node, as its base (the own value) and what it appends *)
  bases : (string * int) list;  (** the nodes that are an append's base: own values read raw, never as contents *)
}

let empty = { builders = []; declined = []; appends = []; bases = [] }

type role = Builder | Declined of string | Plain

let role t ~roc_type ~field =
  let place = { roc_type; field } in
  if List.mem place t.builders then Builder
  else match List.assoc_opt place t.declined with Some why -> Declined why | None -> Plain

let append_of t ~module_name (value : expression) = List.assoc_opt (module_name, value.id) t.appends
let is_base t ~module_name (e : expression) = List.mem (module_name, e.id) t.bases

(* ---- walking: every expression and pattern inside a definition ---------- *)

let rec patterns_in (p : pattern) =
  p
  :: List.concat_map patterns_in
       (match p.shape with
       | Tag_pattern { payloads; _ } -> payloads
       | Tuple_pattern ps | List_pattern ps | Alternatives ps -> ps
       | Record_pattern fields -> List.map snd fields
       | As_pattern { inner; _ } -> [ inner ]
       | _ -> [])

(* An expression's direct parts: its expressions and the patterns it binds. *)
let children (e : expression) : expression list * pattern list =
  let statement (s : statement) =
    match s.shape with
    | Let { pattern; bound } -> ([ bound ], [ pattern ])
    | Var { initial; _ } -> ([ initial ], [])
    | Assign { assigned; _ } -> ([ assigned ], [])
    | Return x | Expression_statement x -> ([ x ], [])
    | While { condition; body } -> ([ condition; body ], [])
    | For { item; items; body } -> ([ items; body ], [ item ])
    | Annotation _ | Unread_statement _ -> ([], [])
  in
  match e.shape with
  | Integer _ | Fraction _ | Character _ | Variable _ | Tag _ | Unread _ -> ([], [])
  | String_literal parts -> (List.filter_map (function Interpolation x -> Some x | Text _ -> None) parts, [])
  | Call { callee; arguments } -> (callee :: arguments, [])
  | Method_call { receiver; arguments; _ } -> (receiver :: arguments, [])
  | Field_access { record; _ } -> ([ record ], [])
  | Binary { left; right; _ } -> ([ left; right ], [])
  | Not x | Negate x | Parenthesized x | Try_or_return x | Return_expression x | Crash x -> ([ x ], [])
  | Tuple xs | List_literal xs -> (xs, [])
  | If { condition; then_branch; else_branch } -> (condition :: then_branch :: Option.to_list else_branch, [])
  | Match { scrutinee; branches } ->
    (scrutinee :: List.concat_map (fun b -> Option.to_list b.guard @ [ b.body ]) branches, List.map (fun b -> b.pattern) branches)
  | Lambda { parameters; body } -> ([ body ], parameters)
  | Block statements ->
    let parts = List.map statement statements in
    (List.concat_map fst parts, List.concat_map snd parts)
  | Record { base; fields } -> (Option.to_list base @ List.map (fun f -> f.value) fields, [])

(* Every expression inside [e], itself first, and every pattern. *)
let rec walk (e : expression) =
  let expressions, patterns = children e in
  let inner = List.map walk expressions in
  (e :: List.concat_map fst inner, List.concat_map patterns_in patterns @ List.concat_map snd inner)

(* The ids of the expressions inside a loop's body or a lambda's (run once
   per item or per call), anywhere in [e]. *)
let rec looped ?(inside = false) (e : expression) =
  let own = if inside then [ e.id ] else [] in
  let loop_parts =
    match e.shape with
    | Lambda { body; _ } -> [ (body, true) ]
    | Block statements ->
      List.concat_map
        (fun (s : statement) ->
          match s.shape with
          | While { condition; body } -> [ (condition, true); (body, true) ]
          | For { items; body; _ } -> [ (items, inside); (body, true) ]
          | _ -> List.map (fun x -> (x, inside)) (fst (children { e with shape = Block [ s ] })))
        statements
    | _ -> List.map (fun x -> (x, inside)) (fst (children e))
  in
  own @ List.concat_map (fun (x, inside) -> looped ~inside x) loop_parts

(* The ids [looped] gives for a definition: its own parameters' lambda is
   the function itself, not a loop. *)
let looped_in (d : definition) =
  match d.definition_value.shape with Lambda { body; _ } -> looped body | _ -> looped d.definition_value

(* Every record shape written in a type: its fields, wherever it sits. *)
let rec record_shapes (t : type_expression) =
  match t.shape with
  | Type_record fields -> t :: List.concat_map (fun f -> record_shapes f.field_type) fields
  | Type_apply { arguments; _ } | Type_tuple arguments -> List.concat_map record_shapes arguments
  | Type_function { parameters; result } -> List.concat_map record_shapes (parameters @ [ result ])
  | Type_tag_union tags -> List.concat_map (fun tag -> List.concat_map record_shapes tag.payload_types) tags
  | Type_name _ | Type_variable _ | Unread_type _ -> []

(* ---- one place, over the run's definitions ------------------------------ *)

(* What one definition does with a place. *)
type use = {
  key : string;  (** `Module.function` *)
  appends : int;
  reads : bool;  (** a read that is no append's base: final, if nothing builds while it reads *)
  reads_in_loop : bool;
}

type finding = {
  mutable prepended : bool;  (** whether some write prepends to it: a builder's shape missed, so declined *)
  mutable reasons : string list;  (** why it is declined, first found first *)
  mutable found_appends : ((string * int) * (expression * expression)) list;
  mutable uses : use list;
}

(* [own]: whether an expression is the place's own value in this definition.
   The appended part of an interpolation is a node of its own, numbered past
   every node roc-ast numbers (negative), so it never meets one. *)
let append_parts ~own (v : expression) =
  match v.shape with
  | Call { callee = { shape = Variable { qualifier = Some "Str"; base = "concat" }; _ }; arguments = [ b; s ] } when own b -> Some (b, s)
  | Method_call { receiver = b; method_name = "concat"; arguments = [ s ] } when own b -> Some (b, s)
  | String_literal (Interpolation b :: rest) when own b -> Some (b, { v with id = -1 - v.id; shape = String_literal rest })
  | _ -> None

let prepended ~own (v : expression) =
  match v.shape with
  | Call { callee = { shape = Variable { qualifier = Some "Str"; base = "concat" }; _ }; arguments = [ _; b ] } -> own b
  | Method_call { method_name = "concat"; arguments = [ b ]; _ } -> own b
  | String_literal parts -> List.exists (function Interpolation b -> own b | Text _ -> false) parts
  | _ -> false

let examine field (finding : finding) ((module_name : string), (d : definition)) =
  let definition_name = module_name ^ "." ^ d.definition_name in
  let expressions, patterns = walk d.definition_value in
  let decline why = if not (List.mem why finding.reasons) then finding.reasons <- finding.reasons @ [ why ] in
  let bound =
    List.concat_map
      (fun (p : pattern) ->
        match p.shape with
        | Record_pattern fields ->
          List.filter_map
            (fun (label, (inner : pattern)) ->
              if label <> field then None
              else
                match inner.shape with
                | Binding name -> Some name
                | Wildcard -> None
                | _ ->
                  decline (Printf.sprintf "%s matches it against a pattern" definition_name);
                  None)
            fields
        | _ -> [])
      patterns
  in
  let own (e : expression) =
    match e.shape with
    | Field_access { field = f; _ } -> f = field
    | Variable { qualifier = None; base } -> List.mem base bound
    | _ -> false
  in
  let mentions_own (e : expression) = List.exists own (fst (walk e)) in
  let bases = ref [] and appends_here = ref 0 in
  List.iter
    (fun (e : expression) ->
      match e.shape with
      | Record { fields; _ } ->
        List.iter
          (fun (f : field_value) ->
            if f.label = field then
              match append_parts ~own f.value with
              | Some (b, s) ->
                if mentions_own s then decline (Printf.sprintf "%s appends its own value to it" definition_name)
                else begin
                  incr appends_here;
                  bases := b.id :: !bases;
                  finding.found_appends <- ((module_name, f.value.id), (b, s)) :: finding.found_appends
                end
              | None ->
                if prepended ~own f.value then begin
                  finding.prepended <- true;
                  decline (Printf.sprintf "%s prepends to it" definition_name)
                end
                else if mentions_own f.value then
                  decline (Printf.sprintf "%s builds it from its own value other than by appending" definition_name))
          fields
      | _ -> ())
    expressions;
  (* Every other use of the own value: a read, or a decline. *)
  let in_loop = looped_in d in
  let reads = ref false and reads_in_loop = ref false in
  List.iter
    (fun (e : expression) ->
      if own e && not (List.mem e.id !bases) then
        match e.shape with
        | Variable { base; _ } -> decline (Printf.sprintf "%s uses %s, its value, other than as an append's base" definition_name base)
        | _ ->
          if !appends_here > 0 then decline (Printf.sprintf "%s reads it mid-build" definition_name);
          reads := true;
          if List.mem e.id in_loop then reads_in_loop := true)
    expressions;
  if !appends_here > 0 || !reads then
    finding.uses <- { key = definition_name; appends = !appends_here; reads = !reads; reads_in_loop = !reads_in_loop } :: finding.uses

(* A definition's calls among the run's definitions, by `Module.function`:
   all of them, and those made inside a loop or a lambda. *)
type calls = { callees : string list; callees_in_loop : string list }

let call_graph (definitions : (string * definition) list) =
  let keys = List.map (fun (m, (d : definition)) -> m ^ "." ^ d.definition_name) definitions in
  List.map
    (fun (m, (d : definition)) ->
      let in_loop = looped_in d in
      let named =
        List.filter_map
          (fun (e : expression) ->
            match e.shape with
            | Variable n ->
              let key = match n.qualifier with None -> m ^ "." ^ n.base | Some q -> q ^ "." ^ n.base in
              if List.mem key keys then Some (key, List.mem e.id in_loop) else None
            | _ -> None)
          (fst (walk d.definition_value))
      in
      ( m ^ "." ^ d.definition_name,
        {
          callees = List.sort_uniq compare (List.map fst named);
          callees_in_loop = List.sort_uniq compare (List.filter_map (fun (k, l) -> if l then Some k else None) named);
        } ))
    definitions

(* A read is final only when nothing builds the place around it. The
   building definitions are those that append, and those that reach one
   through calls without passing a reading definition (a reader that calls
   the build, as AstLines.lines_of does, finishes it). The build's inside is
   a building definition some building definition calls. A reader called
   from the build's inside, or from a building definition's loop, is read
   once an append or an item, and a reader that reads in a loop while it
   reaches the build likewise: quadratic again, so declined. A reader the
   build's root calls once, after it, is final. *)
let final_read_reasons graph (uses : use list) =
  let appenders = List.filter_map (fun u -> if u.appends > 0 then Some u.key else None) uses in
  let readers = List.filter_map (fun u -> if u.reads then Some u.key else None) uses in
  let calls_of key = Option.value ~default:{ callees = []; callees_in_loop = [] } (List.assoc_opt key graph) in
  let building = ref appenders in
  let changed = ref true in
  while !changed do
    changed := false;
    List.iter
      (fun (key, calls) ->
        if (not (List.mem key !building)) && (not (List.mem key readers)) && List.exists (fun c -> List.mem c !building) calls.callees then begin
          building := key :: !building;
          changed := true
        end)
      graph
  done;
  let building = !building in
  let inside = List.filter (fun key -> List.exists (fun (caller, calls) -> List.mem caller building && List.mem key calls.callees) graph) building in
  List.concat_map
    (fun u ->
      if not u.reads then []
      else
        let callers =
          List.filter_map
            (fun (key, calls) ->
              if (List.mem key inside && List.mem u.key calls.callees) || (List.mem key building && List.mem u.key calls.callees_in_loop) then Some key
              else None)
            graph
        in
        (match callers with
         | [] -> []
         | caller :: _ -> [ Printf.sprintf "%s reads it while it is built (%s calls it for each piece)" u.key caller ])
        @
        if u.reads_in_loop && List.exists (fun c -> List.mem c building) (calls_of u.key).callees then
          [ Printf.sprintf "%s reads it in a loop while it builds it" u.key ]
        else [])
    uses

(* Why a type must keep its Roc shape, if it must: a cut-over module's type,
   a cut-over shape, or a pair. *)
let excluded ~cut_over ~shapes ~pairs (d : Equality.declared) =
  let fields = match d.declaration.definition.shape with Type_record fields -> List.map (fun f -> f.field_name) fields | _ -> [] in
  if List.mem d.module_name cut_over then Some (d.qualified ^ " is a cut-over module's type")
  else if Cut_over_shapes.groups_of shapes ~holder:d.qualified <> [] || Cut_over_shapes.is_group_type shapes d.qualified then
    Some (d.qualified ^ " is a cut-over shape (port/cut_over_shapes.txt)")
  else if List.exists (fun pair -> List.sort compare pair = List.sort compare fields) pairs then
    Some (d.qualified ^ " is a pair (port/pairs.txt)")
  else None

(* The run's decision, the rule's one entry. [declared]: the run's declared
   types (Equality.declared_types, anonymous ones named); [definitions]: the
   reachable definitions, each with its module's name; [cut_over], [shapes]
   and [pairs]: what keeps a type in its Roc shape; [compared]: the types
   the run compares with `==`, its derived equalities' closure (Rbuilder
   has no equality, and a derived one would compare versions, not texts). *)
let decide ~(declared : Equality.declared list) ~(definitions : (string * definition) list) ~cut_over ~shapes ~pairs ~compared =
  let graph = call_graph definitions in
  (* Every record shape the run writes: declared, nested, annotated. *)
  let written =
    List.concat_map (fun (d : Equality.declared) -> record_shapes d.declaration.definition) declared
    @ List.concat_map
        (fun (_, (d : definition)) ->
          let annotations =
            Option.to_list d.annotation
            @ List.concat_map
                (fun (e : expression) ->
                  match e.shape with
                  | Block statements ->
                    List.filter_map (fun (s : statement) -> match s.shape with Annotation { annotation; _ } -> Some annotation | _ -> None) statements
                  | _ -> [])
                (fst (walk d.definition_value))
          in
          List.concat_map record_shapes annotations)
        definitions
  in
  let shape_name (shape : type_expression) =
    match List.find_opt (fun (d : Equality.declared) -> d.declaration.definition == shape) declared with
    | Some d -> d.qualified
    | None -> "a record shape written in a type"
  in
  List.fold_left
    (fun t (d : Equality.declared) ->
      match d.declaration.definition.shape with
      | Type_record fields ->
        let roc_type = d.qualified in
        List.fold_left
          (fun t (f : record_field_type) ->
            match f.field_type.shape with
            | Type_name "Str" ->
              let finding = { prepended = false; reasons = []; found_appends = []; uses = [] } in
              List.iter (examine f.field_name finding) definitions;
              let place = { roc_type; field = f.field_name } in
              let sharers =
                List.filter
                  (fun (shape : type_expression) ->
                    shape != d.declaration.definition
                    && match shape.shape with Type_record others -> List.exists (fun (o : record_field_type) -> o.field_name = f.field_name) others | _ -> false)
                  written
              in
              let appended = List.exists (fun u -> u.appends > 0) finding.uses in
              let reasons =
                (match sharers with [] -> [] | other :: _ -> [ "its field name is shared with " ^ shape_name other ])
                @ (match excluded ~cut_over ~shapes ~pairs d with Some why -> [ why ] | None -> [])
                @ (if List.mem roc_type compared then [ "the run compares " ^ roc_type ^ " with ==" ] else [])
                @ finding.reasons
                @ final_read_reasons graph finding.uses
              in
              (* Only a place something appends or prepends to is a candidate. *)
              if (not appended) && not finding.prepended then t
              else if reasons <> [] then { t with declined = t.declined @ [ (place, String.concat "; " reasons) ] }
              else
                {
                  t with
                  builders = t.builders @ [ place ];
                  appends = t.appends @ List.rev finding.found_appends;
                  bases = t.bases @ List.map (fun ((m, _), ((b : expression), _)) -> (m, b.id)) finding.found_appends;
                }
            | _ -> t)
          t fields
      | _ -> t)
    empty declared
