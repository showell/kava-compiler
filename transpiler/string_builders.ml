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
   that appends to it nowhere. Such a place becomes the support library's
   Rbuilder (lib/rbuilder.ml): the field's type is `Rbuilder.t`, a seed is
   `Rbuilder.of_string`, an append `Rbuilder.append`, a final read
   `Rbuilder.contents`. Rbuilder is a value, so the translation keeps Roc's
   meaning whatever the code does; the shape is what makes it fast.

   A place written by an append or a prepend that misses the shape is
   declined, with the reason, and stays a Str: a prepend, a read mid-build,
   the own value used any other way, a field name another record type
   shares, a type the run compares or a pair or cut-over shape. translate.ml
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
       | Tuple_pattern ps | Alternatives ps -> ps
       | Record_pattern fields -> List.map snd fields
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

(* ---- one place, over the run's definitions ------------------------------ *)

type finding = {
  mutable append_count : int;
  mutable prepended : bool;  (** whether some write prepends to it: a builder's shape missed, so declined *)
  mutable reasons : string list;  (** why it is declined, first found first *)
  mutable found_appends : ((string * int) * (expression * expression)) list;
}

(* [own]: whether an expression is the place's own value in this definition. *)
let append_parts ~own (v : expression) =
  match v.shape with
  | Call { callee = { shape = Variable { qualifier = Some "Str"; base = "concat" }; _ }; arguments = [ b; s ] } when own b -> Some (b, s)
  | Method_call { receiver = b; method_name = "concat"; arguments = [ s ] } when own b -> Some (b, s)
  | String_literal (Interpolation b :: rest) when own b -> Some (b, { v with id = -v.id; shape = String_literal rest })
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
  finding.append_count <- finding.append_count + !appends_here;
  (* Every other use of the own value: a final read, or a decline. *)
  List.iter
    (fun (e : expression) ->
      if own e && not (List.mem e.id !bases) then
        match e.shape with
        | Variable { base; _ } -> decline (Printf.sprintf "%s uses %s, its value, other than as an append's base" definition_name base)
        | _ -> if !appends_here > 0 then decline (Printf.sprintf "%s reads it mid-build" definition_name))
    expressions

(* The run's decision. [records]: every declared record type of the run, by
   its qualified Roc name, with its fields; [definitions]: the reachable
   definitions, each with its module's name; [excluded]: a type that must keep
   its Roc shape (a pair, a cut-over type), with why. *)
let find ~(records : (string * record_field_type list) list) ~(definitions : (string * definition) list)
    ~(excluded : string -> string option) =
  List.fold_left
    (fun t (roc_type, fields) ->
      List.fold_left
        (fun t (f : record_field_type) ->
          match f.field_type.shape with
          | Type_name "Str" ->
            let finding = { append_count = 0; prepended = false; reasons = []; found_appends = [] } in
            List.iter (examine f.field_name finding) definitions;
            let place = { roc_type; field = f.field_name } in
            let sharers =
              List.filter_map
                (fun (other, other_fields) ->
                  if other <> roc_type && List.exists (fun (o : record_field_type) -> o.field_name = f.field_name) other_fields then Some other
                  else None)
                records
            in
            let reasons =
              (match sharers with [] -> [] | other :: _ -> [ "its field name is shared with " ^ other ])
              @ (match excluded roc_type with Some why -> [ why ] | None -> [])
              @ finding.reasons
            in
            (* Only a place something appends or prepends to is a candidate. *)
            if finding.append_count = 0 && not finding.prepended then t
            else if reasons <> [] then { t with declined = t.declined @ [ (place, String.concat "; " reasons) ] }
            else
              {
                t with
                builders = t.builders @ [ place ];
                appends = t.appends @ List.rev finding.found_appends;
                bases = t.bases @ List.map (fun ((m, _), ((b : expression), _)) -> (m, b.id)) finding.found_appends;
              }
          | _ -> t)
        t fields)
    empty records

(* A builder whose type the run compares with `==` is declined: Rbuilder
   has no equality, and a derived one would compare versions, not texts. *)
let without_compared t compared =
  let kept, dropped = List.partition (fun p -> not (List.mem p.roc_type compared)) t.builders in
  { t with builders = kept; declined = t.declined @ List.map (fun p -> (p, "the run compares " ^ p.roc_type ^ " with ==")) dropped }
