(* Pass 3, options (docs/PLAN.md, "Passes from the hand cleanup"): an
   anonymous union of two tags, one with a single payload and one bare, is
   OCaml's `option`, decided once for the run.

   The hand cleanup turned every such union into an option (postfix's
   `No_step | Stepped of step` is `step option`; Ast's eight). This decides
   which of the run's unions become one: a union becomes `payload option`
   when

   - it is anonymous: the transpiler named it (anonymous_types.ml,
     local_records.ml), so no Roc name and no other module's hand code
     depends on its constructors;
   - it is declared in a module the run translates, not a cut-over one;
   - it has exactly two tags, one with exactly one payload and one bare;
   - no printer (port/printers.txt) holds a value of it: a printer prints
     a tag's name, which an option no longer has;
   - neither tag is ever built or matched with a record literal as its
     payload (`Tag({ ... })`), which the translation writes as an inline
     record, a form `Some` can't take.

   Then the type is `payload option` (an alias, so every place that names
   it keeps its name), the payload's tag is `Some` and the bare one `None`,
   in expressions and patterns alike. `decide` is the one entry; translate.ml
   asks `find` at a type declaration, `written_tag` at a typed constructor
   and `untyped_tag` at an untyped one. This module is also the one home of
   the inline-record forms (`inline_record_build`, `inline_record_match`),
   which translate.ml writes and an option can't take.

   Not here yet (docs/PLAN.md's design): the tags no code builds, and a Try
   whose error is one bare tag; a local Result of that shape is already an
   option (Checked_type.is_optional_result). *)

open Syntax

(* An option-shaped union: its tag with the payload, its bare tag, and the
   payload's type. *)
type option_union = { some_tag : string; none_tag : string; payload_type : type_expression }

type t = {
  unions : (string * option_union) list;  (** by qualified Roc name, `Parser.postfix_no_step_stepped` *)
  declined : (string * string) list;  (** option-shaped unions left plain, each with why (main.exe prints them) *)
}

let empty = { unions = []; declined = [] }

(* Why `<payload> option` can't be written for this payload type, if it
   can't: type_text writes a record or a union unparenthesized, and a type
   variable the alias doesn't declare. *)
let unwritable_payload (payload_type : type_expression) =
  match payload_type.shape with
  | Type_name _ | Type_apply _ | Type_function _ | Type_record [] -> None
  | Type_record _ -> Some "its payload is a record literal type, and `{ ... } option` is no OCaml type"
  | Type_tag_union _ -> Some "its payload is a union written in place, and `A | B option` is no OCaml type"
  | Type_variable v -> Some ("its payload is the type variable " ^ v ^ ", which the alias doesn't declare")
  | Unread_type _ -> Some "its payload's type wasn't read"

(* The two tags' roles, when the union has the shape. *)
let shape_of (tags : tag_type list) =
  match tags with
  | [ { tag_name = a; payload_types = [ payload ] }; { tag_name = b; payload_types = [] } ]
  | [ { tag_name = b; payload_types = [] }; { tag_name = a; payload_types = [ payload ] } ] ->
    Some { some_tag = a; none_tag = b; payload_type = payload }
  | _ -> None

(* Every pattern under [p], [p] included. *)
let rec subpatterns (p : pattern) =
  p
  :: (match p.shape with
     | Tag_pattern { payloads; _ } -> List.concat_map subpatterns payloads
     | Tuple_pattern items | Alternatives items -> List.concat_map subpatterns items
     | Record_pattern fields -> List.concat_map (fun (_, q) -> subpatterns q) fields
     | _ -> [])

(* The patterns a definition holds: branches', lambdas', lets' and fors'. *)
let patterns_of (d : definition) =
  List.concat_map
    (fun (e : expression) ->
      match e.shape with
      | Match { branches; _ } -> List.concat_map (fun (b : branch) -> subpatterns b.pattern) branches
      | Lambda { parameters; _ } -> List.concat_map subpatterns parameters
      | Block statements ->
        List.concat_map
          (fun (s : statement) ->
            match s.shape with Let { pattern; _ } -> subpatterns pattern | For { item; _ } -> subpatterns item | _ -> [])
          statements
      | _ -> [])
    (Reachability.subexpressions d.definition_value)

(* A tag built with a record literal as its one payload (`Local({ hops,
   index })`), which translate.ml writes as OCaml's inline record: the tag. *)
let inline_record_build (e : expression) =
  match e.shape with
  | Call { callee = { shape = Tag tag; _ }; arguments = [ { shape = Record { base = None; _ }; _ } ] } when tag <> "Ok" && tag <> "Err" -> Some tag
  | _ -> None

(* A tag matched with a record pattern as its one payload, translate.ml's
   inline record pattern: the tag. *)
let inline_record_match (p : pattern) =
  match p.shape with
  | Tag_pattern { tag; payloads = [ { shape = Record_pattern _; _ } ] } when tag <> "Ok" && tag <> "Err" -> Some tag
  | _ -> None

(* The tags built or matched as inline records. *)
let inline_record_tags (definitions : definition list) =
  List.concat_map
    (fun (d : definition) ->
      List.filter_map inline_record_build (Reachability.subexpressions d.definition_value)
      @ List.filter_map inline_record_match (patterns_of d))
    definitions

(* The declared unions a printer's expressions have as their checked type. *)
let printed_unions ~declared ~(index : Checked_types.index) (definitions : definition list) =
  List.filter_map
    (fun (e : expression) ->
      match Option.bind e.span (Checked_types.expression_type index) with
      | Some (Checked_type.Named n) when String.contains n '.' -> Some n
      | Some (Checked_type.Tag_union _ as t) -> Equality.resolve declared t
      | _ -> None)
    (List.concat_map (fun (d : definition) -> Reachability.subexpressions d.definition_value) definitions)

(* [modules]: each module of the run, with its checked types and its reached
   definitions; [declared]: the run's declared types, the anonymous ones
   named; [printers]: port/printers.txt's modules; [compared]: the declared
   types whose derived equality the run needs (equality.ml derives a
   union's equality by its constructors, which an option has none of), so
   a compared union stays plain. main.ml decides twice, the second time
   with the run's compared types, as it does the string builders. *)
let decide ~compared ~declared ~cut_over ~printers ~(modules : (roc_module * Checked_types.index * definition list) list) =
  let printed =
    List.concat_map
      (fun ((m : roc_module), index, reached) -> if List.mem m.module_name printers then printed_unions ~declared ~index reached else [])
      modules
  in
  let record_tags = inline_record_tags (List.concat_map (fun (_, _, reached) -> reached) modules) in
  let declined = ref [] in
  let unions =
    List.concat_map
      (fun ((m : roc_module), _, _) ->
        if List.mem m.module_name cut_over then []
        else
          List.filter_map
            (fun (d : type_declaration) ->
              let qualified = m.module_name ^ "." ^ d.type_name in
              match (d.named_for, d.definition.shape) with
              | Some _, Type_tag_union tags -> (
                match shape_of tags with
                | Some o
                  when (not (List.mem qualified printed))
                       && (not (List.mem qualified compared))
                       && (not (List.mem o.some_tag record_tags))
                       && not (List.mem o.none_tag record_tags) -> (
                  match unwritable_payload o.payload_type with
                  | None -> Some (qualified, o)
                  | Some why ->
                    declined := (qualified, why) :: !declined;
                    None)
                | _ -> None)
              | _ -> None)
            m.type_declarations)
      modules
  in
  { unions; declined = List.rev !declined }

(* The option a declared union is, if any. *)
let find t qualified = List.assoc_opt qualified t.unions

(* An option's tag as the translation writes it. *)
type written = Some_tag | None_tag

let written_text = function Some_tag -> "Some" | None_tag -> "None"

(* What a tag of [roc_type] is written as, when its union is an option. *)
let written_tag t ~roc_type tag =
  match find t roc_type with
  | Some o when tag = o.some_tag -> Some Some_tag
  | Some o when tag = o.none_tag -> Some None_tag
  | _ -> None

(* A tag no one union was found for (no checked type, or a narrowing
   several unions hold), read by the run's declared unions that have it
   ([declared_unions]: each qualified, with its tags). *)
type untyped_reading = Written of written | Ambiguous_option of string list | Plain

let untyped_tag t ~declared_unions tag =
  let candidates = List.filter_map (fun (q, tags) -> if List.mem tag tags then Some q else None) declared_unions in
  let roles = List.map (fun q -> written_tag t ~roc_type:q tag) candidates in
  match roles with
  | Some role :: rest when List.for_all (fun r -> r = Some role) rest ->
    (* One union, an option; or several, each an option giving the tag one role. *)
    Written role
  | _ when List.exists Option.is_some roles -> Ambiguous_option candidates
  | _ -> Plain
