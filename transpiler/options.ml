(* Pass 3, options (docs/PLAN.md, "Passes from the hand cleanup"): an
   anonymous union of two tags, one with a single payload and one bare, is
   OCaml's `option`, decided once for the run.

   The hand cleanup turned every such union into an option (postfix's
   `No_step | Stepped of step` is `step option`; Ast's eight). This decides
   which of the run's unions become one: a union becomes `payload option`
   when

   - it is anonymous: the transpiler named it (anonymous_types.ml,
     local_records.ml), so no Roc name depends on its constructors (that
     no hand-owned module reads them is assumed, not checked: the names
     check's context leaves out front_end/'s modules that read the output);
   - it is declared in a module the run translates, not a cut-over one;
   - it has exactly two tags, one with exactly one payload and one bare;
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

   A printer may hold an option: it prints its own string literals, never
   a constructor's name, since the transpiler has no Inspect (`dbg`,
   `Inspect.to_str` are an unbound module, a build error). Inspect support
   must bring back a rule that no printed value's type is an option.

   Pass 3's dead-tag step, which runs before this one, is its own module
   (dead_tags.ml, `Dead_tags.remove`). This one also decides:

   - A Try whose error is one bare tag (`decide`'s `option_error_tags`): its
     type is `ok option`, Ok x is Some x and Err Tag None, in expressions
     and patterns, wherever the checked type is that Try; translate.ml asks
     `is_optional_error` at a written Try and `is_optional_result` at Ok and
     Err. A `?`, a method, an operator or a builtin reading it, an Err built
     from a value, or an Err arm binding the error keeps it a result
     (`error_tags_declined`). A local Result of that shape was an option
     already (Checked_type.is_local_optional_result). *)

open Syntax

(* An option-shaped union: its tag with the payload, its bare tag, and the
   payload's type. *)
type option_union = { some_tag : string; none_tag : string; payload_type : type_expression }

type t = {
  unions : (string * option_union) list;  (** by qualified Roc name, `Parser.postfix_no_step_stepped` *)
  declined : (string * string) list;  (** option-shaped unions left plain, each with why (main.exe prints them) *)
  option_error_tags : string list;
      (** the bare tags a Try whose error is that tag alone is an option for (`Supported`: Try(Str, [Supported]) is `Rstr.t option`) *)
  error_tags_declined : (string * string) list;  (** such tags whose Try stays a result, each with why (main.exe prints them) *)
}

let empty = { unions = []; declined = []; option_error_tags = []; error_tags_declined = [] }

(* Why `<payload> option` can't be written for this payload type, if it
   can't: type_text writes a record or a union unparenthesized, and a type
   variable the alias doesn't declare. *)
let unwritable_payload (payload_type : type_expression) =
  match payload_type.shape with
  | Type_name _ | Type_apply _ | Type_function _ | Type_record [] | Type_tuple _ -> None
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
     | Tuple_pattern items | List_pattern items | Alternatives items -> List.concat_map subpatterns items
     | Record_pattern fields -> List.concat_map (fun (_, q) -> subpatterns q) fields
     | As_pattern { inner; _ } -> subpatterns inner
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
   index })`), or a record update (`Iteration({ ..walk, next: next })`),
   which translate.ml writes as OCaml's inline record: the tag. *)
let inline_record_build (e : expression) =
  match e.shape with
  | Call { callee = { shape = Tag tag; _ }; arguments = [ { shape = Record _; _ } ] } when tag <> "Ok" && tag <> "Err" -> Some tag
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

(* The error tag of a checked `Try(ok, [Tag])` whose error is one bare tag. *)
let lone_error_tag (c : Checked_type.t option) =
  match c with
  | Some (Checked_type.Applied { constructor = "Try"; arguments = [ _; Tag_union { tags = [ (tag, []) ]; _ } ] }) -> Some tag
  | _ -> None

(* Why each lone error tag's Try can't become an option where the run uses
   it, from the checked types: a `?` would have to carry the error on; an
   Err built from a value other than the tag would drop an evaluation; an
   Err arm binding the error would bind nothing; a method, an operator, a
   builtin or a cut-over module's hand OCaml reading the value, or Ok or Err
   passed as a function, would read or write it as a result. [run_modules]
   are the modules the run translates (a call qualified by another is a
   builtin's or hand OCaml's). Each why names the function it is in
   ([module_name]'s): the decision is the tag's for the whole run, so the
   report must say which function made it (docs/PLAN.md, "Run-wide
   decisions"). *)
let uses_keeping_result ~run_modules ~module_name (index : Checked_types.index) (definitions : definition list) =
  let typed (e : expression) = lone_error_tag (Option.bind e.span (Checked_types.expression_type index)) in
  let pattern_typed (p : pattern) = lone_error_tag (Option.bind p.span (Checked_types.pattern_type index)) in
  let found = ref [] in
  let within = ref "" in
  let note tag why = match tag with Some t -> found := (t, why ^ " (in " ^ !within ^ ")") :: !found | None -> () in
  List.iter
    (fun (d : definition) ->
      within := module_name ^ "." ^ d.definition_name;
      let callees =
        List.filter_map (fun (e : expression) -> match e.shape with Call { callee; _ } -> Some callee.id | _ -> None) (Reachability.subexpressions d.definition_value)
      in
      List.iter
        (fun (e : expression) ->
          match e.shape with
          | Try_or_return inner -> note (typed inner) "a `?` carries its error on"
          | Tag ("Ok" | "Err") when not (List.mem e.id callees) -> (
            (* Ok or Err passed as a function: the translation writes the
               result's constructor, never Some or None. *)
            match Option.bind e.span (Checked_types.expression_type index) with
            | Some (Checked_type.Function { result; _ }) -> note (lone_error_tag (Some result)) "Ok or Err is passed as a function"
            | _ -> ())
          | Call { callee = { shape = Tag "Err"; _ }; arguments } ->
            if not (List.for_all (fun (a : expression) -> match a.shape with Tag _ -> true | _ -> false) arguments) then
              note (typed e) "an Err is built from a value, not the tag"
          | Method_call { receiver; arguments; _ } ->
            List.iter (fun a -> note (typed a) "a method reads it") (receiver :: arguments)
          | Binary { left; right; _ } -> List.iter (fun a -> note (typed a) "an operator reads it") [ left; right ]
          | Call { callee = { shape = Variable { qualifier = Some q; _ }; _ }; arguments } when not (List.mem q run_modules) ->
            List.iter (fun a -> note (typed a) ("a builtin or hand-owned function of " ^ q ^ " reads it")) arguments
          | _ -> ())
        (Reachability.subexpressions d.definition_value);
      (* A method's result given as the function's own (KavaOwnershipPaths'
         `tracked_of = |path, variable| path.find_first(...)`): the library's
         result, which the function would have to give as its option. *)
      (match d.definition_value.shape with
       | Lambda { body; _ } ->
         let positions = Faults.result_positions ~scope:() ~enter:(fun () _ -> ()) ~carries:(fun () _ -> false) body in
         List.iter
           (fun (e : expression) -> match e.shape with Method_call _ -> note (typed e) "a method's result is the function's result" | _ -> ())
           positions.given
       | _ -> ());
      List.iter
        (fun (p : pattern) ->
          match p.shape with
          | Tag_pattern { tag = "Err"; payloads } ->
            if not (List.for_all (fun (q : pattern) -> match q.shape with Tag_pattern _ | Wildcard -> true | _ -> false) payloads) then
              note (pattern_typed p) "an Err arm binds the error"
          | _ -> ())
        (patterns_of d))
    definitions;
  !found


(* [modules]: each module of the run, with its checked types and its reached
   definitions, the anonymous types named; [compared]: the declared
   types whose derived equality the run needs (equality.ml derives a
   union's equality by its constructors, which an option has none of), so
   a compared union stays plain. main.ml decides twice, the second time
   with the run's compared types, as it does the string builders. *)
let decide ~cut_over_options ~compared ~cut_over ~(modules : (roc_module * Checked_types.index * definition list) list) =
  let record_tags = inline_record_tags (List.concat_map (fun (_, _, reached) -> reached) modules) in
  let declined = ref [] in
  let unions =
    List.concat_map
      (fun ((m : roc_module), _, _) ->
        let is_cut_over = List.mem m.module_name cut_over in
          List.filter_map
            (fun (d : type_declaration) ->
              let qualified = m.module_name ^ "." ^ d.type_name in
              match (d.named_for, d.definition.shape) with
              | Some _, Type_tag_union tags when is_cut_over -> (
                (* A cut-over module's union is an option only where its hand
                   OCaml made it one (port/cut_over_shapes.txt). *)
                match shape_of tags with
                | Some o when List.mem qualified cut_over_options -> Some (qualified, o)
                | _ -> None)
              | Some _, Type_tag_union tags -> (
                match shape_of tags with
                | Some o
                  when (not (List.mem qualified compared))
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
  (* A Try whose error is one bare tag (after the dead-tag step) is
     `ok option`: Ok x is Some x, Err Tag None. The tag's union must be the
     run's own (anonymous, in a translated module), and no union the run
     doesn't own may be that tag alone; a compared union stays a result. *)
  let lone_unions =
    List.concat_map
      (fun ((m : roc_module), _, _) ->
        List.filter_map
          (fun (d : type_declaration) ->
            match d.definition.shape with
            | Type_tag_union [ { tag_name; payload_types = [] } ] ->
              let qualified = m.module_name ^ "." ^ d.type_name in
              Some (tag_name, qualified, d.named_for <> None && not (List.mem m.module_name cut_over))
            | _ -> None)
          m.type_declarations)
      modules
  in
  (* The modules whose functions are translated with the run: a call into a
     cut-over one is hand OCaml, which takes a result. *)
  let run_modules = List.filter (fun n -> not (List.mem n cut_over)) (List.map (fun ((m : roc_module), _, _) -> m.module_name) modules) in
  let uses = List.concat_map (fun ((m : roc_module), index, reached) -> uses_keeping_result ~run_modules ~module_name:m.module_name index reached) modules in
  let error_tags_declined = ref [] in
  let option_error_tags =
    List.sort_uniq compare
      (List.filter_map
         (fun (tag, _, owned) ->
           let why =
             match List.find_opt (fun (t, _, o) -> t = tag && not o) lone_unions with
             | Some (_, q, _) -> Some (q ^ " is that tag alone too, a union the run doesn't own")
             | None -> (
               match List.find_opt (fun (t, q, _) -> t = tag && List.mem q compared) lone_unions with
               | Some (_, q, _) -> Some ("the run compares " ^ q)
               | None -> List.assoc_opt tag uses)
           in
           match why with
           | None when owned -> Some tag
           | None -> None
           | Some why ->
             if not (List.mem_assoc tag !error_tags_declined) then error_tags_declined := (tag, why) :: !error_tags_declined;
             None)
         lone_unions)
  in
  { unions; declined = List.rev !declined; option_error_tags; error_tags_declined = List.rev !error_tags_declined }

(* Whether a written Try's error, as its union's tags, is one bare tag
   whose Try is an option. *)
let is_optional_error t (error_tags : tag_type list option) =
  match error_tags with Some [ { tag_name; payload_types = [] } ] -> List.mem tag_name t.option_error_tags | _ -> false

(* Whether a checked type is a result the translation writes as an option:
   a local Result whose error is one bare tag (Checked_type.is_local_optional_result),
   or a Try whose error is a tag of [option_error_tags]. *)
let is_optional_result t (c : Checked_type.t option) =
  Checked_type.is_local_optional_result c || match lone_error_tag c with Some tag -> List.mem tag t.option_error_tags | None -> false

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
