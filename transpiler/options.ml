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
     check's context leaves out compiler/'s modules that read the output);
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

   Two more steps, each with its own entry:

   - The dead-tag step (`prune`, run first, before anything reads the
     declarations): a tag no reached code builds goes from its union, the
     checked types and its match arms, where that is provable (`prune`'s
     comment has the conditions; the others stay, each with why).
   - A Try whose error is one bare tag (`decide`'s `optional_errors`): its
     type is `ok option`, Ok x is Some x and Err Tag None, in expressions
     and patterns, wherever the checked type is that Try; translate.ml asks
     `is_optional_error` at a written Try and `is_optional_result` at Ok and
     Err. A `?`, a method, an operator or a builtin reading it, an Err built
     from a value, or an Err arm binding the error keeps it a result
     (`errors_declined`). A local Result of that shape was an option
     already (Checked_type.is_optional_result). *)

open Syntax

(* An option-shaped union: its tag with the payload, its bare tag, and the
   payload's type. *)
type option_union = { some_tag : string; none_tag : string; payload_type : type_expression }

type t = {
  unions : (string * option_union) list;  (** by qualified Roc name, `Parser.postfix_no_step_stepped` *)
  declined : (string * string) list;  (** option-shaped unions left plain, each with why (main.exe prints them) *)
  optional_errors : string list;
      (** the bare tags a Try whose error is that tag alone is an option for (`Supported`: Try(Str, [Supported]) is `Rstr.t option`) *)
  errors_declined : (string * string) list;  (** such tags whose Try stays a result, each with why (main.exe prints them) *)
}

let empty = { unions = []; declined = []; optional_errors = []; errors_declined = [] }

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

(* The error tag of a checked `Try(ok, [Tag])` whose error is one bare tag. *)
let lone_error_tag (c : Checked_type.t option) =
  match c with
  | Some (Checked_type.Applied { constructor = "Try"; arguments = [ _; Tag_union { tags = [ (tag, []) ]; _ } ] }) -> Some tag
  | _ -> None

(* Why each lone error tag's Try can't become an option where the run uses
   it, from the checked types: a `?` would have to carry the error on; an
   Err built from a value other than the tag would drop an evaluation; an
   Err arm binding the error would bind nothing; a method, an operator or a
   builtin reading the value would read an option as a result. [run_modules]
   are the run's module names (a call qualified by another is a builtin's). *)
let error_uses ~run_modules (index : Checked_types.index) (definitions : definition list) =
  let typed (e : expression) = lone_error_tag (Option.bind e.span (Checked_types.expression_type index)) in
  let pattern_typed (p : pattern) = lone_error_tag (Option.bind p.span (Checked_types.pattern_type index)) in
  let found = ref [] in
  let note tag why = match tag with Some t -> found := (t, why) :: !found | None -> () in
  List.iter
    (fun (d : definition) ->
      List.iter
        (fun (e : expression) ->
          match e.shape with
          | Try_or_return inner -> note (typed inner) "a `?` carries its error on"
          | Call { callee = { shape = Tag "Err"; _ }; arguments } ->
            if not (List.for_all (fun (a : expression) -> match a.shape with Tag _ -> true | _ -> false) arguments) then
              note (typed e) "an Err is built from a value, not the tag"
          | Method_call { receiver; arguments; _ } ->
            List.iter (fun a -> note (typed a) "a method reads it") (receiver :: arguments)
          | Binary { left; right; _ } -> List.iter (fun a -> note (typed a) "an operator reads it") [ left; right ]
          | Call { callee = { shape = Variable { qualifier = Some q; _ }; _ }; arguments } when not (List.mem q run_modules) ->
            List.iter (fun a -> note (typed a) ("a builtin of " ^ q ^ " reads it")) arguments
          | _ -> ())
        (Reachability.subexpressions d.definition_value);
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

(* ---- The dead-tag step: the tags no code of the run builds ---- *)

(* The step's decision: the tags removed from their unions, and the tags no
   code builds that stay, each with why (main.exe prints both). *)
type pruning = { dead_tags : string list; unbuilt_kept : (string * string) list }

(* The tags the code builds: every `Tag` expression, bare, called with
   payloads, or passed as a function. *)
let built_tags (definitions : definition list) =
  List.concat_map
    (fun (d : definition) ->
      List.filter_map (fun (e : expression) -> match e.shape with Tag t -> Some t | _ -> None) (Reachability.subexpressions d.definition_value))
    definitions

(* Whether a pattern can match only a value holding a dead tag: such an arm
   never matches, so it goes. *)
let rec needs_dead dead (p : pattern) =
  match p.shape with
  | Tag_pattern { tag; payloads } -> List.mem tag dead || List.exists (needs_dead dead) payloads
  | Tuple_pattern items -> List.exists (needs_dead dead) items
  | Record_pattern fields -> List.exists (fun (_, q) -> needs_dead dead q) fields
  | Alternatives items -> List.for_all (needs_dead dead) items
  | Binding _ | Wildcard | Character_pattern _ | String_pattern _ | Unread_pattern _ -> false

let tags_in (p : pattern) = List.filter_map (fun (q : pattern) -> match q.shape with Tag_pattern { tag; _ } -> Some tag | _ -> None) (subpatterns p)

(* Every tag the types an entry point's annotation reaches hold, following
   the run's declared types; none when an entry point has no annotation
   (then what reaches the run from outside is unknown). *)
let entry_tags ~entries (modules : (roc_module * Checked_types.index * definition list) list) =
  let declared =
    List.concat_map
      (fun ((m : roc_module), _, _) -> List.map (fun (d : type_declaration) -> (m.module_name ^ "." ^ d.type_name, (m.module_name, d))) m.type_declarations)
      modules
  in
  let seen = Hashtbl.create 64 and tags = ref [] in
  let rec walk ~module_name (t : type_expression) =
    match t.shape with
    | Type_name n -> visit (Equality.qualify ~module_name n)
    | Type_apply { constructor; arguments } ->
      visit (Equality.qualify ~module_name constructor);
      List.iter (walk ~module_name) arguments
    | Type_function { parameters; result } -> List.iter (walk ~module_name) (result :: parameters)
    | Type_record fields -> List.iter (fun f -> walk ~module_name f.field_type) fields
    | Type_tag_union union ->
      List.iter (fun (g : tag_type) -> tags := g.tag_name :: !tags; List.iter (walk ~module_name) g.payload_types) union
    | Type_variable _ | Unread_type _ -> ()
  and visit q =
    if not (Hashtbl.mem seen q) then begin
      Hashtbl.replace seen q ();
      match List.assoc_opt q declared with Some (module_name, d) -> walk ~module_name d.definition | None -> ()
    end
  in
  let annotations =
    List.map
      (fun (module_name, name) ->
        match List.find_opt (fun ((m : roc_module), _, _) -> m.module_name = module_name) modules with
        | Some (m, _, _) -> (
          match List.find_opt (fun (d : definition) -> d.definition_name = name) m.definitions with
          | Some { annotation = Some a; _ } -> Some (module_name, a)
          | _ -> None)
        | None -> None)
      entries
  in
  if List.mem None annotations then None
  else begin
    List.iter (function Some (module_name, a) -> walk ~module_name a | None -> ()) annotations;
    Some !tags
  end

(* A match's arms with those that need a dead tag gone, everywhere inside
   an expression. *)
let rec live_expression dead (e : expression) : expression =
  let ex = live_expression dead in
  let shape =
    match e.shape with
    | (Integer _ | Fraction _ | Character _ | Variable _ | Tag _ | Unread _) as s -> s
    | String_literal parts -> String_literal (List.map (function Text _ as p -> p | Interpolation i -> Interpolation (ex i)) parts)
    | Call { callee; arguments } -> Call { callee = ex callee; arguments = List.map ex arguments }
    | Method_call c -> Method_call { c with receiver = ex c.receiver; arguments = List.map ex c.arguments }
    | Field_access f -> Field_access { f with record = ex f.record }
    | Binary b -> Binary { b with left = ex b.left; right = ex b.right }
    | Not x -> Not (ex x)
    | Negate x -> Negate (ex x)
    | Tuple items -> Tuple (List.map ex items)
    | Parenthesized x -> Parenthesized (ex x)
    | If { condition; then_branch; else_branch } -> If { condition = ex condition; then_branch = ex then_branch; else_branch = Option.map ex else_branch }
    | Match { scrutinee; branches } ->
      Match
        { scrutinee = ex scrutinee;
          branches =
            List.filter_map
              (fun (b : branch) -> if needs_dead dead b.pattern then None else Some { b with guard = Option.map ex b.guard; body = ex b.body })
              branches }
    | Lambda l -> Lambda { l with body = ex l.body }
    | Block statements -> Block (List.map (live_statement dead) statements)
    | Record { base; fields } -> Record { base = Option.map ex base; fields = List.map (fun f -> { f with value = ex f.value }) fields }
    | List_literal items -> List_literal (List.map ex items)
    | Try_or_return x -> Try_or_return (ex x)
    | Return_expression x -> Return_expression (ex x)
    | Crash x -> Crash (ex x)
  in
  { e with shape }

and live_statement dead (s : statement) : statement =
  let ex = live_expression dead in
  let shape =
    match s.shape with
    | Let l -> Let { l with bound = ex l.bound }
    | Var v -> Var { v with initial = ex v.initial }
    | Assign a -> Assign { a with assigned = ex a.assigned }
    | Return x -> Return (ex x)
    | While { condition; body } -> While { condition = ex condition; body = ex body }
    | For f -> For { f with items = ex f.items; body = ex f.body }
    | Annotation a -> Annotation { a with annotation = live_type dead a.annotation }
    | Expression_statement x -> Expression_statement (ex x)
    | Unread_statement _ as u -> u
  in
  { s with shape }

(* A written type with the dead tags gone from its unions. *)
and live_type dead (t : type_expression) : type_expression =
  let ty = live_type dead in
  let shape =
    match t.shape with
    | Type_apply a -> Type_apply { a with arguments = List.map ty a.arguments }
    | Type_function { parameters; result } -> Type_function { parameters = List.map ty parameters; result = ty result }
    | Type_record fields -> Type_record (List.map (fun f -> { f with field_type = ty f.field_type }) fields)
    | Type_tag_union union ->
      Type_tag_union
        (List.filter_map (fun (g : tag_type) -> if List.mem g.tag_name dead then None else Some { g with payload_types = List.map ty g.payload_types }) union)
    | (Type_name _ | Type_variable _ | Unread_type _) as s -> s
  in
  { t with shape }

(* A checked type with the dead tags gone from its unions. *)
let rec live_checked dead (t : Checked_type.t) : Checked_type.t =
  let ty = live_checked dead in
  match t with
  | Checked_type.Named _ | Type_variable _ -> t
  | Applied a -> Applied { a with arguments = List.map ty a.arguments }
  | Function { parameters; result } -> Function { parameters = List.map ty parameters; result = ty result }
  | Record r -> Record { r with fields = List.map (fun (l, f) -> (l, ty f)) r.fields }
  | Tag_union u -> Tag_union { u with tags = List.filter_map (fun (tag, ps) -> if List.mem tag dead then None else Some (tag, List.map ty ps)) u.tags }
  | Tuple items -> Tuple (List.map ty items)
  | Constrained c ->
    Constrained
      { constrained = ty c.constrained; constraints = List.map (fun (k : Checked_type.constraint_) -> { k with method_type = ty k.method_type }) c.constraints }

(* The dead-tag step's one entry (docs/PLAN.md, pass 3). A tag is dead when
   no reached code of the run builds it, and it goes from its union, its
   match arms with it, when that can be proven safe:

   - every union holding it is anonymous and declared in a module the run
     translates (code outside the run can build no other's tags);
   - no entry point's annotation reaches it (code outside the run passes
     those values in);
   - its union keeps a tag, and no other union of the run comes to have the
     same tags;
   - every pattern naming it is a whole match arm that goes (not one
     alternative of several, a let's, a lambda's or a for's), and no match
     loses every arm.

   [modules] as for [decide]; it gives them back with the dead tags gone
   from their type declarations, their definitions' matches and types, and
   the checked types. *)
let prune ~cut_over ~entries ~(modules : (roc_module * Checked_types.index * definition list) list) =
  let all_reached = List.concat_map (fun (_, _, reached) -> reached) modules in
  let built = built_tags all_reached in
  let unions =
    List.concat_map
      (fun ((m : roc_module), _, _) ->
        List.filter_map
          (fun (d : type_declaration) ->
            match d.definition.shape with
            | Type_tag_union tags ->
              let owned = d.named_for <> None && not (List.mem m.module_name cut_over) in
              Some (m.module_name ^ "." ^ d.type_name, owned, List.map (fun (g : tag_type) -> g.tag_name) tags)
            | _ -> None)
          m.type_declarations)
      modules
  in
  let unbuilt =
    List.sort_uniq compare
      (List.concat_map (fun (_, owned, tags) -> if owned then List.filter (fun t -> not (List.mem t built)) tags else []) unions)
  in
  let kept = ref [] in
  let keep tag why = if not (List.mem_assoc tag !kept) then kept := (tag, why) :: !kept in
  List.iter
    (fun tag ->
      match List.find_opt (fun (_, owned, tags) -> (not owned) && List.mem tag tags) unions with
      | Some (q, _, _) -> keep tag (q ^ " holds it too, a union code outside the run may build")
      | None -> ())
    unbuilt;
  (match entry_tags ~entries modules with
   | None -> List.iter (fun tag -> keep tag "an entry point has no annotation, so what reaches the run from outside is unknown") unbuilt
   | Some reached -> List.iter (fun tag -> if List.mem tag reached then keep tag "an entry point's annotation reaches it, so code outside the run may build it") unbuilt);
  let patterns_outside_arms (d : definition) =
    List.concat_map
      (fun (e : expression) ->
        match e.shape with
        | Lambda { parameters; _ } -> parameters
        | Block statements ->
          List.filter_map (fun (s : statement) -> match s.shape with Let { pattern; _ } -> Some pattern | For { item; _ } -> Some item | _ -> None) statements
        | _ -> [])
      (Reachability.subexpressions d.definition_value)
  in
  let matches =
    List.concat_map
      (fun (d : definition) ->
        List.filter_map (fun (e : expression) -> match e.shape with Match { branches; _ } -> Some branches | _ -> None) (Reachability.subexpressions d.definition_value))
      all_reached
  in
  let rec settle () =
    let dead = List.filter (fun t -> not (List.mem_assoc t !kept)) unbuilt in
    let before = List.length !kept in
    List.iter
      (fun (q, owned, tags) ->
        if owned && tags <> [] && List.for_all (fun t -> List.mem t dead) tags then
          List.iter (fun t -> keep t ("every tag of " ^ q ^ " is unbuilt, and a union of no tags can't be written")) tags)
      unions;
    let live tags = List.sort compare (List.filter (fun t -> not (List.mem t dead)) tags) in
    List.iter
      (fun (q, owned, tags) ->
        if owned && live tags <> List.sort compare tags then
          match List.find_opt (fun (q', _, tags') -> q' <> q && live tags' = live tags) unions with
          | Some (q', _, _) -> List.iter (fun t -> if List.mem t dead then keep t ("without it " ^ q ^ " would have the tags of " ^ q')) tags
          | None -> ())
      unions;
    List.iter
      (fun p -> List.iter (fun t -> if List.mem t dead then keep t "a let's, a lambda's or a for's pattern names it") (tags_in p))
      (List.concat_map patterns_outside_arms all_reached);
    List.iter
      (fun branches ->
        let gone = List.filter (fun (b : branch) -> needs_dead dead b.pattern) branches in
        if branches <> [] && List.length gone = List.length branches then
          List.iter (fun (b : branch) -> List.iter (fun t -> if List.mem t dead then keep t "every arm of a match naming it would go") (tags_in b.pattern)) branches
        else
          List.iter
            (fun (b : branch) ->
              if not (needs_dead dead b.pattern) then
                List.iter (fun t -> if List.mem t dead then keep t "an arm that stays names it (one alternative of several)") (tags_in b.pattern))
            branches)
      matches;
    if List.length !kept > before then settle () else dead
  in
  let dead = settle () in
  let live_definition (d : definition) =
    { d with definition_value = live_expression dead d.definition_value; annotation = Option.map (live_type dead) d.annotation }
  in
  let pruned =
    List.map
      (fun ((m : roc_module), index, reached) ->
        let index' : Checked_types.index = Hashtbl.copy index in
        if dead <> [] then
          Hashtbl.filter_map_inplace
            (fun _ typed -> Some (List.map (fun (t : Checked_types.typed) -> { t with checked = live_checked dead t.checked }) typed))
            index';
        ( { m with
            type_declarations = List.map (fun (d : type_declaration) -> { d with definition = live_type dead d.definition }) m.type_declarations;
            definitions = List.map live_definition m.definitions },
          index',
          List.map live_definition reached ))
      modules
  in
  (pruned, { dead_tags = dead; unbuilt_kept = List.filter (fun (t, _) -> List.mem t unbuilt) (List.rev !kept) })

(* ---- Options ---- *)

(* [modules]: each module of the run, with its checked types and its reached
   definitions, the anonymous types named; [compared]: the declared
   types whose derived equality the run needs (equality.ml derives a
   union's equality by its constructors, which an option has none of), so
   a compared union stays plain. main.ml decides twice, the second time
   with the run's compared types, as it does the string builders. *)
let decide ~compared ~cut_over ~(modules : (roc_module * Checked_types.index * definition list) list) =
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
  let run_modules = List.map (fun ((m : roc_module), _, _) -> m.module_name) modules in
  let uses = List.concat_map (fun (_, index, reached) -> error_uses ~run_modules index reached) modules in
  let errors_declined = ref [] in
  let optional_errors =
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
             if not (List.mem_assoc tag !errors_declined) then errors_declined := (tag, why) :: !errors_declined;
             None)
         lone_unions)
  in
  { unions; declined = List.rev !declined; optional_errors; errors_declined = List.rev !errors_declined }

(* Whether a written Try's error, as its union's tags, is one bare tag
   whose Try is an option. *)
let is_optional_error t (error_tags : tag_type list option) =
  match error_tags with Some [ { tag_name; payload_types = [] } ] -> List.mem tag_name t.optional_errors | _ -> false

(* Whether a checked type is a result the translation writes as an option:
   a local Result whose error is one bare tag (Checked_type.is_optional_result),
   or a Try whose error is a tag of [optional_errors]. *)
let is_optional_result t (c : Checked_type.t option) =
  Checked_type.is_optional_result c || match lone_error_tag c with Some tag -> List.mem tag t.optional_errors | None -> false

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
