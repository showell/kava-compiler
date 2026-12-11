(* Pass 3's dead-tag step (docs/PLAN.md, "Passes from the hand cleanup"):
   a tag no reached code of the run builds goes from its union, from the
   checked types, and with every match arm that needs it, where that is
   provably safe; it runs once, in main.ml, before anything reads the
   declarations (and before options.ml decides which unions are options).
   `remove` is the one entry; its comment has the conditions. A tag that
   stays is reported with why. *)

open Syntax

(* The step's decision: the tags removed from their unions, and the tags no
   code builds that stay, each with why (main.exe prints both). *)
type dead_tag_decision = { dead_tags : string list; kept_unbuilt : (string * string) list }

(* The tags the code builds: every `Tag` expression, bare, called with
   payloads, or passed as a function. *)
let built_tags (definitions : definition list) =
  List.concat_map
    (fun (d : definition) ->
      List.filter_map (fun (e : expression) -> match e.shape with Tag t -> Some t | _ -> None) (Reachability.subexpressions d.definition_value))
    definitions

(* Whether a pattern can match only a value holding a dead tag: such an arm
   never matches, so it goes. *)
let rec matches_only_dead dead (p : pattern) =
  match p.shape with
  | Tag_pattern { tag; payloads } -> List.mem tag dead || List.exists (matches_only_dead dead) payloads
  | Tuple_pattern items | List_pattern items -> List.exists (matches_only_dead dead) items
  | Record_pattern fields -> List.exists (fun (_, q) -> matches_only_dead dead q) fields
  | Alternatives items -> List.for_all (matches_only_dead dead) items
  | As_pattern { inner; _ } -> matches_only_dead dead inner
  | Binding _ | Wildcard | Character_pattern _ | String_pattern _ | Integer_pattern _ | Unread_pattern _ -> false

let pattern_tags (p : pattern) = List.filter_map (fun (q : pattern) -> match q.shape with Tag_pattern { tag; _ } -> Some tag | _ -> None) (Options.subpatterns p)

(* Every tag the types an entry point's annotation reaches hold, following
   the run's declared types; none when an entry point has no annotation
   (then what reaches the run from outside is unknown). *)
let tags_entries_reach ~entries (modules : (roc_module * Checked_types.index * definition list) list) =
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
    | Type_tuple items -> List.iter (walk ~module_name) items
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
let rec without_dead_arms dead (e : expression) : expression =
  let ex = without_dead_arms dead in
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
              (fun (b : branch) -> if matches_only_dead dead b.pattern then None else Some { b with guard = Option.map ex b.guard; body = ex b.body })
              branches }
    | Lambda l -> Lambda { l with body = ex l.body }
    | Block statements -> Block (List.map (statement_without_dead_arms dead) statements)
    | Record { base; fields } -> Record { base = Option.map ex base; fields = List.map (fun f -> { f with value = ex f.value }) fields }
    | List_literal items -> List_literal (List.map ex items)
    | Try_or_return x -> Try_or_return (ex x)
    | Return_expression x -> Return_expression (ex x)
    | Crash x -> Crash (ex x)
  in
  { e with shape }

and statement_without_dead_arms dead (s : statement) : statement =
  let ex = without_dead_arms dead in
  let shape =
    match s.shape with
    | Let l -> Let { l with bound = ex l.bound }
    | Var v -> Var { v with initial = ex v.initial }
    | Assign a -> Assign { a with assigned = ex a.assigned }
    | Return x -> Return (ex x)
    | While { condition; body } -> While { condition = ex condition; body = ex body }
    | For f -> For { f with items = ex f.items; body = ex f.body }
    | Annotation a -> Annotation { a with annotation = without_dead_tags dead a.annotation }
    | Expression_statement x -> Expression_statement (ex x)
    | Unread_statement _ as u -> u
  in
  { s with shape }

(* A written type with the dead tags gone from its unions. *)
and without_dead_tags dead (t : type_expression) : type_expression =
  let ty = without_dead_tags dead in
  let shape =
    match t.shape with
    | Type_apply a -> Type_apply { a with arguments = List.map ty a.arguments }
    | Type_function { parameters; result } -> Type_function { parameters = List.map ty parameters; result = ty result }
    | Type_record fields -> Type_record (List.map (fun f -> { f with field_type = ty f.field_type }) fields)
    | Type_tuple items -> Type_tuple (List.map ty items)
    | Type_tag_union union ->
      Type_tag_union
        (List.filter_map (fun (g : tag_type) -> if List.mem g.tag_name dead then None else Some { g with payload_types = List.map ty g.payload_types }) union)
    | (Type_name _ | Type_variable _ | Unread_type _) as s -> s
  in
  { t with shape }

(* A checked type with the dead tags gone from its unions. *)
let rec checked_without_dead_tags dead (t : Checked_type.t) : Checked_type.t =
  let ty = checked_without_dead_tags dead in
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

(* The tags a checked type's unions hold, through its payloads, lists,
   records and tuples (a value of it may be one of them). *)
let rec checked_tags (t : Checked_type.t) =
  match t with
  | Checked_type.Tag_union { tags; _ } -> List.concat_map (fun (tag, payloads) -> tag :: List.concat_map checked_tags payloads) tags
  | Applied { arguments; _ } -> List.concat_map checked_tags arguments
  | Record { fields; _ } -> List.concat_map (fun (_, f) -> checked_tags f) fields
  | Tuple items -> List.concat_map checked_tags items
  | Constrained { constrained; _ } -> checked_tags constrained
  | Named _ | Type_variable _ | Function _ -> []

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
     loses every arm;
   - no arm that stays has a catch-all (`_`, or a binding) where a value
     holding it could be: that arm would come to cover nothing it didn't
     cover before but the tag, and OCaml refuses an unused match case. The
     catch-all's checked type says where; with none, the scrutinee's.

   [modules] as for [decide]; it gives them back with the dead tags gone
   from their type declarations, their definitions' matches and types, and
   the checked types. *)
let remove ~cut_over ~entries ~(modules : (roc_module * Checked_types.index * definition list) list) =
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
  (match tags_entries_reach ~entries modules with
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
  (* Each match, with the tags its catch-alls may stand for (none known:
     every tag). *)
  let matches =
    List.concat_map
      (fun (_, index, reached) ->
        List.concat_map
          (fun (d : definition) ->
            List.filter_map
              (fun (e : expression) ->
                match e.shape with
                | Match { scrutinee; branches } ->
                  let scrutinee_tags = Option.map checked_tags (Option.bind scrutinee.span (Checked_types.expression_type index)) in
                  let catch_all_tags (b : branch) =
                    List.filter_map
                      (fun (q : pattern) ->
                        match q.shape with
                        | Wildcard | Binding _ -> (
                          match Option.bind q.span (Checked_types.pattern_type index) with
                          | Some t -> Some (Some (checked_tags t))
                          | None -> Some scrutinee_tags)
                        | _ -> None)
                      (Options.subpatterns b.pattern)
                  in
                  Some (List.map (fun b -> (b, catch_all_tags b)) branches)
                | _ -> None)
              (Reachability.subexpressions d.definition_value))
          reached)
      modules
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
      (fun p -> List.iter (fun t -> if List.mem t dead then keep t "a let's, a lambda's or a for's pattern names it") (pattern_tags p))
      (List.concat_map patterns_outside_arms all_reached);
    List.iter
      (fun arms ->
        let branches = List.map fst arms in
        List.iter
          (fun ((b : branch), catch_alls) ->
            if not (matches_only_dead dead b.pattern) then
              List.iter
                (function
                  | Some tags -> List.iter (fun t -> if List.mem t dead && List.mem t tags then keep t "an arm that stays has a catch-all that may stand for it, and OCaml refuses an unused match case") tags
                  | None -> List.iter (fun t -> keep t "an arm that stays has a catch-all of no known type, and OCaml refuses an unused match case") dead)
                catch_alls)
          arms;
        let gone = List.filter (fun (b : branch) -> matches_only_dead dead b.pattern) branches in
        if branches <> [] && List.length gone = List.length branches then
          List.iter (fun (b : branch) -> List.iter (fun t -> if List.mem t dead then keep t "every arm of a match naming it would go") (pattern_tags b.pattern)) branches
        else
          List.iter
            (fun (b : branch) ->
              if not (matches_only_dead dead b.pattern) then
                List.iter (fun t -> if List.mem t dead then keep t "an arm that stays names it (one alternative of several)") (pattern_tags b.pattern))
            branches)
      matches;
    if List.length !kept > before then settle () else dead
  in
  let dead = settle () in
  let live_definition (d : definition) =
    { d with definition_value = without_dead_arms dead d.definition_value; annotation = Option.map (without_dead_tags dead) d.annotation }
  in
  let pruned =
    List.map
      (fun ((m : roc_module), index, reached) ->
        let index' : Checked_types.index = Hashtbl.copy index in
        if dead <> [] then
          Hashtbl.filter_map_inplace
            (fun _ typed -> Some (List.map (fun (t : Checked_types.typed) -> { t with checked = checked_without_dead_tags dead t.checked }) typed))
            index';
        ( { m with
            type_declarations = List.map (fun (d : type_declaration) -> { d with definition = without_dead_tags dead d.definition }) m.type_declarations;
            definitions = List.map live_definition m.definitions },
          index',
          List.map live_definition reached ))
      modules
  in
  (pruned, { dead_tags = dead; kept_unbuilt = List.filter (fun (t, _) -> List.mem t unbuilt) (List.rev !kept) })

