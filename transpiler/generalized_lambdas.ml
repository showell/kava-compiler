(* Generalized local lambdas (docs/PLAN.md, "Generalized local lambdas"):
   Roc generalizes a lambda bound to a name (`is_bound = |met| met.role ==
   Bound`), so the checker's types inside it are open records, open unions
   and constrained variables, which no OCaml type is. Its uses are not: at
   each read of the name the checker gives the instance (`KavaState.Use ->
   Bool`). This pass, one entry ([retype]), run once a module before
   translation, types such a lambda's body from that instance and writes
   the types into the module's checked types, so translate.ml reads only
   closed types and needs no rule of its own.

   - The instance: every read of the name after the binding, in the same
     block, has one closed type, a function of the lambda's arity. No read,
     two instances, a read that isn't closed, a parameter that isn't a plain
     name, or the name bound again in the block: refused
     (Refusal.Generalized_lambda), nothing rewritten.
   - The body: each parameter is its instance type; from there each node's
     type follows from its parts and its place, by a few rules: a field of
     a declared record, a tag the other operand's type in `==`, `!=`, `<`
     and the like (or the type its place expects: a branch's, the result's,
     a record field's), a record update its base's, a match's patterns the
     scrutinee's, `and`/`or`/`!` Bool, a call's arguments its callee's
     parameters. A node whose checked type is already closed keeps it.
   - A node no rule types keeps its checked type, and translate.ml refuses
     it as before, where it is: nothing is guessed. *)

open Syntax

let rec is_generalized (t : Checked_type.t) =
  match t with
  | Type_variable _ | Constrained _ -> true
  | Named _ -> false
  | Applied { arguments; _ } -> List.exists is_generalized arguments
  | Function { parameters; result } -> List.exists is_generalized parameters || is_generalized result
  | Record { fields; record_is_open } -> record_is_open || List.exists (fun (_, f) -> is_generalized f) fields
  | Tag_union { tags; union_is_open } -> union_is_open || List.exists (fun (_, ps) -> List.exists is_generalized ps) tags
  | Tuple items -> List.exists is_generalized items

(* A declared type's written type as the checker would print it. *)
let rec checked_of ~module_name (t : type_expression) : Checked_type.t option =
  let all xs = if List.mem None xs then None else Some (List.filter_map Fun.id xs) in
  let c = checked_of ~module_name in
  match t.shape with
  | Type_name n -> Some (Named (Equality.qualify ~module_name n))
  | Type_apply { constructor; arguments } ->
    Option.map (fun arguments -> Checked_type.Applied { constructor = Equality.qualify ~module_name constructor; arguments }) (all (List.map c arguments))
  | Type_function { parameters; result } -> (
    match (all (List.map c parameters), c result) with
    | Some parameters, Some result -> Some (Function { parameters; result })
    | _ -> None)
  | Type_record fields ->
    Option.map
      (fun types -> Checked_type.Record { fields = List.combine (List.map (fun f -> f.field_name) fields) types; record_is_open = false })
      (all (List.map (fun f -> c f.field_type) fields))
  | Type_tag_union tags ->
    Option.map
      (fun payloads -> Checked_type.Tag_union { tags = List.combine (List.map (fun (g : tag_type) -> g.tag_name) tags) payloads; union_is_open = false })
      (all (List.map (fun (g : tag_type) -> all (List.map c g.payload_types)) tags))
  | Type_tuple items -> Option.map (fun items -> Checked_type.Tuple items) (all (List.map c items))
  | Type_variable _ | Unread_type _ -> None

type context = { index : Checked_types.index; declared : Equality.declared list }

let declaration ctx (t : Checked_type.t option) =
  match t with
  | Some (Named q) -> List.find_opt (fun (d : Equality.declared) -> d.qualified = q) ctx.declared
  | _ -> None

(* The type of [field] in a record of type [t]. *)
let field_type ctx t field =
  match t with
  | Some (Checked_type.Record { fields; _ }) -> List.assoc_opt field fields
  | _ -> (
    match declaration ctx t with
    | Some d -> (
      match d.declaration.definition.shape with
      | Type_record fields ->
        Option.bind (List.find_opt (fun f -> f.field_name = field) fields) (fun f -> checked_of ~module_name:d.module_name f.field_type)
      | _ -> None)
    | None -> None)

(* The payload types of [tag] in a union of type [t]. *)
let payload_types ctx t tag =
  match t with
  | Some (Checked_type.Tag_union { tags; _ }) -> List.assoc_opt tag tags
  | _ -> (
    match declaration ctx t with
    | Some d -> (
      match d.declaration.definition.shape with
      | Type_tag_union tags ->
        Option.bind (List.find_opt (fun (g : tag_type) -> g.tag_name = tag) tags) (fun (g : tag_type) ->
            let ps = List.map (checked_of ~module_name:d.module_name) g.payload_types in
            if List.mem None ps then None else Some (List.filter_map Fun.id ps))
      | _ -> None)
    | None -> None)

(* The checked type at [span], or [t] in its place when the checked one is
   generalized: the type the node has from here on. *)
let settle ctx category (span : Span.t option) (t : Checked_type.t option) =
  let found = Option.bind span (fun s -> (if category = Checked_types.Expression then Checked_types.expression_type else Checked_types.pattern_type) ctx.index s) in
  match (found, t, span) with
  | Some f, _, _ when not (is_generalized f) -> Some f
  | _, Some t, Some span when not (is_generalized t) ->
    let typed = Option.value (Hashtbl.find_opt ctx.index span) ~default:[] in
    let replaced = ref false in
    let typed =
      List.map
        (fun (x : Checked_types.typed) ->
          if (not !replaced) && x.typed_category = category then (replaced := true; { x with checked = t }) else x)
        typed
    in
    Hashtbl.replace ctx.index span (if !replaced then typed else typed @ [ { Checked_types.typed_category = category; checked = t } ]);
    Some t
  | _ -> None

let bool = Some (Checked_type.Named "Bool")

let rec pattern ctx env (t : Checked_type.t option) (p : pattern) =
  let t = settle ctx Checked_types.Pattern p.span t in
  match p.shape with
  | Binding n -> Hashtbl.replace env n t
  | Tag_pattern { tag; payloads } -> (
    match payload_types ctx t tag with
    | Some ps when List.length ps = List.length payloads -> List.iter2 (fun pt q -> pattern ctx env (Some pt) q) ps payloads
    | _ -> List.iter (pattern ctx env None) payloads)
  | Record_pattern fields -> List.iter (fun (f, q) -> pattern ctx env (field_type ctx t f) q) fields
  | Alternatives ps -> List.iter (pattern ctx env t) ps
  | Tuple_pattern items -> (
    match t with
    | Some (Checked_type.Tuple ts) when List.length ts = List.length items -> List.iter2 (fun it q -> pattern ctx env (Some it) q) ts items
    | _ -> List.iter (pattern ctx env None) items)
  | Wildcard | Character_pattern _ | String_pattern _ | Unread_pattern _ -> ()

and expression ctx env (expected : Checked_type.t option) (e : expression) : Checked_type.t option =
  let ex = expression ctx env in
  let typed =
    match e.shape with
    | Variable { qualifier = None; base } when Hashtbl.mem env base -> Hashtbl.find env base
    | Field_access { record; field } -> field_type ctx (ex None record) field
    | Binary { operator = Equal | Not_equal | Less | Less_or_equal | Greater | Greater_or_equal; left; right } ->
      let l = ex None left in
      let r = ex l right in
      if l = None && r <> None then ignore (ex r left);
      bool
    | Binary { operator = And | Or; left; right } -> ignore (ex bool left); ignore (ex bool right); bool
    | Binary { operator = Plus | Minus | Times; left; right } ->
      let l = ex expected left in
      let r = ex (if l = None then expected else l) right in
      if l = None && r <> None then ex r left else l
    | Binary { operator = Default_on_error; left; right } -> ignore (ex None left); ex expected right
    | Not x -> ignore (ex bool x); bool
    | Parenthesized x -> ex expected x
    | Tag _ -> expected
    | Call { callee = { shape = Tag tag; _ }; arguments } ->
      (match payload_types ctx expected tag with
       | Some ps when List.length ps = List.length arguments -> List.iter2 (fun p a -> ignore (ex (Some p) a)) ps arguments
       | _ -> List.iter (fun a -> ignore (ex None a)) arguments);
      expected
    | Call { callee; arguments } -> (
      match ex None callee with
      | Some (Function { parameters; result }) when List.length parameters = List.length arguments ->
        List.iter2 (fun p a -> ignore (ex (Some p) a)) parameters arguments;
        Some result
      | _ -> (
        (* A call of another generalized lambda: its read is this instance. *)
        let types = List.map (ex None) arguments in
        match (callee.shape, expected) with
        | Variable { qualifier = None; _ }, Some result when List.for_all Option.is_some types ->
          ignore (settle ctx Checked_types.Expression callee.span (Some (Checked_type.Function { parameters = List.filter_map Fun.id types; result })));
          expected
        | _ -> None))
    | Method_call { receiver; arguments; _ } -> ignore (ex None receiver); List.iter (fun a -> ignore (ex None a)) arguments; None
    | Record { base = Some b; fields } ->
      let t = ex None b in
      List.iter (fun f -> ignore (ex (field_type ctx t f.label) f.value)) fields;
      t
    | Record { base = None; fields } ->
      List.iter (fun f -> ignore (ex (field_type ctx expected f.label) f.value)) fields;
      expected
    | If { condition; then_branch; else_branch } ->
      ignore (ex bool condition);
      let t = ex expected then_branch in
      let expected = if expected = None then t else expected in
      Option.iter (fun x -> ignore (ex expected x)) else_branch;
      expected
    | Match { scrutinee; branches } ->
      let s = ex None scrutinee in
      List.fold_left
        (fun expected (b : branch) ->
          pattern ctx env s b.pattern;
          Option.iter (fun g -> ignore (ex bool g)) b.guard;
          let t = ex expected b.body in
          if expected = None then t else expected)
        expected branches
    | Block statements -> block ctx env expected statements
    | Try_or_return x | Return_expression x | Crash x | Negate x -> ignore (ex None x); None
    | List_literal items | Tuple items -> List.iter (fun x -> ignore (ex None x)) items; None
    | String_literal parts -> List.iter (function Interpolation x -> ignore (ex None x) | Text _ -> ()) parts; None
    | Lambda _ | Variable _ | Integer _ | Fraction _ | Character _ | Unread _ -> None
  in
  settle ctx Checked_types.Expression e.span typed

and block ctx env expected statements =
  match statements with
  | [] -> None
  | [ { shape = Expression_statement x; _ } ] -> expression ctx env expected x
  | s :: rest ->
    (match s.shape with
     | Let { pattern = p; bound } -> pattern ctx env (expression ctx env None bound) p
     | Expression_statement x | Return x -> ignore (expression ctx env None x)
     | Var _ | Assign _ | While _ | For _ | Annotation _ | Unread_statement _ -> ());
    block ctx env expected rest

(* Every expression inside [e], itself first, through blocks. *)
let rec expressions (e : expression) =
  e
  :: (match e.shape with
      | Block statements -> List.concat_map (fun s -> List.concat_map expressions (statement_parts s)) statements
      | _ -> List.concat_map expressions (parts e))

let statement_expressions (s : statement) = List.concat_map expressions (statement_parts s)

let binds name (s : statement) = match s.shape with Let { pattern = { shape = Binding n; _ }; _ } -> n = name | _ -> false

(* One lambda bound to [name] in a block, [rest] the statements after it. *)
let retype_lambda ctx refusals ~name ~(binder : pattern) ~(lambda : expression) ~parameters ~body rest =
  let refuse why = Refusal.refuse refusals (Refusal.Generalized_lambda why) lambda in
  let reads =
    List.filter
      (fun (e : expression) -> match e.shape with Variable { qualifier = None; base } -> base = name | _ -> false)
      (List.concat_map statement_expressions rest)
  in
  let instances = List.map (fun (e : expression) -> Option.bind e.span (Checked_types.expression_type ctx.index)) reads in
  if List.exists (binds name) rest then refuse ("`" ^ name ^ "` is bound again in its block")
  else
    match List.sort_uniq compare instances with
    | [] -> refuse ("`" ^ name ^ "` is never read, so no instance types it")
    | [ Some (Function { parameters = types; result } as instance) ]
      when (not (is_generalized instance)) && List.length types = List.length parameters ->
      let env = Hashtbl.create 8 in
      List.iter2 (fun t p -> pattern ctx env (Some t) p) types parameters;
      ignore (expression ctx env (Some result) body);
      ignore (settle ctx Checked_types.Expression lambda.span (Some instance));
      ignore (settle ctx Checked_types.Pattern binder.span (Some instance))
    | [ Some t ] -> refuse ("its reads' type " ^ Checked_type.to_string t ^ " is no closed function of its arity")
    | [ None ] -> refuse "a read of it has no checked type"
    | many ->
      refuse
        ("its reads have " ^ string_of_int (List.length many) ^ " types: "
        ^ String.concat "; " (List.map (function Some t -> Checked_type.to_string t | None -> "none") many))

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
    if is_generalized inner then Constrained { constrained = inner; constraints } else inner
  | Record { fields; record_is_open } -> Record { fields = List.map (fun (l, f) -> (l, c f)) fields; record_is_open }
  | Applied { constructor; arguments } -> Applied { constructor; arguments = List.map c arguments }
  | Function { parameters; result } -> Function { parameters = List.map c parameters; result = c result }
  | Tuple items -> Tuple (List.map c items)
  | Named _ | Type_variable _ -> t

let inside (span : Span.t) (outer : Span.t) =
  compare (outer.start.line, outer.start.column) (span.start.line, span.start.column) <= 0
  && compare (span.stop.line, span.stop.column) (outer.stop.line, outer.stop.column) <= 0

(* An annotated definition whose body's values Roc left open (`name =
   match ... { ... => Named(word); _ => Patterned }`, put in a record the
   result's List(KavaChecks.Parameter) holds): each open union in it with
   exactly the tags and payloads of one union the annotation reaches is that
   union. A node is rewritten only when that closes it whole. *)
let close_by_annotation ctx ~module_name (d : definition) =
  match (d.annotation, d.definition_span) with
  | Some annotation, Some outer ->
    let unions = unions_reached ctx.declared ~module_name annotation in
    let rewrites =
      Hashtbl.fold
        (fun span typed acc ->
          if not (inside span outer) then acc
          else
            let changed = ref false in
            let typed =
              List.map
                (fun (x : Checked_types.typed) ->
                  if is_generalized x.checked then
                    let t = closed unions x.checked in
                    if is_generalized t then x else (changed := true; { x with checked = t })
                  else x)
                typed
            in
            if !changed then (span, typed) :: acc else acc)
        ctx.index []
    in
    List.iter (fun (span, typed) -> Hashtbl.replace ctx.index span typed) rewrites
  | _ -> ()

(* The pass's one entry: every generalized lambda bound to a name in
   [definitions], typed from its reads, then each annotated definition's
   open unions closed by its annotation, written into [index]. *)
let retype ?(module_name = "") ~index ~declared refusals (definitions : definition list) =
  let ctx = { index; declared } in
  (* A block's lambdas last first: a lambda read inside a later one gets
     its instance from the later one's typed body. *)
  let rec lambdas_of = function
    | [] -> []
    | (s : statement) :: rest -> (
      let later = lambdas_of rest in
      match s.shape with
      | Let { pattern = { shape = Binding name; _ } as binder; bound = { shape = Lambda { parameters; body }; _ } as lambda } ->
        later @ [ (name, binder, lambda, parameters, body, rest) ]
      | _ -> later)
  in
  let walk_block statements =
    List.iter
      (fun (name, (binder : pattern), lambda, parameters, body, rest) ->
        match Option.bind binder.span (Checked_types.pattern_type index) with
        | Some t when is_generalized t -> retype_lambda ctx refusals ~name ~binder ~lambda ~parameters ~body rest
        | _ -> ())
      (lambdas_of statements)
  in
  List.iter
    (fun (d : definition) ->
      List.iter (fun (e : expression) -> match e.shape with Block statements -> walk_block statements | _ -> ()) (expressions d.definition_value))
    definitions;
  List.iter (close_by_annotation ctx ~module_name) definitions
