(* Totality: which functions of the run can never raise, decided once for
   the run, and the one home of the rule for whether evaluating an
   expression may raise.

   Why it matters: Roc evaluates operands left to right and OCaml's
   arguments right to left, so where two or more operands may raise,
   translate.ml binds each that may to an `evaluated_N` let, in source
   order, so the first failure is Roc's (`in_source_order`). An operand
   that cannot raise needs no let. Without this module every call counted
   as one that may raise, so a call of a pure function, or a tag applied to
   values, cost a let.

   What raises, in the translation: a crash; a checked operator (`+`, `-`,
   `*`, a negation); a `?` or a `return` inside an operand (each raises
   the function's Early_return, or leaves through a `let*`); a method call
   (a builtin's, by the receiver's type) or a call of a builtin, unless the
   allow-list below holds it and its operands raise nothing; an `==` whose
   equality may raise (`typed`, below); and a call of
   anything but a total function of the run, or a tag. A function
   parameter called (`next(parser)`) and a cut-over module's function are
   never total here: the first is unknown, and the second's OCaml is the
   hand's, not this Roc.

   A function is total when its value is a lambda (a top-level value that
   is not, `alias = M.crasher`, may be a function that crashes) with no
   port/fragments.txt entry (a fragment's OCaml is the hand's), and its
   body raises nothing out of it: its own `?` and `return` are caught at
   its boundary, so they don't count, but everything else above does,
   inside its lambdas too (a lambda may be called within). Recursion: the
   greatest fixed point, so functions that call only each other and raise
   nothing are total.

   An operand that assigns a `var` it does not declare (a block operand's
   `$n = M.next(n)`) is order-sensitive even when nothing in it raises:
   OCaml would run it after the operands to its right, which may read the
   var or assign it too. Then every operand gets its let, in source order
   (`operand_binding_flags`).

   An accepted divergence: a total function may still not return, by
   looping forever or by overflowing the stack (`spin = |x| M.spin(x)`). In
   `Pair(M.spin(x), M.fail(x))` Roc hangs and the translation fails first.
   Making every recursive function non-total would undo most of this
   module's gain, so a program that hangs or overflows the stack may fail
   differently (docs/GATES.md, "Accepted divergences"). `decide` is the one
   entry that decides; translate.ml asks one question per construct and
   emits the answer: `operand_binding_flags` (a call's, a tuple's, a list's
   operands), `tuple_item_binding_flags` (a tuple `==`) and `hoistable_tries`
   (which `?`s it lifts into `let*`s, and whether it may). Every order rule
   is here, `direct_tries` (which `?`s Roc evaluates eagerly) included.
   They know a var by its name, which is sound only because translate.ml
   refuses a `var` that shadows a `var` in scope, for every definition
   (translate.ml's `name_resolution`, Var_shadows_var). *)

open Syntax

type t = { total : (string * string) list  (** (module, definition) *) }

let empty = { total = [] }

(* The (module, definition) a call's name names, among [defined]'s, the
   run's definitions. Roc qualifies a call of its own module's function
   (`Resolve.block`), so an unqualified name is a local (a parameter, a
   let): never taken for a definition it might shadow. *)
let callee ~defined (n : name) =
  let own =
    match n.qualifier with
    | None -> None
    | Some q -> (
      match String.index_opt q '.' with
      | None -> Some (q, n.base)
      | Some at -> Some (String.sub q 0 at, String.sub q (at + 1) (String.length q - at - 1) ^ "." ^ n.base))
  in
  match own with Some key when List.mem key defined -> Some key | _ -> None

(* The builtins that never raise when their operands don't: Roc's name
   (`List.map`, as a method call resolves by its receiver's type, or as
   written), the positions of the arguments that are functions it calls
   (the receiver is 0), and why it is total in the support library (roc_builtins/).
   A function argument is total only if it is a lambda whose body raises
   nothing, or a total function of the run. docs/builtins.md lists the same
   entries (a test holds the two in step). Off the list, and so raising:
   every number operation (`plus` and the other checked ones), and `get`,
   `first`'s kin and other lookups, kept off out of caution even where the
   library gives a result rather than a crash. *)
type builtin = { builtin : string; calls : int list; reason : string }

let total_builtins =
  [ { builtin = "List.len"; calls = []; reason = "a stored count" };
    { builtin = "List.is_empty"; calls = []; reason = "a stored count compared" };
    { builtin = "List.append"; calls = []; reason = "a persistent vector's push: no bound to break" };
    { builtin = "List.concat"; calls = []; reason = "appends each item" };
    { builtin = "List.map"; calls = [ 1 ]; reason = "total iff its function is" };
    { builtin = "List.any"; calls = [ 1 ]; reason = "total iff its predicate is" };
    { builtin = "List.drop_if"; calls = [ 1 ]; reason = "total iff its predicate is" };
    { builtin = "List.find_first"; calls = [ 1 ]; reason = "total iff its predicate is; absence is a result" };
    { builtin = "Str.concat"; calls = []; reason = "OCaml's `^`" };
    { builtin = "Str.starts_with"; calls = []; reason = "a prefix compare" };
    { builtin = "Str.join_with"; calls = []; reason = "a Buffer of the parts" };
    { builtin = "Str.count_utf8_bytes"; calls = []; reason = "String.length" };
    { builtin = "Str.is_empty"; calls = []; reason = "a string compare" };
    { builtin = "Dict.empty"; calls = []; reason = "a constant" };
    { builtin = "Dict.insert"; calls = []; reason = "an AVL insert, ordered by compare" };
    { builtin = "Dict.contains"; calls = []; reason = "an AVL lookup, ordered by compare" };
    { builtin = "Set.empty"; calls = []; reason = "a constant" };
    { builtin = "Set.insert"; calls = []; reason = "Set.add" };
    { builtin = "Set.contains"; calls = []; reason = "Set.mem" };
    { builtin = "Box.box"; calls = []; reason = "nothing in OCaml: the value itself" };
    { builtin = "Box.unbox"; calls = []; reason = "nothing in OCaml: the value itself" } ]

(* What only the types can say, read by translate.ml for a module: the
   builtin a method call names (`List.map` for `items.map(f)`), and the
   equality an `==` uses, by its left operand: a number's, a Str's or a
   Bool's (never raises), a function of the run (a nominal type's own
   is_eq, `Ast.Expression.is_eq`: as total as it is), or anything else
   (a derived equality, which may call an is_eq or compare an Rbuilder:
   counted as raising). *)
type equality = Primitive | Calls of name | Unknown

(* [native_addition]: whether a `+` is a count addition written as OCaml's
   own `+`, which never raises (counts.ml). *)
type typed = { method_builtin : expression -> string option; equality : expression -> equality; native_addition : expression -> bool }

let untyped = { method_builtin = (fun _ -> None); equality = (fun _ -> Unknown); native_addition = (fun _ -> false) }

(* Whether evaluating [e] may raise, with [total] the functions known never
   to and [typed] what the types say (`typed`, above). [inside_function]:
   whether [e] is a function's body, where a `?` or a `return` is caught at
   the function's boundary and so doesn't count, and a lambda's body counts
   (it may be called within); for an operand, a `?` or a `return` leaves
   it, and a lambda is only made. *)
let rec raises ?(hoisted = fun _ -> false) ~total ~typed ~inside_function (e : expression) =
  let again = raises ~hoisted ~total ~typed in
  (* An `==` or `!=`: Roc compares by the type's equality, which may be a
     function of the run (a nominal type's own is_eq). *)
  let equality_raises (left : expression) =
    match typed.equality left with Primitive -> false | Calls n -> not (total n) | Unknown -> true
  in
  let any = List.exists (again ~inside_function) in
  (* A builtin's call: on the list, each function argument total, the rest
     raising nothing. *)
  let builtin_raises name operands =
    match List.find_opt (fun b -> Some b.builtin = name) total_builtins with
    | None -> true
    | Some b ->
      List.exists
        (fun (i, (operand : expression)) ->
          if not (List.mem i b.calls) then again ~inside_function operand
          else
            match operand.shape with
            | Lambda { body; _ } -> again ~inside_function:true body
            | Variable n -> not (total n)
            | _ -> true)
        (List.mapi (fun i x -> (i, x)) operands)
  in
  match e.shape with
  | Integer _ | Fraction _ | Character _ | Variable _ | Tag _ | Unread _ -> false
  | Lambda { body; _ } -> inside_function && again ~inside_function body
  | Binary { operator = Plus; left; right } when typed.native_addition e -> any [ left; right ]
  (* `/` on F64 never raises, but it counts with the rest: the order lets
     it costs are harmless, and `//` crashes on a zero divisor. *)
  | Binary { operator = Plus | Minus | Times | Divide | Divide_truncated; _ } | Negate _ | Crash _ -> true
  | Method_call { receiver; arguments; _ } -> builtin_raises (typed.method_builtin e) (receiver :: arguments)
  | Binary { operator = Equal | Not_equal; left = { shape = Tuple lefts; _ }; right = { shape = Tuple rights; _ } } ->
    List.exists equality_raises lefts || any lefts || any rights
  | Binary { operator = Equal | Not_equal; left; right } -> equality_raises left || any [ left; right ]
  | Try_or_return _ when hoisted e -> false
  | Try_or_return inner | Return_expression inner -> (not inside_function) || again ~inside_function inner
  | Call { callee = { shape = Tag _; _ }; arguments } -> any arguments
  | Call { callee = { shape = Variable n; _ }; arguments } when total n -> any arguments
  | Call { callee = { shape = Variable { qualifier = Some q; base }; _ }; arguments } when not (String.contains q '.') ->
    builtin_raises (Some (q ^ "." ^ base)) arguments
  | Call _ -> true
  | Parenthesized _ | Not _ | Field_access _ | String_literal _ | Binary _ | Record _ | Tuple _ | List_literal _ -> any (parts e)
  | If _ | Match _ -> any (parts e)
  | Block statements ->
    List.exists
      (fun (s : statement) ->
        match s.shape with
        | Return value -> (not inside_function) || again ~inside_function value
        | _ -> any (statement_parts s))
      statements

(* The run's total functions: [definitions] are its reached definitions,
   each with its module; [cut_over]'s are context, never total, and so are
   [fragments]' (module, definition) pairs;
   [typed m] reads module m's types (`typed`, above). *)
let decide ~(definitions : (string * definition) list) ~cut_over ~fragments ~typed =
  let defined = List.map (fun (m, d) -> (m, d.definition_name)) definitions in
  let candidates =
    List.filter
      (fun (m, d) ->
        (not (List.mem m cut_over))
        && (not (List.mem (m, d.definition_name) fragments))
        && match d.definition_value.shape with Lambda _ -> true | _ -> false)
      definitions
  in
  let rec settle total =
    let is_total n = match callee ~defined n with Some key -> List.mem key total | None -> false in
    let still =
      List.filter
        (fun (m, d) ->
          List.mem (m, d.definition_name) total
          && not (raises ~total:is_total ~typed:(typed m) ~inside_function:true d.definition_value))
        candidates
    in
    let next = List.map (fun (m, d) -> (m, d.definition_name)) still in
    if List.length next = List.length total then { total } else settle next
  in
  settle (List.map (fun (m, d) -> (m, d.definition_name)) candidates)

(* The `var`s an expression assigns and does not declare itself, `$` and
   all. A block's `var` hides only the assignments after it in that block.
   Nothing is looked at under a node for which [skip] is true. *)
let rec assigned_outside ?(skip = fun _ -> false) (e : expression) =
  if skip e then []
  else
    match e.shape with
    | Block statements ->
      let rec each declared = function
        | [] -> []
        | (s : statement) :: rest ->
          let inside = List.concat_map (assigned_outside ~skip) (statement_parts s) in
          let inside = List.filter (fun v -> not (List.mem v declared)) inside in
          (match s.shape with
           | Assign { variable; _ } when not (List.mem variable declared) -> variable :: inside @ each declared rest
           | Var { variable; _ } -> inside @ each (variable :: declared) rest
           | _ -> inside @ each declared rest)
      in
      each [] statements
    | _ -> List.concat_map (assigned_outside ~skip) (parts e)

(* The `var`s an expression reads, assigns or declares, `$` and all; nothing
   under a node for which [skip] is true. *)
let rec vars_mentioned ~skip (e : expression) =
  if skip e then []
  else
    let read = match e.shape with Variable { qualifier = None; base } when String.starts_with ~prefix:"$" base -> [ base ] | _ -> [] in
    let in_statements =
      match e.shape with
      | Block statements ->
        List.concat_map
          (fun (s : statement) ->
            (match s.shape with Assign { variable; _ } | Var { variable; _ } -> [ variable ] | _ -> [])
            @ List.concat_map (vars_mentioned ~skip) (statement_parts s))
          statements
      | _ -> []
    in
    read @ in_statements @ List.concat_map (vars_mentioned ~skip) (parts e)

(* Whether the node numbered [id] is [e] or reachable from it through
   `parts`, which never enter a block's statements. *)
let rec parts_reach_id id (e : expression) = e.id = id || List.exists (parts_reach_id id) (parts e)

(* The `?`s an expression evaluates directly, innermost first in source
   order: not those inside a block, a branch, a lambda or a lazy operand,
   which a `let*` before the expression would evaluate too early. *)
let rec direct_tries (e : expression) : expression list =
  match e.shape with
  | Try_or_return inner -> direct_tries inner @ [ e ]
  | Block _ | Lambda _ -> []
  | If { condition; _ } -> direct_tries condition
  | Match { scrutinee; _ } -> direct_tries scrutinee
  | Binary { operator = And | Or | Default_on_error; left; _ } -> direct_tries left
  | _ -> List.concat_map direct_tries (parts e)

(* What Roc evaluates before the node [target] (by id) in [roots], each a
   whole subtree, left to right: the roots before the one that contains it,
   and at each node on the way down, the parts to the left of the one that
   contains it. Sound for a target `direct_tries` gives, as a part's order
   is its evaluation order on every path down to one (an if's condition and
   a match's scrutinee come first, an `&&`'s left; a record's fields in the
   literal's order, as Roc's are: docs/GATES.md). *)
let evaluated_before target roots =
  let rec left_of = function
    | [] -> []
    | (e : expression) :: rest -> if parts_reach_id target e then down e else e :: left_of rest
  and down (e : expression) = if e.id = target then [] else left_of (parts e) in
  left_of roots

(* Whether evaluating [e], an operand, may raise; [typed] as above. *)
let may_raise t ~typed (e : expression) =
  let total n = Option.is_some (callee ~defined:t.total n) in
  raises ~total ~typed ~inside_function:false e

(* For each operand, whether to bind it: every one, when some operand
   assigns a `var` from outside it (any other may read it); else those that
   may raise, when at least [raising_at_least] may; else none. *)
let binding_flags t ~typed ~raising_at_least (operands : expression list) =
  if List.exists (fun e -> assigned_outside e <> []) operands then List.map (fun _ -> true) operands
  else
    let raising = List.map (may_raise t ~typed) operands in
    if List.length (List.filter Fun.id raising) < raising_at_least then List.map (fun _ -> false) operands else raising

(* For each of a construct's operands, in source order, whether translate.ml
   binds it to a let first, to keep Roc's order: as `binding_flags`, where
   two or more raise (one alone has nothing to be reordered against). *)
let operand_binding_flags t ~typed operands = binding_flags t ~typed ~raising_at_least:2 operands

(* For each item of a tuple `==`, left tuple's then right's, whether
   translate.ml binds it first: every one that may raise, even one alone,
   as the pairs' `&&` would skip the items after the first unequal pair;
   every item where one assigns an outer var. *)
let tuple_item_binding_flags t ~typed items = binding_flags t ~typed ~raising_at_least:1 items

(* Whether [tries], the `?`s [within] evaluates directly, may be hoisted
   into `let*`s ahead of everything else there, keeping Roc's order.

   Hoisted, each `?` runs with its operand ahead of all that Roc evaluates
   before it, outside the operands of the `?`s hoisted with it (a later
   `?`'s other arguments too, when it contains this one). So all that must
   be inert: it may not raise, may not assign a `var` from outside it, and
   may not mention a `var` that a hoisted operand assigns. What Roc
   evaluates after a `?` stays after it. *)
let hoist_keeps_order t ~typed ~within ~(tries : expression list) =
  let hoisted (x : expression) = List.exists (fun (tried : expression) -> tried.id = x.id) tries in
  let assigned_by_tries = List.concat_map (fun (tried : expression) -> List.concat_map (fun operand -> assigned_outside operand) (parts tried)) tries in
  let total n = Option.is_some (callee ~defined:t.total n) in
  (* A hoisted `?` raises nothing here: it runs first, operand and all. *)
  let inert (e : expression) =
    (not (raises ~hoisted ~total ~typed ~inside_function:false e))
    && assigned_outside ~skip:hoisted e = []
    && not (List.exists (fun v -> List.mem v assigned_by_tries) (vars_mentioned ~skip:hoisted e))
  in
  List.for_all (fun (tried : expression) -> List.for_all inert (evaluated_before tried.id within)) tries

(* The one question translate.ml's hoist asks of [within], the expressions
   one construct evaluates (a statement's parts, an if's condition): the
   `?`s it evaluates directly, innermost first in source order, to hoist
   into `let*`s (Ok, [] for none); or, where hoisting them would break
   Roc's order, the first of them (Error), and the definition takes the
   exception form, which evaluates each `?` in place. *)
let hoistable_tries t ~typed ~within =
  match List.concat_map direct_tries within with
  | first :: _ as tries when not (hoist_keeps_order t ~typed ~within ~tries) -> Error first
  | tries -> Ok tries

(* The parts of a statement that a hoist ahead of it may lift `?`s from,
   for `hoistable_tries`: none of a loop's, else all its parts. A while's
   condition and body run again on each pass. A `for`'s items are
   evaluated once, outside the loop's lambda (`Rlist.iter (items)`), so a
   `?` there could be hoisted; it is kept out to stay conservative. *)
let statement_hoist_scope (s : statement) = match s.shape with While _ | For _ -> [] | _ -> statement_parts s
