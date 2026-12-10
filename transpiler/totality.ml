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
   (a builtin's, by the receiver's type: not looked into); and a call of
   anything but a total function of the run, or a tag. A function
   parameter called (`next(parser)`), a builtin and a cut-over module's
   function are never total here: the first is unknown, the second is not
   looked into, and the third's OCaml is the hand's, not this Roc.

   A function is total when its body raises nothing out of it: its own
   `?` and `return` are caught at its boundary, so they don't count, but
   everything else above does, inside its lambdas too (a lambda may be
   called within). Recursion: the greatest fixed point, so functions that
   call only each other and raise nothing are total. `decide` is the one
   entry; translate.ml asks `may_raise`. *)

open Syntax

type t = { total : (string * string) list  (** (module, definition) *) }

let empty = { total = [] }

(* The (module, definition) a name read in [module_name] calls, among
   [defined]'s, the run's definitions. *)
let callee ~defined ~module_name (n : name) =
  let own =
    match n.qualifier with
    | None -> Some (module_name, n.base)
    | Some q -> (
      match String.index_opt q '.' with
      | None -> Some (q, n.base)
      | Some at -> Some (String.sub q 0 at, String.sub q (at + 1) (String.length q - at - 1) ^ "." ^ n.base))
  in
  match own with Some key when List.mem key defined -> Some key | _ -> None

(* Whether evaluating [e] may raise, with [total] the functions known never
   to. [inside_function]: whether [e] is a function's body, where a `?` or
   a `return` is caught at the function's boundary and so doesn't count,
   and a lambda's body counts (it may be called within); for an operand,
   a `?` or a `return` leaves it, and a lambda is only made. *)
let rec raises ~total ~module_name ~inside_function (e : expression) =
  let any = List.exists (raises ~total ~module_name ~inside_function) in
  match e.shape with
  | Integer _ | Fraction _ | Character _ | Variable _ | Tag _ | Unread _ -> false
  | Lambda { body; _ } -> inside_function && raises ~total ~module_name ~inside_function body
  | Binary { operator = Plus | Minus | Times; _ } | Negate _ | Crash _ | Method_call _ -> true
  | Try_or_return inner | Return_expression inner -> (not inside_function) || raises ~total ~module_name ~inside_function inner
  | Call { callee = { shape = Tag _; _ }; arguments } -> any arguments
  | Call { callee = { shape = Variable n; _ }; arguments } -> (not (total module_name n)) || any arguments
  | Call _ -> true
  | Parenthesized _ | Not _ | Field_access _ | String_literal _ | Binary _ | Record _ | Tuple _ | List_literal _ -> any (parts e)
  | If _ | Match _ -> any (parts e)
  | Block statements ->
    List.exists
         (fun (s : statement) ->
           match s.shape with
           | Return value -> (not inside_function) || raises ~total ~module_name ~inside_function value
           | _ -> any (statement_parts s))
         statements

(* The run's total functions: [definitions] are its reached definitions,
   each with its module; [cut_over]'s are context, never total. *)
let decide ~(definitions : (string * definition) list) ~cut_over =
  let defined = List.map (fun (m, d) -> (m, d.definition_name)) definitions in
  let candidates = List.filter (fun (m, _) -> not (List.mem m cut_over)) definitions in
  let rec settle total =
    let is_total module_name n =
      match callee ~defined ~module_name n with Some key -> List.mem key total | None -> false
    in
    let still =
      List.filter
        (fun (m, d) ->
          List.mem (m, d.definition_name) total
          && not (raises ~total:is_total ~module_name:m ~inside_function:true d.definition_value))
        candidates
    in
    let next = List.map (fun (m, d) -> (m, d.definition_name)) still in
    if List.length next = List.length total then { total } else settle next
  in
  settle (List.map (fun (m, d) -> (m, d.definition_name)) candidates)

(* Whether evaluating [e], an operand in [module_name], may raise. *)
let may_raise t ~module_name (e : expression) =
  let defined = t.total in
  let total module_name n = Option.is_some (callee ~defined ~module_name n) in
  raises ~total ~module_name ~inside_function:false e
