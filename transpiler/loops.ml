(* Loops as tail-recursive local functions (docs/PLAN.md): the analysis and
   the rewrite, in one place.

   A `while` in a function's result position whose carried variables (the
   outer `var`s its body assigns) are assigned only by statements of the
   body's own block becomes

     let rec loop_n x y = if <condition> then <body, ending loop_n x' y'> else <what follows the loop>
     in loop_n x y

   so a `return` in the body is the function's value, a `?` is a `let*`, the
   code after the loop is the continuation, and `loop_n` is a true tail call:
   no ref, no exception. Anything else keeps the translation of a `while`
   with refs. The `for` fold (translate.ml) is the simpler special case. *)

open Syntax

(* The variables assigned anywhere in an expression (their Roc names, `$x`). *)
let rec assigned (e : expression) =
  let in_statement (s : statement) =
    match s.shape with
    | Assign { variable; assigned = value } -> variable :: assigned value
    | Let { bound = x; _ } | Var { initial = x; _ } | Return x | Expression_statement x -> assigned x
    | While { condition; body } -> assigned condition @ assigned body
    | For { items; body; _ } -> assigned items @ assigned body
    | Annotation _ | Unread_statement _ -> []
  in
  match e.shape with
  | Block statements -> List.concat_map in_statement statements
  | Lambda _ -> []
  | Integer _ | Fraction _ | Character _ | Variable _ | Tag _ | Unread _ -> []
  | String_literal parts -> List.concat_map (function Text _ -> [] | Interpolation x -> assigned x) parts
  | Call { callee; arguments } -> List.concat_map assigned (callee :: arguments)
  | Method_call { receiver; arguments; _ } -> List.concat_map assigned (receiver :: arguments)
  | Field_access { record; _ } -> assigned record
  | Binary { left; right; _ } -> assigned left @ assigned right
  | Not x | Negate x | Parenthesized x | Try_or_return x | Return_expression x | Crash x -> assigned x
  | If { condition; then_branch; else_branch } ->
    assigned condition @ assigned then_branch @ (match else_branch with Some x -> assigned x | None -> [])
  | Match { scrutinee; branches } ->
    assigned scrutinee @ List.concat_map (fun b -> (match b.guard with Some g -> assigned g | None -> []) @ assigned b.body) branches
  | Record { base; fields } -> (match base with Some b -> assigned b | None -> []) @ List.concat_map (fun f -> assigned f.value) fields
  | List_literal items | Tuple items -> List.concat_map assigned items

(* The assignments that are statements of the loop body's own block. *)
let straight_line variable (loop_statements : statement list) =
  List.length (List.filter (fun (s : statement) -> match s.shape with Assign { variable = v; _ } -> v = variable | _ -> false) loop_statements)

(* How many of [variable]'s assignments a `while` statement carries, when it
   carries all of its body's (each a statement of the body's block). *)
let carried_assignments variable (s : statement) =
  match s.shape with
  | While { body = { shape = Block loop_statements; _ } as body; _ } ->
    let all = List.length (List.filter (( = ) variable) (assigned body)) in
    if all > 0 && all = straight_line variable loop_statements then all else 0
  | _ -> 0

(* The variables a `while` carries, given the current modes' threaded ones. *)
let carried ~threaded (s : statement) =
  match s.shape with
  | While { body; _ } -> List.sort_uniq compare (List.filter threaded (assigned body))
  | _ -> []

(* The rewrite's text: the local function and its first call. *)
let text ~(name : Provenance.generated) ~parameters ~arguments ~lets ~condition ~body ~continuation =
  Printf.sprintf "let rec %s %s =\n%s(if %s then %s\nelse %s)\nin\n%s %s" name.binder (String.concat " " parameters) lets condition
    ("(" ^ body ^ ")") ("(" ^ continuation ^ ")") name.read (String.concat " " arguments)
