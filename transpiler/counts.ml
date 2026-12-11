(* Native ints for counts (the owner's decision 4: native ints for
   additions on counts and indices only). Roc's U64 and I64 live in OCaml's
   63-bit int, and every `+` goes through U64.plus or I64.plus, which
   raise past 63 bits (docs/PLAN.md, "Numbers are pragmatic"). Where an
   addition provably never gets there, it is OCaml's own `+`: written as
   the hand code writes it, and total (Totality reads `native_addition`), so
   no operand is bound to keep an order a raise would need.

   `decide` is the one entry, run once for the run (main.ml); translate.ml
   and totality.ml only consult `native`. The rule, per function:

   - A *counter* is a `var` whose every declaration in the function starts
     it at an integer literal of at most 2^31, and whose every assignment
     is the counter plus the literal 1. A var is local: no code outside the
     function writes it, and a lambda writes only the vars it declares
     itself (Var_capture), so these are all its values.
   - A *count addition* is `$x + 1` (or `1 + $x`) of a counter, anywhere
     in the function: its assignments, and reads such as an index's
     `$i + 1`.
   - The bound: a counter starts at most 2^31 and grows by 1 a step, so
     after n steps it is at most 2^31 + n, and its addition gives at most
     2^31 + n + 1. Reaching OCaml's max_int (2^62 - 1) takes about 4.6e18
     steps, beyond any run; U64.plus would raise at the same place, never
     earlier. So `+` is exact wherever U64.plus is.
   - Only U64 and I64 (`decide`'s [library_of]): U8 and U32 crash at their
     own smaller bound, which a count may reach; a Dec isn't written with
     a library `+`.

   Declined, with why (main.exe prints them): a var with a `+ 1` that
   starts elsewhere (a parameter, a field, a length) or is written any
   other way; and every record field: a record can be built by code the
   run doesn't see (a cut-over module, an entry point's caller), so no
   field's writes are all known. *)

open Syntax

(* Node ids number a module's nodes from 1 (flat_tree.ml), so two modules
   share ids: every node here is keyed by its module too. *)
type t = {
  native_additions : (string * int) list;  (** each native `+` node, by (module, id) *)
  native_counters : (string * string) list;  (** `Module.function` and each counter whose additions are native *)
  declined : (string * string) list;  (** `Module.function $var` with why its `+ 1` keeps the checked form *)
}

let empty = { native_additions = []; native_counters = []; declined = [] }

(* The largest start a counter may have. *)
let start_bound = 1 lsl 31

let small_literal (e : expression) =
  match e.shape with
  | Integer text -> ( match int_of_string_opt text with Some n -> n >= 0 && n <= start_bound | None -> false)
  | _ -> false

let is_one (e : expression) = match e.shape with Integer "1" -> true | _ -> false

(* The var an addition `$x + 1` or `1 + $x` adds one to, if it is one. *)
let incremented (e : expression) =
  match e.shape with
  | Binary { operator = Plus; left = { shape = Variable { qualifier = None; base }; _ }; right } when is_one right && String.length base > 0 && base.[0] = '$' -> Some base
  | Binary { operator = Plus; left; right = { shape = Variable { qualifier = None; base }; _ } } when is_one left && String.length base > 0 && base.[0] = '$' -> Some base
  | _ -> None

(* Every expression and statement of a definition, lambdas included. *)
let rec expressions (e : expression) =
  e
  :: (match e.shape with
     | Block statements -> List.concat_map (fun s -> List.concat_map expressions (statement_parts s)) statements
     | _ -> List.concat_map expressions (parts e))

let rec statements (e : expression) =
  match e.shape with
  | Block ss -> List.concat_map (fun s -> s :: List.concat_map statements (statement_parts s)) ss
  | _ -> List.concat_map statements (parts e)

(* [definitions]: each translated module's reached definitions, by module;
   [library_of module_name e]: the number library a `+` node adds with
   (`U64`, `I64`, `U8`, ...), by its left operand's checked type, as
   translate.ml writes it; None for a Dec or an unknown type. *)
let decide ~library_of ~(definitions : (string * definition) list) =
  List.fold_left
    (fun t (module_name, (d : definition)) ->
      let where = module_name ^ "." ^ d.definition_name in
      let all_statements = statements d.definition_value in
      let all_expressions = expressions d.definition_value in
      let additions = List.filter_map (fun e -> Option.map (fun v -> (v, e)) (incremented e)) all_expressions in
      let vars = List.sort_uniq compare (List.map fst additions) in
      List.fold_left
        (fun t variable ->
          let initials = List.filter_map (fun (s : statement) -> match s.shape with Var { variable = v; initial } when v = variable -> Some initial | _ -> None) all_statements in
          let assigned = List.filter_map (fun (s : statement) -> match s.shape with Assign { variable = v; assigned } when v = variable -> Some assigned | _ -> None) all_statements in
          let why =
            if initials = [] then Some "it is no var of this function"
            else if not (List.for_all small_literal initials) then Some "it starts at no integer literal of at most 2^31"
            else if not (List.for_all (fun a -> incremented a = Some variable) assigned) then Some "an assignment is not the var plus 1"
            else
              match
                List.find_map
                  (fun (v, e) -> if v <> variable then None else match library_of module_name e with Some ("U64" | "I64") -> None | Some l -> Some l | None -> Some "no U64 or I64 (a Dec, or untyped)")
                  additions
              with
              | Some library -> Some ("it adds with " ^ library ^ ": only U64 and I64 are native (U8 and U32 crash at a smaller bound)")
              | None -> None
          in
          match why with
          | Some why -> { t with declined = t.declined @ [ (where ^ " " ^ variable, why) ] }
          | None ->
            let ids = List.filter_map (fun (v, (e : expression)) -> if v = variable then Some (module_name, e.id) else None) additions in
            { t with native_additions = t.native_additions @ ids; native_counters = t.native_counters @ [ (where, variable) ] })
        t vars)
    empty definitions

(* Whether [e], a node of [module_name], is a count addition written as
   OCaml's `+` (its library was checked by `decide`). *)
let native t ~module_name (e : expression) = List.mem (module_name, e.id) t.native_additions
