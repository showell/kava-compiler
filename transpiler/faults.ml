(* Pass 4, faults (docs/PLAN.md, "Passes from the hand cleanup"): where the
   Roc threads a failure through Try only to stop the parse, the
   translation raises one exception a module, `Fault`, where the Err is
   made, and catches it only where the result form is still wanted. The
   hand parser's rule (front_end/parser.ml's header): one Fault inside the
   module, caught at its entry, seen by nothing outside it.

   `decide` is the one entry, run once for the run. A module's fault type
   is the error type most of its functions' Try results share (after
   aliases: `ParserBasics.ParsedExpression` is a Try). Then:

   - A function *raises* (`raising_functions`) when it is a lambda of a module the
     run translates, annotated with a Try of the module's fault type, no
     entry point and no fragment, and every use of it in the run is a call
     in a *host* of the same module (a function annotated with a Try of the
     same fault type, not inside a lambda there), as `f(...)?` or as a
     value the host returns unchanged: in a result position (`result
     position`, below) or as a `return`'s value. Its OCaml returns the Try's
     Ok type, and its Err raises `Fault`. A function read as a value, called
     from another module, inspected (`match f(x)`, `??`, bound to a name) or
     called inside a lambda keeps the result form: callers that recover
     from its Err keep it a result, as the hand ParserBasics does.
   - A host that calls a raising function and does not raise itself
     *catches* (`catching_functions`): its body is written in the raising form, and
     wrapped so a Fault becomes its Error. An entry point such as
     Parser.program_of is one.

   In a raising or catching function (translate.ml's raising form), `f(x)?`
   of a raising f is the call, `g(x)?` of any other Try is its value or its
   Err raised, a result position's `Ok(x)` is x and `Err(e)` a raise, and a
   `return` of an Err raises with no handler.

   Evaluation order: a raise inside an operand stops the OCaml at the
   first raise in OCaml's right-to-left order, unless the operands are
   bound. The raise sites in an operand are a `?` (a raising function's
   call, or `or_fault`) and a `return` (`return Err(e)` raises Fault in
   place). Totality counts both as raising in an operand (Totality.raises,
   `Try_or_return` and `Return_expression` with `inside_function` false), so
   translate.ml's in_source_order binds every operand holding one, in
   source order, once two may raise. A raising function Totality calls
   total (its Roc body's Errs are values there) is called only under a `?`
   or in a result position, never bare in an operand.

   The guards, each covering what it says:
   - the output check, transpiler/checks/fault_order.ml, run with the names check on
     every transpile: in the emitted OCaml's typed trees, no construct of
     unspecified order (an application, a tuple, a record and its base, a
     constructor of several arguments, an array) holds two parts that may
     raise Fault, read from the output alone (a `Fault`, a call of a
     function whose body may raise one, a passed function that may). It
     holds every operand shape, interpolation and `return` included, and
     doesn't ask totality.ml. Its fixtures (transpiler/checks/name_fixtures.ml,
     faults_two_operands_clean and _caught): a near miss that must check clean, which a
     broken Totality `?` rule unbinds and fails, and a planted capture.
   - the unit tests (test/test_transpiler.ml): two faulting operands bound
     left first, beside one that binds nothing.
   - the corpus: every oracle fault passes through the raising form, but no
     corpus construct has two faulting operands, so the oracles alone would
     not catch a broken order rule. *)

open Syntax

type t = {
  fault_types : (string * type_expression) list;  (** each module with raising functions, and its fault type *)
  raising_functions : (string * type_expression) list;
      (** `Module.function`, with its Try's Ok type: the functions whose Err raises *)
  catching_functions : (string * type_expression) list;
      (** `Module.function`, with its Try's Ok type: hosts that call a raising function and give a result *)
  results_kept : (string * string) list;  (** `Module.function` with why it keeps the result form (main.exe prints them) *)
}

let empty = { fault_types = []; raising_functions = []; catching_functions = []; results_kept = [] }

(* A type's text with no spans, to compare two types. *)
let rec type_key (t : type_expression) =
  match t.shape with
  | Type_name n -> n
  | Type_apply { constructor; arguments } -> constructor ^ "(" ^ String.concat ", " (List.map type_key arguments) ^ ")"
  | Type_function { parameters; result } -> "(" ^ String.concat ", " (List.map type_key parameters) ^ " -> " ^ type_key result ^ ")"
  | Type_record fields -> "{" ^ String.concat ", " (List.map (fun f -> f.field_name ^ " : " ^ type_key f.field_type) fields) ^ "}"
  | Type_tag_union tags ->
    "[" ^ String.concat ", " (List.map (fun t -> t.tag_name ^ "(" ^ String.concat ", " (List.map type_key t.payload_types) ^ ")") tags) ^ "]"
  | Type_variable v -> "'" ^ v
  | Type_tuple items -> "(" ^ String.concat ", " (List.map type_key items) ^ ")"
  | Unread_type _ -> "?"

(* [t] with each type variable of [substitution] replaced. *)
let rec substitute substitution (t : type_expression) =
  let again = substitute substitution in
  match t.shape with
  | Type_variable v -> ( match List.assoc_opt v substitution with Some x -> x | None -> t)
  | Type_apply { constructor; arguments } -> { t with shape = Type_apply { constructor; arguments = List.map again arguments } }
  | Type_function { parameters; result } -> { t with shape = Type_function { parameters = List.map again parameters; result = again result } }
  | Type_record fields -> { t with shape = Type_record (List.map (fun f -> { f with field_type = again f.field_type }) fields) }
  | Type_tag_union tags -> { t with shape = Type_tag_union (List.map (fun g -> { g with payload_types = List.map again g.payload_types }) tags) }
  | Type_tuple items -> { t with shape = Type_tuple (List.map again items) }
  | Type_name _ | Unread_type _ -> t

(* The Ok and error types of a written type that is a Try, through the
   run's aliases ([aliases]: each `Module.Name` with its parameters and
   definition). *)
let rec try_parts ~aliases (t : type_expression) =
  match t.shape with
  | Type_apply { constructor = "Try"; arguments = [ ok; error ] } -> Some (ok, error)
  | Type_name n -> (
    match List.assoc_opt n aliases with Some ([], definition) -> try_parts ~aliases definition | _ -> None)
  | Type_apply { constructor; arguments } -> (
    match List.assoc_opt constructor aliases with
    | Some (parameters, definition) when List.length parameters = List.length arguments ->
      try_parts ~aliases (substitute (List.combine parameters arguments) definition)
    | _ -> None)
  | _ -> None

(* Why an error type can't be a fault type, if it can't: a type variable
   (a generic helper's `Try(a, e)`: `exception Fault of 'e` is no OCaml), a
   type not read, or one bare tag (options.ml may make that Try an option,
   which the raising form's `Ok`, `Error` and `or_fault` don't fit). *)
let rec unusable ~aliases (t : type_expression) =
  match t.shape with
  | Type_variable v -> Some ("its error type is the type variable " ^ v ^ ", which no exception can carry")
  | Unread_type _ -> Some "its error type wasn't read"
  | Type_tag_union [ { payload_types = []; tag_name } ] -> Some ("its error is the one bare tag " ^ tag_name ^ ", whose Try options.ml may make an option")
  | Type_name n -> ( match List.assoc_opt n aliases with Some ([], definition) -> unusable ~aliases definition | _ -> None)
  | Type_apply { arguments; _ } -> List.find_map (unusable ~aliases) arguments
  | Type_record fields -> List.find_map (fun f -> unusable ~aliases f.field_type) fields
  | Type_tag_union tags -> List.find_map (fun g -> List.find_map (unusable ~aliases) g.payload_types) tags
  | Type_tuple items -> List.find_map (unusable ~aliases) items
  | Type_function _ -> None

(* A definition's Try result: its Ok and error types. *)
let try_result ~aliases (d : definition) =
  match (d.definition_value.shape, Option.map (fun (a : type_expression) -> a.shape) d.annotation) with
  | Lambda _, Some (Type_function { result; _ }) -> try_parts ~aliases result
  | _ -> None

(* The own function a call's name names: `Parser.statement` in Parser is
   `statement`. Roc qualifies a call of its own module's function. *)
let own_function module_name (n : name) = Module_report.own_name module_name n

(* ---- The result position: its one home ----

   A function's result position is where its value is given: the body; a
   parenthesized expression or a `return`'s value there; both branches of
   an if with an else there; every branch of a match there; and in a block
   there, the steps `block_step` names. Two walks read it, and both descend
   only through `result_step` and `block_step`, so neither can name a
   result position the other doesn't: translate.ml's `tail` (which writes
   each position, and in the raising form writes its value through
   `result_value`) and `result_positions` below (which collects them, for
   `decide`'s propagating uses, the raising form's Early_return and the
   tail-recursion refusal). translate.ml also reuses `tail` outside the
   result position, never in the raising form: for a `?` operand that
   holds a `return` (`hoist`), for a let's value lifted to a Try
   (`tail_lifted`), and for a statement `if c { f()? }`'s branch, lifted
   to a Try of `{}` (tail_block, through `tail_lifted`);
   `result_positions` walks none of them, by design. *)

(* Whether an expression ends every path in a `return`. *)
let rec always_returns (e : expression) =
  match e.shape with
  | Return_expression _ -> true
  | Block statements ->
    List.exists (fun (s : statement) -> match s.shape with Return _ -> true | _ -> false) statements
    || (match List.rev statements with
        | { shape = Expression_statement last; _ } :: _ -> always_returns last
        | _ -> false)
  | If { then_branch; else_branch = Some else_branch; _ } -> always_returns then_branch && always_returns else_branch
  | Match { branches; _ } -> List.for_all (fun (b : branch) -> always_returns b.body) branches
  | Parenthesized inner -> always_returns inner
  | _ -> false

(* How an expression in a result position passes the position on. *)
type result_step =
  | Given  (** the expression's own value is the result *)
  | Parenthesized_value of expression
  | Returned_value of expression  (** `return e` as a value: e is in the position *)
  | Both_branches of { condition : expression; then_branch : expression; else_branch : expression }
  | Every_branch of { scrutinee : expression; branches : branch list }
  | Statements of statement list  (** a block, never empty *)

let result_step (e : expression) =
  match e.shape with
  | Block (_ :: _ as statements) -> Statements statements
  | Parenthesized inner -> Parenthesized_value inner
  | Return_expression returned -> Returned_value returned
  | If { condition; then_branch; else_branch = Some else_branch } -> Both_branches { condition; then_branch; else_branch }
  | Match { scrutinee; branches } -> Every_branch { scrutinee; branches }
  | _ -> Given

(* How a block in a result position passes it on, from its first
   statement. [carries] says whether a `while` statement goes on as a
   tail-recursive local function (loops.ml; the caller's var modes
   decide), whose body is then in the result position, followed by the
   call that goes round again (`next_round`). *)
type block_step =
  | No_statements  (** the value is `()` *)
  | Last_value of expression  (** the last statement, an expression: in the position *)
  | Return_statement of statement * expression  (** `return e`: e in the position; the rest is never reached *)
  | Carried_loop of { loop : statement; condition : expression; loop_body : expression; loop_statements : statement list; rest : statement list }
      (** the loop's statements then its next round are in the position, and so is [rest] *)
  | Returning_if of { condition : expression; then_branch : expression; rest : statement list }
      (** `if c { ... return x }` then the rest: the then branch and the rest (as its else) are in the position *)
  | Continuing_match of { scrutinee : expression; branches : branch list; rest : statement list }
      (** a match whose branches all return but at most one: the returning ones are in the position; the one other
          is a value, followed by [rest], which is *)
  | Next_statement of statement * statement list  (** a statement, then [rest] in the position *)

let block_step ~carries (statements : statement list) =
  match statements with
  | [] -> No_statements
  | [ { shape = Expression_statement last; _ } ] -> Last_value last
  | ({ shape = Return returned; _ } as s) :: _ -> Return_statement (s, returned)
  | ({ shape = While { condition; body = { shape = Block loop_statements; _ } as loop_body }; _ } as loop) :: rest when carries loop ->
    Carried_loop { loop; condition; loop_body; loop_statements; rest }
  | { shape = Expression_statement { shape = If { condition; then_branch; else_branch = None }; _ }; _ } :: rest
    when always_returns then_branch ->
    Returning_if { condition; then_branch; rest }
  | { shape = Expression_statement { shape = Match { scrutinee; branches }; _ }; _ } :: rest
    when List.exists (fun (b : branch) -> always_returns b.body) branches
         && List.length (List.filter (fun (b : branch) -> not (always_returns b.body)) branches) <= 1 ->
    Continuing_match { scrutinee; branches; rest }
  | s :: rest -> Next_statement (s, rest)

(* A carried loop's body in the result position: its statements, then
   [next_round], the expression that goes round again. *)
let loop_round (loop : statement) loop_statements (next_round : expression) =
  loop_statements @ [ { loop with span = None; shape = Expression_statement next_round } ]

(* What `result_positions` collects for a body, outside lambdas. *)
type result_positions = {
  given : expression list;  (** the expressions whose own value is the result (Given), Roc's nodes only *)
  returns_in_position : int list;  (** the `return` nodes (expressions and statements) whose value is in a result position *)
}

(* The result positions of [body], walked through `result_step` and
   `block_step` exactly as translate.ml's `tail` walks them. [scope] is
   the caller's state for [carries], and [enter] gives it for a block
   in the position (translate.ml: the block's var modes on top). *)
let result_positions ~(scope : 'scope) ~(enter : 'scope -> statement list -> 'scope) ~(carries : 'scope -> statement -> bool)
    (body : expression) =
  let given = ref [] and returns_in_position = ref [] in
  let rec value scope (e : expression) =
    match result_step e with
    | Given -> given := e :: !given
    | Parenthesized_value inner -> value scope inner
    | Returned_value returned -> returns_in_position := e.id :: !returns_in_position; value scope returned
    | Both_branches { then_branch; else_branch; _ } -> value scope then_branch; value scope else_branch
    | Every_branch { branches; _ } -> List.iter (fun (b : branch) -> value scope b.body) branches
    | Statements statements -> block (enter scope statements) statements
  and block scope statements =
    match block_step ~carries:(carries scope) statements with
    | No_statements -> ()
    | Last_value last -> value scope last
    | Return_statement (s, returned) -> returns_in_position := s.id :: !returns_in_position; value scope returned
    | Carried_loop { loop; loop_body; loop_statements; rest; _ } ->
      (* The next round is the emitter's own call, no Roc node: Unread
         stands for it, and is never collected. *)
      let next_round = { loop_body with span = None; shape = Unread "the loop's next round" } in
      let round = loop_round loop loop_statements next_round in
      block (enter scope round) round;
      block scope rest
    | Returning_if { then_branch; rest; _ } -> value scope then_branch; block scope rest
    | Continuing_match { branches; rest; _ } ->
      List.iter (fun (b : branch) -> if always_returns b.body then value scope b.body) branches;
      if List.exists (fun (b : branch) -> not (always_returns b.body)) branches then block scope rest
    | Next_statement (_, rest) -> block scope rest
  in
  value scope body;
  { given = List.rev (List.filter (fun (e : expression) -> match e.shape with Unread _ -> false | _ -> true) !given);
    returns_in_position = List.rev !returns_in_position }

(* Every `return`'s value outside lambdas, with the return's node id. *)
let rec returns_outside_lambdas (e : expression) =
  match e.shape with
  | Lambda _ -> []
  | Return_expression x -> (e.id, x) :: returns_outside_lambdas x
  | Block statements ->
    List.concat_map
      (fun (s : statement) ->
        (match s.shape with Return x -> [ (s.id, x) ] | _ -> []) @ List.concat_map returns_outside_lambdas (statement_parts s))
      statements
  | _ -> List.concat_map returns_outside_lambdas (parts e)

(* The calls a host returns unchanged, by node id: those `given` in a
   result position, and those given in one by a `return` anywhere (the
   raising form writes every `return`'s value through `result_value`).
   A carried loop adds no call here: its body's positions are its
   `return`s' values and its next round, so [carries] can't move this
   set, and the walk runs with none. *)
let returned_calls (body : expression) =
  let collect e =
    (result_positions ~scope:() ~enter:(fun () _ -> ()) ~carries:(fun () _ -> false) e).given
  in
  List.filter_map
    (fun (e : expression) -> match e.shape with Call { callee = { shape = Variable _; _ }; _ } -> Some e.id | _ -> None)
    (collect body @ List.concat_map (fun (_, returned) -> collect returned) (returns_outside_lambdas body))

(* Whether an expression, in a result position, is an `Err(...)`: the
   raising form raises it in place, at any `return`, needing no handler. *)
let rec is_err_tag (e : expression) =
  match e.shape with
  | Parenthesized inner -> is_err_tag inner
  | Call { callee = { shape = Tag "Err"; _ }; arguments = [ _ ] } -> true
  | _ -> false

(* The raising form's Early_return: a function in it needs one when a
   `return` outside its result positions gives no Err (an Err raises
   Fault in place; a result position's `return` is its value). *)
let takes_early_return ~scope ~enter ~carries body =
  let positions = result_positions ~scope ~enter ~carries body in
  List.exists
    (fun (id, returned) -> (not (List.mem id positions.returns_in_position)) && not (is_err_tag returned))
    (returns_outside_lambdas body)

(* How the raising form writes the value of [e], a Try in a result
   position. *)
type result_writing =
  | Ok_value of expression  (** `Ok(x)`: x *)
  | Raised of expression  (** `Err(e)`: `raise (Fault e)` *)
  | Itself of expression  (** a crash; a raising function's call; the loop's next round: as written *)
  | Or_fault of expression  (** any other Try: its value, or its Err raised, through `or_fault` *)

(* [raising_call]: whether a call's name names a raising function;
   [next_round]: whether a callee's node is a loop's next round (the
   emitter's own call, which gives the Ok type in the raising form). *)
let rec result_value ~raising_call ~next_round (e : expression) =
  match e.shape with
  | Parenthesized inner -> result_value ~raising_call ~next_round inner
  | Call { callee = { shape = Tag "Ok"; _ }; arguments = [ value ] } -> Ok_value value
  | Call { callee = { shape = Tag "Err"; _ }; arguments = [ error ] } -> Raised error
  | Crash _ -> Itself e
  | Call { callee = { shape = Variable n; id; _ }; _ } when raising_call n || next_round id -> Itself e
  | _ -> Or_fault e

(* The `?` nodes of a body, outside its lambdas. *)
let rec tries_outside_lambdas (e : expression) =
  match e.shape with
  | Lambda _ -> []
  | Try_or_return inner -> e :: tries_outside_lambdas inner
  | Block statements -> List.concat_map (fun s -> List.concat_map tries_outside_lambdas (statement_parts s)) statements
  | _ -> List.concat_map tries_outside_lambdas (parts e)

(* [modules]: each module of the run with its reached definitions;
   [cut_over]: the modules past their cutover (their Roc is context, its
   uses count, nothing of theirs raises); [entries]: port/entry_points.txt's
   pairs; [fragments]: the (module, definition) pairs port/fragments.txt
   writes by hand. *)
let decide ~cut_over ~entries ~fragments ~(modules : (roc_module * definition list) list) =
  let aliases =
    List.concat_map
      (fun ((m : roc_module), _) ->
        List.map (fun (d : type_declaration) -> (m.module_name ^ "." ^ d.type_name, (d.type_parameters, d.definition))) m.type_declarations)
      modules
  in
  let declined = ref [] in
  let decline key why = if not (List.mem_assoc key !declined) then declined := (key, why) :: !declined in
  (* Each translated module's Try functions, with their Ok and error types. *)
  let tried =
    List.concat_map
      (fun ((m : roc_module), reached) ->
        if List.mem m.module_name cut_over then []
        else
          List.filter_map
            (fun d -> Option.map (fun (ok, error) -> (m.module_name, d, ok, error)) (try_result ~aliases d))
            reached)
      modules
  in
  (* A module's fault type: the error type most of its Try functions share,
     a tie going to the type whose text sorts first, so adding a function
     can't flip it silently by its place in the source; among the error
     types `unusable` allows. *)
  let majority_error_type module_name =
    let keys = List.filter_map (fun (m, _, _, error) -> if m = module_name && unusable ~aliases error = None then Some error else None) tried in
    let counted = List.map (fun e -> (List.length (List.filter (fun x -> type_key x = type_key e) keys), e)) keys in
    match List.sort (fun (n, a) (m, b) -> compare (m, type_key a) (n, type_key b)) counted with
    | (_, best) :: _ -> Some best
    | [] -> None
  in
  (* Why a definition is no host, if it isn't: the one home of the
     fragment rule (a fragment's body is hand OCaml, which gives a result,
     so its uses never propagate) and of the fault-type rule. *)
  let host_refusal module_name (d : definition) =
    if List.mem (module_name, d.definition_name) fragments then Some "a fragment's hand OCaml gives a result"
    else
      match List.find_opt (fun (m, (h : definition), _, _) -> m = module_name && h.definition_name = d.definition_name) tried with
      | None -> Some "it gives no Try"
      | Some (_, _, _, error) when unusable ~aliases error <> None -> unusable ~aliases error
      | Some (_, _, _, error) -> (
        match majority_error_type module_name with
        | Some f when type_key f = type_key error -> None
        | majority ->
          Some
            ("its error type " ^ type_key error ^ " is not the module's fault type "
            ^ (match majority with Some f -> type_key f | None -> "(none)")
            ^ " (the error type most of its Try functions share, a tie to the first by name)"))
  in
  let is_host module_name d = host_refusal module_name d = None in
  (* Every use of every function in the run: (used module, used function),
     with whether it is a propagating use in a host of the same module. *)
  let uses = Hashtbl.create 256 in
  List.iter
    (fun ((m : roc_module), reached) ->
      let definitions = if List.mem m.module_name cut_over then m.definitions else reached in
      List.iter
        (fun (d : definition) ->
          let host = is_host m.module_name d in
          let body = match d.definition_value.shape with Lambda { body; _ } -> body | _ -> d.definition_value in
          let propagating =
            if not host then []
            else
              List.filter_map
                (fun (t : expression) -> match t.shape with Try_or_return { shape = Call _; id; _ } -> Some id | _ -> None)
                (tries_outside_lambdas body)
              @ returned_calls body
          in
          (* Calls' callee nodes, by the call's id. *)
          List.iter
            (fun (e : expression) ->
              let note callee_name ~propagates =
                List.iter
                  (fun ((other : roc_module), _) ->
                    match Module_report.own_name other.module_name callee_name with
                    | Some f ->
                      let where = m.module_name ^ "." ^ d.definition_name in
                      let use =
                        if other.module_name <> m.module_name then Some ("called from another module, in " ^ where)
                        else if not host then Some ("called in " ^ where ^ ", which gives no Try of the module's fault type")
                        else if not propagates then Some ("its result is read, not only passed on, in " ^ where)
                        else None
                      in
                      Hashtbl.add uses (other.module_name, f) use
                    | None -> ())
                  modules
              in
              match e.shape with
              | Call { callee = { shape = Variable n; _ }; _ } -> note n ~propagates:(List.mem e.id propagating)
              | _ -> ())
            (Reachability.subexpressions d.definition_value);
          (* Reads that aren't a call's callee: a function as a value. *)
          let callees =
            List.filter_map (fun (e : expression) -> match e.shape with Call { callee; _ } -> Some callee.id | _ -> None) (Reachability.subexpressions d.definition_value)
          in
          List.iter
            (fun (e : expression) ->
              match e.shape with
              | Variable n when not (List.mem e.id callees) ->
                List.iter
                  (fun ((other : roc_module), _) ->
                    match Module_report.own_name other.module_name n with
                    | Some f -> Hashtbl.add uses (other.module_name, f) (Some ("read as a value, in " ^ m.module_name ^ "." ^ d.definition_name))
                    | None -> ())
                  modules
              | _ -> ())
            (Reachability.subexpressions d.definition_value))
        definitions)
    modules;
  let raising =
    List.filter_map
      (fun (m, (d : definition), ok, _) ->
        let key = m ^ "." ^ d.definition_name in
        let why =
          if List.mem (m, d.definition_name) entries then Some "an entry point, which code outside the run calls"
          else if not (is_host m d) then host_refusal m d
          else
            match Hashtbl.find_all uses (m, d.definition_name) with
            | [] -> Some "nothing in the run calls it"
            | found -> (
              match List.find_map Fun.id (List.rev found) with Some why -> Some why | None -> None)
        in
        match why with
        | None -> Some (key, ok)
        | Some why ->
          decline key why;
          None)
      tried
  in
  (* A module may not hold a tag spelled `Fault` (the exception would hide
     it) or a definition spelled `or_fault` (the helper would). *)
  let raising =
    List.filter
      (fun (key, _) ->
        let m = String.sub key 0 (String.index key '.') in
        let clash =
          List.exists
            (fun ((rm : roc_module), _) ->
              rm.module_name = m
              && List.exists
                   (fun (d : type_declaration) -> match d.definition.shape with Type_tag_union tags -> List.exists (fun t -> t.tag_name = "Fault") tags | _ -> false)
                   rm.type_declarations
              || List.exists (fun (d : definition) -> d.definition_name = "or_fault") rm.definitions)
            modules
        in
        if clash then decline key (m ^ " declares a tag Fault or a definition or_fault, which the raising form's own would hide");
        not clash)
      raising
  in
  let raises key = List.mem_assoc key raising in
  let catching =
    List.filter_map
      (fun (m, (d : definition), ok, _) ->
        let key = m ^ "." ^ d.definition_name in
        if raises key || not (is_host m d) then None
        else
          let calls_a_raising_function =
            List.exists
              (fun (e : expression) ->
                match e.shape with
                | Call { callee = { shape = Variable n; _ }; _ } -> (
                  match own_function m n with Some f -> raises (m ^ "." ^ f) | None -> false)
                | _ -> false)
              (Reachability.subexpressions d.definition_value)
          in
          if calls_a_raising_function then Some (key, ok) else None)
      tried
  in
  let fault_types =
    List.sort_uniq compare
      (List.filter_map
         (fun (key, _) ->
           let m = String.sub key 0 (String.index key '.') in
           Option.map (fun f -> (m, f)) (majority_error_type m))
         raising)
  in
  { fault_types; raising_functions = raising; catching_functions = catching; results_kept = List.rev !declined }

(* The Ok type of a raising function, `Module.function`. *)
let raising_ok_type t key = List.assoc_opt key t.raising_functions

(* Whether a call's name, read in [module_name], names a raising function. *)
let names_raising_function t ~module_name (n : name) =
  match own_function module_name n with Some f -> List.mem_assoc (module_name ^ "." ^ f) t.raising_functions | None -> false

(* Whether a function, `Module.function`, is written in the raising form:
   raising, or catching. *)
let is_raising_form t key = List.mem_assoc key t.raising_functions || List.mem_assoc key t.catching_functions

let is_catching t key = List.mem_assoc key t.catching_functions

(* The Ok type of a function in the raising form, raising or catching. *)
let raising_form_ok_type t key = match List.assoc_opt key t.raising_functions with Some ok -> Some ok | None -> List.assoc_opt key t.catching_functions

(* The fault type of a module that raises, if it does. *)
let fault_type t module_name = List.assoc_opt module_name t.fault_types

