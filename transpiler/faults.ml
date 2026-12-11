(* Pass 4, faults (docs/PLAN.md, "Passes from the hand cleanup"): where the
   Roc threads a failure through Try only to stop the parse, the
   translation raises one exception a module, `Fault`, where the Err is
   made, and catches it only where the result form is still wanted. The
   hand parser's rule (compiler/parser.ml's header): one Fault inside the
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
   - the output check, driver/fault_order.ml, run with the names check on
     every transpile: in the emitted OCaml's typed trees, no construct of
     unspecified order (an application, a tuple, a record and its base, a
     constructor of several arguments, an array) holds two parts that may
     raise Fault, read from the output alone (a `Fault`, a call of a
     function whose body may raise one, a passed function that may). It
     holds every operand shape, interpolation and `return` included, and
     doesn't ask totality.ml. Its fixtures (driver/name_fixtures.ml,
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
  | Type_function _ -> None

(* A definition's Try result: its Ok and error types. *)
let try_result ~aliases (d : definition) =
  match (d.definition_value.shape, Option.map (fun (a : type_expression) -> a.shape) d.annotation) with
  | Lambda _, Some (Type_function { result; _ }) -> try_parts ~aliases result
  | _ -> None

(* The own function a call's name names: `Parser.statement` in Parser is
   `statement`. Roc qualifies a call of its own module's function. *)
let own_function module_name (n : name) = Module_report.own_name module_name n

(* The calls a host returns unchanged, by node id: those in a result
   position (the body; a block's last expression; an if's or a match's
   branches there; a parenthesized one there) and every `return`'s value,
   outside lambdas. translate.ml's `tail` writes the same positions; a
   call this function counts as in a result position that translate.ml
   writes elsewhere is a type error, loud, never silent. *)
let returned_calls (body : expression) =
  let found = ref [] in
  let rec result_position (e : expression) =
    match e.shape with
    | Call { callee = { shape = Variable _; _ }; _ } -> found := e.id :: !found
    | Parenthesized x | Return_expression x -> result_position x
    | If { then_branch; else_branch = Some else_branch; _ } -> result_position then_branch; result_position else_branch
    | Match { branches; _ } -> List.iter (fun (b : branch) -> result_position b.body) branches
    | Block statements -> (
      match List.rev statements with { shape = Expression_statement last; _ } :: _ -> result_position last | _ -> ())
    | _ -> ()
  in
  let rec returns (e : expression) =
    match e.shape with
    | Lambda _ -> ()
    | Return_expression x -> result_position x; returns x
    | Block statements ->
      List.iter
        (fun (s : statement) ->
          (match s.shape with Return x -> result_position x | _ -> ());
          List.iter returns (statement_parts s))
        statements
    | _ -> List.iter returns (parts e)
  in
  result_position body;
  returns body;
  !found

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
  let is_host module_name (d : definition) =
    List.exists (fun (m, (h : definition), _, error) -> m = module_name && h.definition_name = d.definition_name
                  && match majority_error_type m with Some f -> type_key f = type_key error | None -> false) tried
    && not (List.mem (module_name, d.definition_name) fragments)
  in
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
      (fun (m, (d : definition), ok, error) ->
        let key = m ^ "." ^ d.definition_name in
        let why =
          if List.mem (m, d.definition_name) entries then Some "an entry point, which code outside the run calls"
          else if List.mem (m, d.definition_name) fragments then Some "a fragment's hand OCaml gives a result"
          else if unusable ~aliases error <> None then Some (Option.get (unusable ~aliases error))
          else if not (is_host m d) then
            Some
              ("its error type " ^ type_key error ^ " is not the module's fault type "
              ^ (match majority_error_type m with Some f -> type_key f | None -> "(none)")
              ^ " (the error type most of its Try functions share, a tie to the first by name)")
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

