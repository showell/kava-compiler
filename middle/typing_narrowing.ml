(* Narrowing a union by its tag: typing_narrowing.mli says what it is. *)

module State = Typing_state
module B = State.Bindings

type facts = string list B.t

type proof = { when_true : facts; when_false : facts }

let nothing = { when_true = B.empty; when_false = B.empty }

(* A name's union, as typing proved it. *)
let held_union (state : State.t) binding : Kava_types.union option =
  match State.variable_binding state binding with
  | Typed (Union union) | Local (Declared (Union union)) | Local (Plain (Union union)) -> Some union
  | _ -> None

let tags_now (state : State.t) binding (union : Kava_types.union) =
  match B.find_opt binding state.narrowed with Some tags -> tags | None -> Kava_types.tags union

let is_narrowable (state : State.t) binding : bool = not (Hashtbl.mem state.closure_written binding)

let refined (facts : facts) (extra : facts) : facts =
  B.union (fun _ held more -> Some (List.filter (fun tag -> List.mem tag more) held)) facts extra

let joined (one : facts) (other : facts) : facts =
  B.merge
    (fun _ a b -> match (a, b) with Some a, Some b -> Some (List.sort_uniq String.compare (Long_lists.append a b)) | _ -> None)
    one other

let killed (facts : facts) binding : facts = B.remove binding facts

let rec proved (state : State.t) (test : Ast.expression) : proof =
  match test with
  | Binary { operator = (Strict_equal | Strict_not_equal) as operator; left; right; _ } -> (
    let compared =
      match (left, right) with
      | Member { receiver = Name (_, Local { binding; _ }, _); key = "tag"; _ }, Text tag
      | Text tag, Member { receiver = Name (_, Local { binding; _ }, _); key = "tag"; _ } ->
        Some (binding, tag)
      | _ -> None
    in
    match compared with
    | Some (binding, tag) when is_narrowable state binding -> (
      match held_union state binding with
      | Some union ->
        let now = tags_now state binding union in
        let equal = B.singleton binding (List.filter (String.equal tag) now) in
        let other = B.singleton binding (List.filter (fun each -> not (String.equal tag each)) now) in
        if operator = Strict_equal then { when_true = equal; when_false = other } else { when_true = other; when_false = equal }
      | None -> nothing)
    | _ -> nothing)
  | Unary { operator = Not; operand; _ } ->
    let inner = proved state operand in
    { when_true = inner.when_false; when_false = inner.when_true }
  | Logical (((And | Or) as operator), _, _) ->
    (* A left-deep chain of one operator, walked by a loop, never by the
       stack: its operands from the first, each proof folded in. *)
    let rec operands (code : Ast.expression) rights =
      match code with Logical (each, inner, right) when each = operator -> operands inner (right :: rights) | first -> (first, rights)
    in
    let first, rights = operands test [] in
    List.fold_left
      (fun (sofar : proof) right ->
        match operator with
        | And ->
          let second = under state sofar.when_true (fun () -> proved state right) in
          { when_true = refined sofar.when_true second.when_true; when_false = joined sofar.when_false (refined sofar.when_true second.when_false) }
        | _ ->
          let second = under state sofar.when_false (fun () -> proved state right) in
          { when_true = joined sofar.when_true (refined sofar.when_false second.when_true); when_false = refined sofar.when_false second.when_false })
      (proved state first) rights
  | _ -> nothing

(* [f] run with the current facts refined by [facts], then put back. *)
and under (state : State.t) (facts : facts) f =
  let before = state.narrowed in
  state.narrowed <- refined before facts;
  let answer = f () in
  state.narrowed <- before;
  answer

(* The names a list of statements assigns or declares, nested functions'
   writes included: a loop's facts from before it die at its head when its
   test, update or body gives a name a value anywhere. *)
let assigned (statements : Ast.statement list) : Binding.t list =
  let found = ref [] in
  let leaf (target : Ast.target) = match target with To_name (_, Local { binding; _ }, _) -> found := binding :: !found | _ -> () in
  Tree_nodes.iter
    (fun node ->
      match node with
      | An_expression (Assign { target; _ }) | An_expression (Update { target; _ }) -> leaf target
      | A_pattern (Leaf target) -> leaf target
      | _ -> ())
    statements;
  !found

let assigned_in_expression (code : Ast.expression) = assigned [ Expression code ]

(* What a test proves, less every name the test itself gives a value: a
   write inside it (`t && touch(u = v)`) may come after the read it
   proves something about. *)
let proves (state : State.t) (test : Ast.expression) : proof =
  if not state.has_unions then nothing
  else
  let proof = proved state test in
  let written = assigned [ Expression test ] in
  let less facts = List.fold_left killed facts written in
  { when_true = less proof.when_true; when_false = less proof.when_false }


(* The names some function assigns without declaring them, itself or in a
   function inside it: never narrowed, since a call could change one
   between a test and a read. For every function G, what G's nodes (its
   inner functions' included) assign less what they declare. *)
let closure_written (program : Ast.statement list) : (Binding.t, unit) Hashtbl.t =
  let found = Hashtbl.create 8 in
  let one ~base ~locals (statements : Ast.statement list) =
    let declared = Hashtbl.create 16 in
    let declare base count = for index = 0 to count - 1 do Hashtbl.replace declared (Binding.nth base index) () done in
    let scope (scoped : Ast.scope option) = match scoped with Some { names; base } -> declare base (List.length names) | None -> () in
    declare base (List.length locals);
    let writes = ref [] in
    let leaf (target : Ast.target) = match target with To_name (_, Local { binding; _ }, _) -> writes := binding :: !writes | _ -> () in
    Tree_nodes.iter
      (fun node ->
        match node with
        | An_expression (Function shape) -> declare shape.base (List.length shape.locals)
        | A_statement (Function_declaration { definition = shape; _ }) -> declare shape.base (List.length shape.locals)
        | A_statement (Block_statement block) -> scope block.scope
        | A_statement (For loop) -> declare loop.base (List.length loop.names)
        | A_statement (For_of loop) -> declare loop.base (List.length loop.names)
        | A_statement (Switch switched) -> scope switched.scope
        | A_statement (Try { handler = Some { bound = Some (_, bound_scope); _ }; _ }) -> scope (Some bound_scope)
        | An_expression (Assign { target; _ }) | An_expression (Update { target; _ }) -> leaf target
        | A_pattern (Leaf target) -> leaf target
        | _ -> ())
      statements;
    List.iter (fun binding -> if not (Hashtbl.mem declared binding) then Hashtbl.replace found binding ()) !writes
  in
  Tree_nodes.iter
    (fun node ->
      match node with
      | An_expression (Function definition) -> one ~base:definition.base ~locals:definition.locals definition.statements
      | A_statement (Function_declaration { definition; _ }) -> one ~base:definition.base ~locals:definition.locals definition.statements
      | _ -> ())
    program;
  found
