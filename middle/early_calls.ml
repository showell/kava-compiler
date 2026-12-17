(* The early calls rule. Roc oracle: KavaRules.early_calls_held, made
   sound (early_calls.mli says how). *)

type position = Lexer.source_position

(* Where code is: a top-level step's own code, or a function's body. *)
type region = Step of int | Body of Ast.function_number

(* What code does that the rule reads: a name read (or written), a call of
   a function written in place, a call by a name, and a call of anything
   else. *)
type event =
  | Read_met of { binding : Binding.t; name : string; position : position }
  | Function_called of { number : Ast.function_number; position : position }
  | Name_called of { binding : Binding.t; name : string; position : position }
  | Unknown_called of position

(* A top-level binding a step declares: the step, its name's place and
   its name. *)
type declared = { step : int; position : position; name : string }

(* What one reached function found: the earliest declaration at the step
   or after it, and the function that reads it. *)
type found = { declaration : declared; reader : Ast.function_number }

let event_offset (met : event) =
  match met with
  | Read_met { position; _ } | Function_called { position; _ } | Name_called { position; _ } | Unknown_called position -> position.offset

(* A global whose members, and a global function, that run no function of
   the program. *)
let is_inert (callee : Ast.expression) : bool =
  match callee with
  | Name (_, (Global _ | Undeclared), _) -> true
  | Member { receiver = Name (("console" | "Math"), (Global _ | Undeclared), _); _ } -> true
  | _ -> false

let read_why (named : declared) name =
  Printf.sprintf "`%s` is read here, but it is declared at line %d; JavaScript throws if it's read before then: move the declaration above this read" name
    named.position.line

let call_why said (named : declared) =
  Printf.sprintf "%s reads `%s`, which is declared at line %d; JavaScript throws if it's read before then: move the declaration above this call" said named.name
    named.position.line

let early_calls_held (resolved : Resolve.resolved_program) =
  let events : (region, event list ref) Hashtbl.t = Hashtbl.create 64 in
  let met region event = match Hashtbl.find_opt events region with Some listed -> listed := event :: !listed | None -> Hashtbl.add events region (ref [ event ]) in
  let function_bindings : (Binding.t, Ast.function_number) Hashtbl.t = Hashtbl.create 16 in
  let top_bindings : (Binding.t, declared) Hashtbl.t = Hashtbl.create 16 in
  (* The step from which each function's value may exist, and its name in
     a refusal. *)
  let existing : (Ast.function_number, int) Hashtbl.t = Hashtbl.create 64 in
  let names : (Ast.function_number, string) Hashtbl.t = Hashtbl.create 64 in
  (* Each use of a function's value, by the step from which it may run;
     each name read as a value, the same. *)
  let used_values = ref [] and named_values = ref [] in
  let existence region = match region with Step step -> step | Body number -> Hashtbl.find existing number in
  let tasks = Stack.create () in
  let next listed = List.iter (fun task -> Stack.push task tasks) (List.rev listed) in
  let value region e = `Expression (region, e) in
  let statement region s = `Statement (region, s) in
  let elements region (listed : Ast.element list) = Long_lists.map (fun (element : Ast.element) -> match element with Single e | Spread (e, _) -> value region e) listed in
  (* A pattern that declares its names (a declarator's, a parameter's, a
     loop's, a catch's), or one that writes them. *)
  let rec pattern_tasks region ~is_written (bound : Ast.pattern) =
    match bound with
    | Leaf (To_name (name, Local { binding; _ }, position)) -> if is_written then met region (Read_met { binding; name; position }); []
    | Leaf (To_name _) -> []
    | Leaf (To_member (receiver, _)) -> [ value region receiver ]
    | Leaf (To_index { receiver; key; _ }) -> [ value region receiver; value region key ]
    | Array_pattern (items, rest) ->
      Long_lists.append
        (Long_lists.concat_map (fun (item : Ast.array_item) -> match item with Hole -> [] | Item inner -> defaulted_tasks region ~is_written inner) items)
        (match rest with Some inner -> pattern_tasks region ~is_written inner | None -> [])
    | Object_pattern (properties, rest) ->
      Long_lists.append
        (Long_lists.concat_map (fun (property : Ast.property_pattern) -> defaulted_tasks region ~is_written property.value) properties)
        (match rest with Some inner -> pattern_tasks region ~is_written inner | None -> [])
  and defaulted_tasks region ~is_written (item : Ast.defaulted_pattern) =
    Long_lists.append (pattern_tasks region ~is_written item.pattern) (match item.default with Some d -> [ value region d ] | None -> [])
  in
  (* A function made in [region]: its value exists from [from], and its
     body is a region of its own. *)
  let made ~from (definition : _ Ast.function_shape) display =
    let number = definition.number in
    Hashtbl.replace existing number from;
    let said =
      match display with
      | Some written -> "`" ^ written ^ "`"
      | None -> Printf.sprintf "the function at line %d" definition.position.line
    in
    Hashtbl.replace names number said;
    let body = Body number in
    let parameters =
      match definition.parameters.binding with
      | Plain -> []
      | Patterned { items; rest } ->
        Long_lists.append (Long_lists.concat_map (defaulted_tasks body ~is_written:false) items)
          (match rest with Some inner -> pattern_tasks body ~is_written:false inner | None -> [])
    in
    next (Long_lists.append parameters (Long_lists.map (statement body) definition.statements));
    number
  in
  let made_here region (definition : Ast.function_definition) = made ~from:(existence region) definition definition.name in
  let called region (callee : Ast.expression) position =
    match callee with
    | Function definition -> met region (Function_called { number = made_here region definition; position = definition.position })
    | Name (name, Local { binding; _ }, at) ->
      met region (Read_met { binding; name; position = at });
      met region (Name_called { binding; name; position = at })
    | _ when is_inert callee -> ()
    | _ -> met region (Unknown_called position); next [ value region callee ]
  in
  let expression region (e : Ast.expression) =
    match e with
    | Number _ | Text _ | Boolean _ | Null | Undefined | Name (_, (Unresolved | Global _ | Undeclared), _) -> ()
    | Name (name, Local { binding; _ }, position) ->
      met region (Read_met { binding; name; position });
      named_values := (binding, existence region) :: !named_values
    | Template (_, parts, _) -> next (Long_lists.map (value region) parts)
    | Array_lit (items, _) -> next (elements region items)
    | Object_lit (parts, _) ->
      next (Long_lists.map (fun (part : Ast.object_part) -> match part with Field { value = v; _ } -> value region v | Object_spread (source, _) -> value region source) parts)
    | Unary { operator = Type_of; operand = Name (name, Local { binding; _ }, position); _ } -> met region (Read_met { binding; name; position })
    | Unary { operand; _ } | Chain operand -> next [ value region operand ]
    | Binary { left; right; _ } | Logical (_, left, right) | Instance_of (left, right, _, _) -> next [ value region left; value region right ]
    | Conditional (test, yes, no) -> next [ value region test; value region yes; value region no ]
    | Assign { target; value = given; _ } -> next (value region given :: pattern_tasks region ~is_written:true (Leaf target))
    | Update { target; _ } -> next (pattern_tasks region ~is_written:true (Leaf target))
    | Member { receiver; _ } | Optional_member { receiver; _ } -> next [ value region receiver ]
    | Index { receiver; key; _ } | Optional_index { receiver; key; _ } -> next [ value region receiver; value region key ]
    | Call { callee; arguments; position; _ } | Optional_call { callee; arguments; position; _ } | New (callee, arguments, position) ->
      called region callee position;
      next (elements region arguments)
    | Function definition -> used_values := (made_here region definition, existence region) :: !used_values
    | Destructure (bound, given, _) -> next (value region given :: pattern_tasks region ~is_written:true bound)
    | Instance (_, table) -> next [ value region table ]
  in
  (* A declarator: a `const` (or a function's own name) given a function
     written in place binds that function; anything else is a value. *)
  let declarator region (kind : Ast.binding) (d : Ast.declarator) =
    match (d.pattern, d.init, kind) with
    | Leaf (To_name (name, Local { binding; _ }, _)), Some (Function definition), (Const | Self_name) ->
      let display = match definition.name with Some written -> Some written | None -> Some name in
      Hashtbl.replace function_bindings binding (made ~from:(existence region) definition display)
    | _ -> next (Long_lists.append (match d.init with Some given -> [ value region given ] | None -> []) (pattern_tasks region ~is_written:false d.pattern))
  in
  let declared_function ~from (declared : Ast.function_declaration) =
    let number = made ~from declared.definition (Some declared.definition.name) in
    match declared.slot with Local { binding; _ } -> Hashtbl.replace function_bindings binding number | Unresolved | Global _ | Undeclared -> ()
  in
  let block_tasks region (b : Ast.block) = Long_lists.map (statement region) b.statements in
  let statement_walked region (s : Ast.statement) =
    match s with
    | Expression e | Return e | Throw (e, _) -> next [ value region e ]
    | Declare (kind, declarators) -> List.iter (declarator region kind) declarators
    | Function_declaration declared -> declared_function ~from:(existence region) declared
    | If (test, yes, no) -> next [ value region test; statement region yes; statement region no ]
    | While loop -> next [ value region loop.test; statement region loop.body ]
    | For loop ->
      let optional = function Some e -> [ value region e ] | None -> [] in
      next (statement region loop.init :: Long_lists.append (optional loop.test) (Long_lists.append (optional loop.update) [ statement region loop.body ]))
    | For_of loop -> next (value region loop.iterable :: Long_lists.append (pattern_tasks region ~is_written:false loop.pattern) [ statement region loop.body ])
    | Block_statement b -> next (block_tasks region b)
    | Try t ->
      let handler =
        match t.handler with
        | Some clause -> Long_lists.append (match clause.bound with Some (bound, _) -> pattern_tasks region ~is_written:false bound | None -> []) (block_tasks region clause.body)
        | None -> []
      in
      next (Long_lists.append (block_tasks region t.block) (Long_lists.append handler (match t.finalizer with Some b -> block_tasks region b | None -> [])))
    | Switch s ->
      next
        (value region s.discriminant
        :: Long_lists.concat_map (fun (c : Ast.case) -> Long_lists.append (match c.test with Some test -> [ value region test ] | None -> []) (Long_lists.map (statement region) c.statements)) s.cases)
    | Labelled (_, inner) -> next [ statement region inner ]
    | Break _ | Continue _ | Empty -> ()
  in
  let drain () =
    while not (Stack.is_empty tasks) do
      match Stack.pop tasks with `Expression (region, e) -> expression region e | `Statement (region, s) -> statement_walked region s
    done
  in
  (* The top-level steps, in order: each declarator a step of its own, its
     names the program's bindings it declares; a declared function is
     hoisted, its value there from the first step. *)
  let steps = ref 0 in
  List.iter
    (fun (s : Ast.statement) ->
      match s with
      | Declare (kind, declarators) ->
        List.iter
          (fun (d : Ast.declarator) ->
            let step = !steps in
            let rec names_declared (bound : Ast.pattern) =
              match bound with
              | Leaf (To_name (name, Local { binding; _ }, position)) -> Hashtbl.replace top_bindings binding { step; position; name }
              | Leaf _ -> ()
              | Array_pattern (items, rest) ->
                List.iter (fun (item : Ast.array_item) -> match item with Item inner -> names_declared inner.pattern | Hole -> ()) items;
                Option.iter names_declared rest
              | Object_pattern (properties, rest) ->
                List.iter (fun (property : Ast.property_pattern) -> names_declared property.value.pattern) properties;
                Option.iter names_declared rest
            in
            names_declared d.pattern;
            declarator (Step step) kind d;
            drain ();
            incr steps)
          declarators
      | Function_declaration declared ->
        declared_function ~from:0 declared;
        drain ();
        incr steps
      | other ->
        next [ statement (Step !steps) other ];
        drain ();
        incr steps)
    resolved.tree.statements;
  (* Each function region's direct callees, reads, and whether it calls
     something unknown itself; then whether it may, through its callees
     (each caller of such a function may too: one walk back). *)
  let region_events region = match Hashtbl.find_opt events region with Some listed -> List.rev !listed | None -> [] in
  let callees number =
    List.filter_map
      (fun (event : event) ->
        match event with
        | Function_called { number; _ } -> Some number
        | Name_called { binding; _ } -> Hashtbl.find_opt function_bindings binding
        | Read_met _ | Unknown_called _ -> None)
      (region_events (Body number))
  in
  let is_unknown_call (event : event) : bool =
    match event with
    | Unknown_called _ -> true
    | Name_called { binding; _ } -> not (Hashtbl.mem function_bindings binding)
    | Read_met _ | Function_called _ -> false
  in
  let callers = Hashtbl.create 64 and reaches_unknown = Hashtbl.create 16 in
  let pending = Stack.create () in
  Hashtbl.iter
    (fun number _ ->
      List.iter (fun callee -> Hashtbl.add callers callee number) (callees number);
      if List.exists is_unknown_call (region_events (Body number)) then begin
        Hashtbl.replace reaches_unknown number ();
        Stack.push number pending
      end)
    existing;
  while not (Stack.is_empty pending) do
    let number = Stack.pop pending in
    List.iter
      (fun caller -> if not (Hashtbl.mem reaches_unknown caller) then begin Hashtbl.replace reaches_unknown caller (); Stack.push caller pending end)
      (Hashtbl.find_all callers number)
  done;
  (* Each function a call of the unknown may run, by the step from which
     it may: its value exists, and a use of it may have run. *)
  let first_use = Hashtbl.create 16 in
  let used number from = match Hashtbl.find_opt first_use number with Some kept when kept <= from -> () | _ -> Hashtbl.replace first_use number from in
  List.iter (fun (number, from) -> used number from) !used_values;
  List.iter (fun (binding, from) -> match Hashtbl.find_opt function_bindings binding with Some number -> used number from | None -> ()) !named_values;
  let reachable =
    Array.of_list
      (List.stable_sort compare (Hashtbl.fold (fun number from listed -> (max from (Hashtbl.find existing number), number) :: listed) first_use []))
  in
  (* The steps in order, each function walked once in all: a function
     walked before, at an earlier step, found nothing declared at that
     step or after, so nothing at a later one. *)
  let visited = Hashtbl.create 64 and pooled = ref 0 in
  let refusal = ref None and step = ref 0 in
  while !refusal = None && !step < !steps do
    let here = !step in
    let later binding = match Hashtbl.find_opt top_bindings binding with Some named when named.step >= here -> Some named | _ -> None in
    (* The earliest declaration at this step or after that the functions
       [starts] may read, and one function that reads it. *)
    let reached starts ~is_unknown =
      let earliest = ref None and walk = Stack.create () and is_open = ref is_unknown in
      let touch number =
        if Hashtbl.mem reaches_unknown number then is_open := true;
        if not (Hashtbl.mem visited number) then begin Hashtbl.replace visited number (); Stack.push number walk end
      in
      List.iter touch starts;
      let rec run () =
        while not (Stack.is_empty walk) do
          let number = Stack.pop walk in
          List.iter
            (fun (event : event) ->
              match event with
              | Read_met { binding; _ } -> (
                match later binding with
                | Some named -> (
                  match !earliest with Some kept when kept.declaration.position.offset <= named.position.offset -> () | _ -> earliest := Some { declaration = named; reader = number })
                | None -> ())
              | Function_called { number = callee; _ } -> touch callee
              | Name_called { binding; _ } -> Option.iter touch (Hashtbl.find_opt function_bindings binding)
              | Unknown_called _ -> ())
            (region_events (Body number))
        done;
        if !is_open && !pooled < Array.length reachable && fst reachable.(!pooled) <= here then begin
          while !pooled < Array.length reachable && fst reachable.(!pooled) <= here do
            touch (snd reachable.(!pooled));
            incr pooled
          done;
          run ()
        end
      in
      run ();
      !earliest
    in
    let refuse position why = refusal := Some ({ Refusal.rule = Early_calls; position; why } : Refusal.t) in
    let in_order = List.stable_sort (fun one other -> compare (event_offset one) (event_offset other)) (region_events (Step here)) in
    List.iter
      (fun (event : event) ->
        if !refusal = None then
          match event with
          | Read_met { binding; name; position } -> Option.iter (fun named -> refuse position (read_why named name)) (later binding)
          | Function_called { number; position } -> Option.iter (fun found -> refuse position (call_why "this function" found.declaration)) (reached [ number ] ~is_unknown:false)
          | Name_called { binding; name; position } -> (
            match Hashtbl.find_opt function_bindings binding with
            | Some number -> Option.iter (fun found -> refuse position (call_why ("`" ^ name ^ "`") found.declaration)) (reached [ number ] ~is_unknown:false)
            | None ->
              Option.iter
                (fun found -> refuse position (call_why ("this call may run " ^ Hashtbl.find names found.reader ^ ", which") found.declaration))
                (reached [] ~is_unknown:true))
          | Unknown_called position ->
            Option.iter
              (fun found -> refuse position (call_why ("this call may run " ^ Hashtbl.find names found.reader ^ ", which") found.declaration))
              (reached [] ~is_unknown:true))
      in_order;
    incr step
  done;
  match !refusal with Some refused -> Error refused | None -> Ok ()


(* The case rule (Steve, 12-17): a `let` or `const` declared in a switch's
   case is that case's own. JavaScript scopes it to the whole switch, so
   another case may name it, but a case the dispatch enters past the
   declaration reads it before it has run, and JavaScript throws there;
   kava has no not-yet-declared state, so the read would see 0. So a read
   or a write of one case's declaration from another case (its test, its
   statements, a function written there) is refused, naming the line that
   declares it. A declaration in a block of its own case's is that block's
   already, and a read in its own case is after it in that case, or, in a
   typed program, the early read typing refuses (Typing_reads.name_read's
   read-before-declaration refusal); an untyped program's early read in
   its own case is not refused here. *)
let case_declarations_held (resolved : Resolve.resolved_program) : (unit, Refusal.t) result =
  let refusal = ref None in
  let refuse (position : position) why =
    match !refusal with
    | Some (kept : Refusal.t) when kept.position.offset <= position.offset -> ()
    | _ -> refusal := Some ({ Refusal.rule = Early_calls; position; why } : Refusal.t)
  in
  let switch_held (cases : Ast.case list) =
    (* Each case's declared bindings, by Binding.to_int: its case's index,
       and where it is declared. *)
    let owners = Hashtbl.create 8 in
    List.iteri
      (fun index (case : Ast.case) ->
        let label = match case.test with Some test -> "case " ^ Expression_text.spelling test ^ ":" | None -> "default:" in
        let rec declared (bound : Ast.pattern) =
          match bound with
          | Leaf (To_name (_, Local { binding; _ }, position)) -> Hashtbl.replace owners (Binding.to_int binding) (index, position, label)
          | Leaf _ -> ()
          | Array_pattern (items, rest) ->
            List.iter (fun (item : Ast.array_item) -> match item with Item inner -> declared inner.pattern | Hole -> ()) items;
            Option.iter declared rest
          | Object_pattern (properties, rest) ->
            List.iter (fun (property : Ast.property_pattern) -> declared property.value.pattern) properties;
            Option.iter declared rest
        in
        List.iter
          (fun (s : Ast.statement) -> match s with Declare (_, declarators) -> List.iter (fun (d : Ast.declarator) -> declared d.pattern) declarators | _ -> ())
          case.statements)
      cases;
    if Hashtbl.length owners > 0 then
      List.iteri
        (fun index (case : Ast.case) ->
          let named name binding (position : position) ~verb =
            match Hashtbl.find_opt owners (Binding.to_int binding) with
            | Some (owner, (declared_at : position), label) when owner <> index ->
              refuse position
                (Printf.sprintf
                   "`%s` is %s here, but it is declared in another case of this switch, `%s` (line %d): each case's declarations are its own (JavaScript throws when a case uses one its own case hasn't run): declare `%s` above the switch"
                   name verb label declared_at.line name)
            | _ -> ()
          in
          let parts = match case.test with Some test -> Ast.Expression test :: case.statements | None -> case.statements in
          Tree_nodes.iter
            (fun (node : Tree_nodes.node) ->
              match node with
              | An_expression (Name (name, Local { binding; _ }, position)) -> named name binding position ~verb:"read"
              | An_expression (Assign { target = To_name (name, Local { binding; _ }, position); _ })
              | An_expression (Update { target = To_name (name, Local { binding; _ }, position); _ }) ->
                named name binding position ~verb:"written"
              | _ -> ())
            parts)
        cases
  in
  Tree_nodes.iter (fun (node : Tree_nodes.node) -> match node with A_statement (Switch { cases; _ }) -> switch_held cases | _ -> ()) resolved.tree.statements;
  match !refusal with Some refused -> Error refused | None -> Ok ()
