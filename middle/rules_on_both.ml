(* The static rules on the reader's facts and the bindings together. Roc
   oracle: KavaRules' handovers_held and early_calls_held, with
   outer_stretches, holder_of and constants_reached. *)

open Reader_facts

let position (reader : Reader_facts.t) index = (Tokens.get reader.tokens index).position

(* The binding the name the reader met at [index] stands for, if any. *)
let met_binding (reader : Reader_facts.t) (facts : Bindings_facts.t) index = Bindings_facts.name_binding facts.names (position reader index).offset

let handovers_held (reader : Reader_facts.t) (facts : Bindings_facts.t) =
  let constants = Hashtbl.create 16 in
  List.iter (fun index -> match met_binding reader facts index with Some binding -> Hashtbl.replace constants binding () | None -> ()) reader.constants;
  let is_constant (met : use) : bool =
    met.role = Handed && match met_binding reader facts met.index with Some binding -> Hashtbl.mem constants binding | None -> false
  in
  match List.find_opt is_constant reader.uses with
  | None -> Ok ()
  | Some met ->
    Error
      { Refusal.rule = Handovers; position = position reader met.index;
        why =
          Printf.sprintf "`own` hands over a variable it can then poison, and `%s` is a `const`: declare it `own let %s`, or pass it without `own`" met.name
            met.name }

(* The function bodies no other holds, in the order they start (a tie kept
   in the reader's order, as the Roc's stable sort). *)
let outer_stretches (bodies : stretch list) =
  let sorted = List.stable_sort (fun (one : stretch) (other : stretch) -> compare (one.first :> int) (other.first :> int)) bodies in
  let reach = ref 0 in
  let kept =
    List.filter
      (fun (body : stretch) ->
        if (body.first :> int) >= !reach then begin
          reach := (body.past :> int);
          true
        end
        else false)
      sorted
  in
  Array.of_list kept

(* The outer stretch that holds the token [index], found by halving. *)
let holder (outer : stretch array) (index : Tokens.index) =
  let low = ref 0 and high = ref (Array.length outer) in
  while !low < !high do
    let middle = (!low + !high) / 2 in
    if (outer.(middle).first :> int) <= (index :> int) then low := middle + 1 else high := middle
  done;
  if !low = 0 then None
  else
    let stretch = outer.(!low - 1) in
    if (index :> int) < (stretch.past :> int) then Some stretch else None

(* A declared function's node in the graph of calls: the indices of the
   top-level `const` tokens it reads, and the functions it calls. *)
type node = { mutable constants_read : int list; mutable callees : int list }

(* Each node's component (strongly connected), numbered in the order
   Tarjan's walk closes them: a component is closed only after every
   component it reaches, so a fold in that order sees each callee's answer
   first. A loop over a stack of frames, so no call chain deepens the OCaml
   stack. *)
let components (nodes : node array) =
  let count = Array.length nodes in
  let order = Array.make count (-1) and lowest = Array.make count 0 and on_stack = Array.make count false in
  let component = Array.make count (-1) in
  let stack = Stack.create () and next_order = ref 0 and closed = ref 0 in
  let frames = Stack.create () in
  let opened v =
    order.(v) <- !next_order;
    lowest.(v) <- !next_order;
    incr next_order;
    Stack.push v stack;
    on_stack.(v) <- true;
    Stack.push (v, ref nodes.(v).callees) frames
  in
  for root = 0 to count - 1 do
    if order.(root) < 0 then begin
      opened root;
      while not (Stack.is_empty frames) do
        let v, left = Stack.top frames in
        match !left with
        | w :: rest ->
          left := rest;
          if order.(w) < 0 then opened w else if on_stack.(w) then lowest.(v) <- min lowest.(v) order.(w)
        | [] ->
          ignore (Stack.pop frames);
          (match Stack.top_opt frames with Some (u, _) -> lowest.(u) <- min lowest.(u) lowest.(v) | None -> ());
          if lowest.(v) = order.(v) then begin
            let rec popped () =
              let w = Stack.pop stack in
              on_stack.(w) <- false;
              component.(w) <- !closed;
              if w <> v then popped ()
            in
            popped ();
            incr closed
          end
      done
    end
  done;
  (component, !closed)

(* The latest `const` token each node reaches, directly or through its
   callees, or -1 for none: one fold over the components. *)
let latest_reached (nodes : node array) =
  let component, closed = components nodes in
  let members = Array.make closed [] in
  Array.iteri (fun v c -> members.(c) <- v :: members.(c)) component;
  let latest = Array.make closed (-1) in
  for c = 0 to closed - 1 do
    List.iter
      (fun v ->
        List.iter (fun index -> latest.(c) <- max latest.(c) index) nodes.(v).constants_read;
        List.iter (fun w -> if component.(w) <> c then latest.(c) <- max latest.(c) latest.(component.(w))) nodes.(v).callees)
      members.(c)
  done;
  Array.map (fun c -> latest.(c)) component

(* The earliest `const` token after [after] that [start] reaches, if any:
   one walk of the nodes it reaches. *)
let earliest_reached (nodes : node array) start ~after =
  let seen = Array.make (Array.length nodes) false in
  let pending = Stack.create () in
  let earliest = ref None in
  seen.(start) <- true;
  Stack.push start pending;
  while not (Stack.is_empty pending) do
    let v = Stack.pop pending in
    List.iter (fun index -> if index > after then match !earliest with Some kept when kept <= index -> () | _ -> earliest := Some index) nodes.(v).constants_read;
    List.iter (fun w -> if not seen.(w) then begin seen.(w) <- true; Stack.push w pending end) nodes.(v).callees
  done;
  !earliest

let early_calls_held (reader : Reader_facts.t) (facts : Bindings_facts.t) =
  let is_top_level (met : use) : bool =
    match met_binding reader facts met.index with
    | Some binding -> Bindings_facts.variable_scope facts.variables binding = Some Program_scope
    | None -> false
  in
  let outer = outer_stretches reader.bodies in
  (* Each top-level declared function, by its body's first token, and each
     one's node, by its name: two of one name are one node, as the Roc's
     graph is keyed by name. *)
  let top_names = Hashtbl.create 16 and node_numbers = Hashtbl.create 16 in
  List.iter
    (fun (declared : declared_function) ->
      match holder outer declared.body.first with
      | Some stretch when stretch.first = declared.body.first ->
        Hashtbl.replace top_names (declared.body.first :> int) declared.name;
        if not (Hashtbl.mem node_numbers declared.name) then Hashtbl.add node_numbers declared.name (Hashtbl.length node_numbers)
      | _ -> ())
    reader.declared_functions;
  let constant_tokens = Hashtbl.create 16 in
  List.iter (fun (index : Tokens.index) -> Hashtbl.replace constant_tokens (index :> int) ()) reader.constants;
  (* One pass over the uses: each top-level function's reads of the
     program's own variables, by name; the program's own `const`s, the last
     of a name kept; and the top-level reads of a function's name. *)
  let reads = Hashtbl.create 16 and constants = Hashtbl.create 16 and called = ref [] in
  List.iter
    (fun (met : use) ->
      match holder outer met.index with
      | Some stretch -> (
        match Hashtbl.find_opt top_names (stretch.first :> int) with
        | Some name when (met.role = Read || met.role = Shorthand) && is_top_level met -> Hashtbl.add reads name met.name
        | Some _ | None -> ())
      | None ->
        if met.role = Bound && Hashtbl.mem constant_tokens (met.index :> int) && is_top_level met then Hashtbl.replace constants met.name met;
        if met.role = Read && Hashtbl.mem node_numbers met.name && is_top_level met then called := met :: !called)
    reader.uses;
  let nodes = Array.init (Hashtbl.length node_numbers) (fun _ -> { constants_read = []; callees = [] }) in
  Hashtbl.iter
    (fun name v ->
      List.iter
        (fun read ->
          (match Hashtbl.find_opt constants read with Some (constant : use) -> nodes.(v).constants_read <- (constant.index :> int) :: nodes.(v).constants_read | None -> ());
          match Hashtbl.find_opt node_numbers read with Some w when read <> name -> nodes.(v).callees <- w :: nodes.(v).callees | Some _ | None -> ())
        (Hashtbl.find_all reads name))
    node_numbers;
  let latest = latest_reached nodes in
  (* The first call whose function reaches a `const` declared after it. By
     the adversary's proof (the U4/U5 design's M1), the Roc's memo, which
     can miss a cycle's constants, refuses this same call at this same
     `const`. *)
  let refusing = List.find_opt (fun (met : use) -> latest.(Hashtbl.find node_numbers met.name) > (met.index :> int)) (List.rev !called) in
  match refusing with
  | None -> Ok ()
  | Some met -> (
    let after = (met.index :> int) in
    match earliest_reached nodes (Hashtbl.find node_numbers met.name) ~after with
    | None -> invalid_arg "Rules_on_both.early_calls_held: a function reaching a later `const` reaches none"
    | Some index ->
      let constant = List.find (fun (c : use) -> (c.index :> int) = index) (Hashtbl.fold (fun _ c listed -> c :: listed) constants []) in
      Error
        { Refusal.rule = Early_calls; position = position reader met.index;
          why =
            Printf.sprintf "`%s` reads `%s`, which is declared at line %d; JavaScript throws if it's read before then: move the declaration above this call" met.name
              constant.name (position reader constant.index).line })
