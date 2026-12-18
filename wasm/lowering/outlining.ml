let most_crossing = 32

let deepest = 3

type t = {
  functions : (Lower.lowered * string) list;
  added : (Lower.lowered * string) list;
  lines : string list;
}

let structure (body : Wasm_instr.t array) =
  let n = Array.length body in
  let ends = Array.make n (-1) and elses = Array.make n (-1) in
  let stack = ref [] in
  Array.iteri
    (fun i (instruction : Wasm_instr.t) ->
      match instruction with
      | Block _ | Loop _ | If _ -> stack := i :: !stack
      | Else -> (match !stack with o :: _ -> elses.(o) <- i | [] -> invalid_arg "Outlining: an else outside an if")
      | End -> (match !stack with o :: rest -> ends.(o) <- i; stack := rest | [] -> invalid_arg "Outlining: an end with no block")
      | _ -> ())
    body;
  if !stack <> [] then invalid_arg "Outlining: a block left open";
  (ends, elses)

let referenced_local (instruction : Wasm_instr.t) =
  match instruction with
  | Local_get x | Local_set x | Local_tee x -> Some (x :> int)
  | _ -> None

let writes_local (instruction : Wasm_instr.t) : bool =
  match instruction with Local_set _ | Local_tee _ -> true | _ -> false

let has_loop (body : Wasm_instr.t array) ~first ~last : bool =
  let found = ref false in
  for k = first to last do match body.(k) with Loop _ -> found := true | _ -> () done;
  !found

let leaving (body : Wasm_instr.t array) ~first ~last =
  let why = ref None and depth = ref 1 in
  for k = first + 1 to last - 1 do
    let escapes n = n >= !depth in
    (match body.(k) with
     | Block _ | Loop _ | If _ -> incr depth
     | End -> decr depth
     | Return -> if !why = None then why := Some "a return in it"
     | Br n | Br_if n -> if escapes n && !why = None then why := Some "a branch leaves it"
     | Br_table (targets, default) ->
         if (escapes default || Array.exists escapes targets) && !why = None then why := Some "a branch leaves it"
     | _ -> ())
  done;
  !why

let arms ends elses (body : Wasm_instr.t array) ~first ~last =
  let arm_first = Array.make (last - first + 1) first and arm_last = Array.make (last - first + 1) last in
  let stack = ref [ (first, first, last) ] in
  for k = first + 1 to last do
    (match !stack with
     | (_, a, b) :: _ -> arm_first.(k - first) <- a; arm_last.(k - first) <- b
     | [] -> ());
    match body.(k) with
    | Block _ | Loop _ -> stack := (k, k, ends.(k)) :: !stack
    | If _ -> stack := (k, k, if elses.(k) >= 0 then elses.(k) else ends.(k)) :: !stack
    | Else -> (match !stack with (opener, _, _) :: rest -> stack := (opener, k, ends.(opener)) :: rest | [] -> ())
    | End -> (match !stack with _ :: rest -> stack := rest | [] -> ())
    | _ -> ()
  done;
  (arm_first, arm_last)

type crossing = { parameters : int list; results : int list; own : int list }

let references (body : Wasm_instr.t array) ~count =
  let counts = Array.make count 0 in
  Array.iter (fun i -> match referenced_local i with Some x -> counts.(x) <- counts.(x) + 1 | None -> ()) body;
  counts

let crossing ends elses counts (body : Wasm_instr.t array) ~first ~last =
  let arm_first, arm_last = arms ends elses body ~first ~last in
  let first_seen = Hashtbl.create 16 and written = Hashtbl.create 16 and loose = Hashtbl.create 16 in
  let inside = Hashtbl.create 16 in
  for k = first to last do
    match referenced_local body.(k) with
    | None -> ()
    | Some x -> (
        Hashtbl.replace inside x (1 + Option.value ~default:0 (Hashtbl.find_opt inside x));
        if writes_local body.(k) then Hashtbl.replace written x ();
        match Hashtbl.find_opt first_seen x with
        | None -> Hashtbl.replace first_seen x k
        | Some p ->
            if (not (writes_local body.(k))) && (k < arm_first.(p - first) || k > arm_last.(p - first)) then Hashtbl.replace loose x ())
  done;
  let is_referenced_outside x : bool = counts.(x) > Hashtbl.find inside x in
  let is_fresh x : bool = writes_local body.(Hashtbl.find first_seen x) && not (Hashtbl.mem loose x) in
  let locals = List.sort compare (Hashtbl.fold (fun x _ xs -> x :: xs) first_seen []) in
  let own, parameters = List.partition (fun x -> is_fresh x && not (is_referenced_outside x)) locals in
  { parameters; results = List.filter (Hashtbl.mem written) parameters; own }

type func = { lowered : Lower.lowered; name : string; root : string }

let local_types (l : Lower.lowered) = Array.of_list (Long_lists.append l.parameters l.locals)

let regions (f : func) ends elses counts ~first ~last =
  let body = f.lowered.body in
  let found = ref [] and lines = ref [] in
  let rec search first last =
    let k = ref first in
    while !k <= last do
      let i = !k in
      (match body.(i) with
       | (Block Empty | Loop Empty) when has_loop body ~first:i ~last:ends.(i) -> (
           let j = ends.(i) in
           let refused why = lines := Printf.sprintf "%s: the block at %d refused: %s" f.name i why :: !lines; search (i + 1) (j - 1) in
           match leaving body ~first:i ~last:j with
           | Some why -> refused why
           | None ->
               let c = crossing ends elses counts body ~first:i ~last:j in
               if List.length c.parameters > most_crossing then refused (Printf.sprintf "%d parameters, past %d" (List.length c.parameters) most_crossing)
               else found := (i, j, c) :: !found)
       | Block _ | Loop _ | If _ when ends.(i) > i -> search (i + 1) (ends.(i) - 1)
       | _ -> ());
      k := (match body.(i) with Block _ | Loop _ | If _ -> ends.(i) + 1 | _ -> i + 1)
    done
  in
  search first last;
  (List.rev !found, List.rev !lines)

let outermost_loops (body : Wasm_instr.t array) ends =
  let out = ref [] and k = ref 0 in
  while !k < Array.length body do
    (match body.(!k) with
     | Loop _ -> out := (!k, ends.(!k)) :: !out; k := ends.(!k)
     | _ -> ());
    incr k
  done;
  List.rev !out

let rewritten (f : func) found ~next ~named =
  let body = f.lowered.body in
  let types = local_types f.lowered in
  let code = ref [] and added = ref [] and lines = ref [] in
  let emit i = code := i :: !code in
  let k = ref 0 and index = ref next in
  List.iter
    (fun (i, j, c) ->
      while !k < i do emit body.(!k); incr k done;
      let name = named f.root in
      let callee_index = !index in
      incr index;
      let number = Hashtbl.create 16 in
      List.iteri (fun n x -> Hashtbl.replace number x n) c.parameters;
      let count = List.length c.parameters in
      List.iteri (fun n x -> Hashtbl.replace number x (count + n)) c.own;
      let renumbered (instruction : Wasm_instr.t) : Wasm_instr.t =
        let at x = Local_index.of_int (Hashtbl.find number (x : Local_index.t :> int)) in
        match instruction with
        | Local_get x -> Local_get (at x)
        | Local_set x -> Local_set (at x)
        | Local_tee x -> Local_tee (at x)
        | other -> other
      in
      let region = Array.init (j - i + 1) (fun n -> renumbered body.(i + n)) in
      let gets = Array.of_list (Long_lists.map (fun x -> Wasm_instr.Local_get (Local_index.of_int (Hashtbl.find number x))) c.results) in
      let typed = Long_lists.map (fun x -> types.(x)) in
      let lowered : Lower.lowered =
        { parameters = typed c.parameters; results = typed c.results; locals = typed c.own; body = Array.append region gets }
      in
      added := { lowered; name; root = f.root } :: !added;
      lines :=
        Printf.sprintf "%s: the block at %d outlined as %s, %d in, %d out" f.name i name (List.length c.parameters) (List.length c.results)
        :: !lines;
      List.iter (fun x -> emit (Local_get (Local_index.of_int x))) c.parameters;
      emit (Call (Func_index.of_int callee_index));
      List.iter (fun x -> emit (Local_set (Local_index.of_int x))) (List.rev c.results);
      k := j + 1)
    found;
  while !k < Array.length body do emit body.(!k); incr k done;
  ({ f with lowered = { f.lowered with body = Array.of_list (List.rev !code) } }, List.rev !added, List.rev !lines)

let running_once ~start_index (functions : func array) =
  let n = Array.length functions in
  let sites = Array.make n [] in
  Array.iteri
    (fun caller (f : func) ->
      let open_blocks = ref [] in
      let loops_open = ref 0 in
      Array.iter
        (fun (instruction : Wasm_instr.t) ->
          match instruction with
          | Call callee ->
              let u = (callee :> int) - start_index in
              if u >= 0 && u < n then sites.(u) <- (caller, !loops_open > 0) :: sites.(u)
          | Loop _ -> open_blocks := true :: !open_blocks; incr loops_open
          | Block _ | If _ -> open_blocks := false :: !open_blocks
          | End -> (
              match !open_blocks with
              | is_loop :: rest -> open_blocks := rest; if is_loop then decr loops_open
              | [] -> ())
          | _ -> ())
        f.lowered.body)
    functions;
  let memo = Array.make n None in
  let on_chain = Array.make n false in
  let rec once u : bool =
    match memo.(u) with
    | Some answer -> answer
    | None ->
        on_chain.(u) <- true;
        let answer =
          u = 0
          || (match sites.(u) with
              | [ (caller, in_loop) ] -> (not in_loop) && (not on_chain.(caller)) && once caller
              | _ -> false)
        in
        on_chain.(u) <- false;
        memo.(u) <- Some answer;
        answer
  in
  Array.init n once

let outlined ~start_index ~first_added ~taken (program : (Lower.lowered * string) list) : t =
  let functions = Array.of_list (Long_lists.map (fun (lowered, name) -> { lowered; name; root = name }) program) in
  let once = running_once ~start_index functions in
  let used = Hashtbl.create 64 in
  List.iter (fun name -> Hashtbl.replace used name ()) taken;
  Array.iter (fun f -> Hashtbl.replace used f.name ()) functions;
  let counters = Hashtbl.create 8 in
  let rec named root =
    let n = 1 + Option.value ~default:0 (Hashtbl.find_opt counters root) in
    Hashtbl.replace counters root n;
    let name = Printf.sprintf "%s_outlined_%d" root n in
    if Hashtbl.mem used name then named root else begin Hashtbl.replace used name (); name end
  in
  let added = ref [] and lines = ref [] and next = ref first_added in
  let rec searched (f : func) level =
    let ends, elses = structure f.lowered.body in
    let counts = references f.lowered.body ~count:(List.length f.lowered.parameters + List.length f.lowered.locals) in
    let found, met =
      List.fold_left
        (fun (found, met) (l, e) ->
          let more, lines = regions f ends elses counts ~first:(l + 1) ~last:(e - 1) in
          (Long_lists.append found more, Long_lists.append met lines))
        ([], []) (outermost_loops f.lowered.body ends)
    in
    lines := List.rev_append met !lines;
    if found = [] then f
    else begin
      let first = !next in
      next := !next + List.length found;
      let f', made, moved = rewritten f found ~next:first ~named in
      lines := List.rev_append moved !lines;
      let slots = Long_lists.map ref made in
      List.iter (fun r -> added := r :: !added) slots;
      List.iter (fun r -> if level < deepest then r := searched !r (level + 1)) slots;
      f'
    end
  in
  let rewritten_functions = Array.to_list (Array.mapi (fun u f -> if once.(u) then searched f 1 else f) functions) in
  {
    functions = Long_lists.map (fun f -> (f.lowered, f.name)) rewritten_functions;
    added = Long_lists.map (fun r -> (!r.lowered, !r.name)) (List.rev !added);
    lines = List.rev !lines;
  }
