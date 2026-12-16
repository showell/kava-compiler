(* A loop's items proved inside their arrays by one test before it (the
   wasm design's 5.3: a steady array's header read once, and hoisted span
   tests): the one home of the decision. An innermost loop

     for (...; i < E; i++) { ... a[i] ... a[i] = v ... }
     while (i < E) { ... a[i] ... a[i] = v ...; i = i + 1; }

   whose index i rises by exactly 1, at the update (or the body's last
   statement), and is written nowhere else in the loop; whose limit E is a
   whole literal, a binding the loop never writes, or such an array's
   length; and which calls nothing (no call, `new` or function literal), so
   no array's length or items move while it runs. Each read `a[i]` and each
   store `a[i] = v` of an array `a` the loop never writes is proved:
   every trip runs with i0 <= i < E, so the test `i0 >= 0 && E <= a.length`
   for each such array, made once before the loop, puts every proved index
   inside its array. Any other store of an item (another index, another
   array, a compound one) could append, so it keeps the loop as it is.

   Lower places such a loop twice (the old js-to-wasm compiler's
   LowerHoisting.roc): the test, then `if` a fast copy, its proved reads and
   stores with no bounds check and no append arm, each array's items address
   read once into a local before it; `else` the loop as it was, so a span
   outside an array runs the checked copy and traps at the same item, with
   the same message, as before. Each proved trap stays Checked: the checked
   copy writes its check. An item store moves no header (Arrays_runtime's
   layout), so a loop that stores is versioned too; the old
   HeaderLocals.roc refused any store, and never met fib's addInto. Two
   bindings naming one array change nothing: no length moves, and a store
   through one is seen by a read through the other, as before. *)

open Ast

(* What the fast copy needs: the index, the limit, the arrays the span test
   holds (each once, in first-met order), and each proved access by its
   node's offset (a read's Index, a store's Assign) with its array. *)
type t = { index : Binding.t; limit : expression; arrays : Binding.t list; accesses : (int * Binding.t) list }

let same a b = Binding.compare a b = 0

let named (e : expression) = match e with Name (_, Local { binding; _ }, _) -> Some binding | _ -> None

let is_index i e : bool = match named e with Some b -> same b i | None -> false

(* i++, ++i, i += 1 or i = i + 1. *)
let is_step i (e : expression) : bool =
  match e with
  | Update { target = To_name (_, Local { binding; _ }, _); step = Increment; _ } -> same binding i
  | Assign { target = To_name (_, Local { binding; _ }, _); operator = Combine Add; value = Number (1.0, _); _ } -> same binding i
  | Assign { target = To_name (_, Local { binding; _ }, _); operator = Set; value = Binary { operator = Add; left; right = Number (1.0, _); _ }; _ } ->
      same binding i && is_index i left
  | _ -> false

(* The loop's index, limit and the statements and expressions it runs
   each trip (its test, update and body; never a for loop's init, which
   runs once before the span test), or None for any other shape. *)
let shape (s : statement) =
  match s with
  | For { test = Some (Binary { operator = Less; left; right; _ } as test); update = Some update; body; _ } -> (
      match named left with
      | Some i when is_step i update -> Some (i, right, [ Expression test; Expression update; body ])
      | _ -> None)
  | While { test = Binary { operator = Less; left; right; _ } as test; order = Test_first; body = Block_statement { statements; _ }; _ } -> (
      match named left, List.rev statements with
      | Some i, Expression step :: _ when is_step i step -> Some (i, right, Expression test :: statements)
      | _ -> None)
  | _ -> None

let is_whole_array facts binding : bool =
  match Program_facts.binding_kind facts binding with
  | Some (Value_kind.Array_boxed item) -> Item_layout.of_item item <> None
  | _ -> false

let is_integer facts binding : bool = Program_facts.binding_kind facts binding = Some Value_kind.I64

exception Kept

(* The plan of loop [s], or None when it keeps its checks. *)
let of_loop (facts : Program_facts.t) (s : statement) : t option =
  match shape s with
  | None -> None
  | Some (i, limit, walked) -> (
      let written = Program_facts.Binding_table.create 8 in
      let index_writes = ref 0 in
      let accesses = ref [] in
      let wrote b = if same b i then incr index_writes else Program_facts.Binding_table.replace written b () in
      try
        Tree_nodes.iter
          (function
            | Tree_nodes.A_statement (While _ | For _ | For_of _) -> raise Kept
            | Tree_nodes.An_expression (Call _ | Optional_call _ | New _ | Function _ | Destructure _) -> raise Kept
            | Tree_nodes.An_expression (Assign { target = To_name (_, Local { binding; _ }, _); _ } | Update { target = To_name (_, Local { binding; _ }, _); _ }) -> wrote binding
            | Tree_nodes.A_pattern (Leaf (To_name (_, Local { binding; _ }, _))) -> wrote binding
            | Tree_nodes.An_expression (Assign { target = To_index { receiver; key; _ }; operator = Set; position; _ }) when is_index i key -> (
                match named receiver with Some a -> accesses := (position.offset, a, true) :: !accesses | None -> raise Kept)
            | Tree_nodes.An_expression (Assign { target = To_index _; _ } | Update { target = To_index _; _ }) -> raise Kept
            | Tree_nodes.An_expression (Index { receiver; key; position; _ }) when is_index i key -> (
                match named receiver with Some a -> accesses := (position.offset, a, false) :: !accesses | None -> ())
            | _ -> ())
          walked;
        let steady b = not (Program_facts.Binding_table.mem written b) && not (same b i) in
        let limit_steady =
          match limit with
          | Number (f, _) -> Float.is_integer f
          | Name (_, Local { binding; _ }, _) -> steady binding && is_integer facts binding
          | Member { receiver; key = "length"; _ } -> (
              match named receiver with Some x -> steady x && is_whole_array facts x | None -> false)
          | _ -> false
        in
        (* A store into an array the loop writes is not proved, and could
           append: the loop keeps its checks. A read of one stays checked. *)
        let inside a = steady a && is_whole_array facts a in
        if List.exists (fun (_, a, is_store) -> is_store && not (inside a)) !accesses then raise Kept;
        let proved = List.filter_map (fun (offset, a, _) -> if inside a then Some (offset, a) else None) !accesses in
        if !index_writes <> 1 || not limit_steady || not (is_integer facts i) || proved = [] then None
        else
          let arrays = List.rev (List.fold_left (fun found (_, a) -> if List.exists (same a) found then found else a :: found) [] (List.rev proved)) in
          Some { index = i; limit; arrays; accesses = List.rev proved }
      with Kept -> None)
