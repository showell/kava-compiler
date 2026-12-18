(* A loop's items proved inside their arrays by one test before it (the
   wasm design's 5.3: a steady array's header read once, and hoisted span
   tests): the one home of the decision. An innermost loop

     for (...; i < E; i++) { ... a[i] ... a[i] = v ... }
     while (i < E) { ... a[i] ... a[i] = v ...; i = i + 1; }

   whose index i rises by exactly 1, at the update (or the body's last
   statement), and is written nowhere else in the loop (Stepped_loops, the
   one recognizer, with its i < E and a step up); whose limit E is a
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
   node itself (a read's Index, a store's Assign; Lower keys them
   physically, never by offset) with its array. *)
type t = { index : Binding.t; limit : expression; arrays : Binding.t list; accesses : (expression * Binding.t) list }

let same = Stepped_loops.same

let named = Stepped_loops.named

let is_index i e : bool = Stepped_loops.is_index i e

(* An array whose items the backend lays out ([lays_out], the backend's
   own answer: an encoding, never this module's). *)
let is_whole_array ~lays_out facts binding : bool =
  match Program_facts.binding_kind facts binding with Some (Value_kind.Array item) -> lays_out item | _ -> false

let is_integer facts binding : bool = Program_facts.binding_kind facts binding = Some Value_kind.Integer

exception Kept

(* The plan of loop [s], or None when it keeps its checks; [lays_out] says
   which items' arrays (by the items' type) the backend lays out (the X0/X1 review's owed item
   6: a backend's encoding is its own, so it is a parameter, as Inlining's
   limits are). *)
let of_loop ~(lays_out : Kava_types.shape -> bool) (facts : Program_facts.t) (s : statement) : t option =
  match Stepped_loops.of_loop s with
  | Some { index = i; bound = Below; direction = Up; limit; walked; _ } -> (
      let written = Program_facts.Binding_table.create 8 in
      let accesses = ref [] in
      let wrote b = if not (same b i) then Program_facts.Binding_table.replace written b () in
      try
        Local_writes.iter
          ~each:(function
            | Tree_nodes.A_statement (While _ | For _ | For_of _) -> raise Kept
            | Tree_nodes.An_expression (Call _ | Optional_call _ | New _ | Function _ | Destructure _) -> raise Kept
            | Tree_nodes.An_expression (Assign { target = To_index { receiver; key; _ }; operator = Set; _ } as store) when is_index i key -> (
                match named receiver with Some a -> accesses := (store, a, true) :: !accesses | None -> raise Kept)
            | Tree_nodes.An_expression (Assign { target = To_index _; _ } | Update { target = To_index _; _ }) -> raise Kept
            | Tree_nodes.An_expression (Index { receiver; key; _ } as read) when is_index i key -> (
                match named receiver with Some a -> accesses := (read, a, false) :: !accesses | None -> ())
            | _ -> ())
          (fun b _ -> wrote b)
          walked;
        let steady b = not (Program_facts.Binding_table.mem written b) && not (same b i) in
        let limit_steady =
          match limit with
          | Number (f, _, _) -> Float.is_integer f
          | Name (_, Local { binding; _ }, _) -> steady binding && is_integer facts binding
          | Member { receiver; key = "length"; _ } -> (
              match named receiver with Some x -> steady x && is_whole_array ~lays_out facts x | None -> false)
          | _ -> false
        in
        (* A store into an array the loop writes is not proved, and could
           append: the loop keeps its checks. A read of one stays checked. *)
        let inside a = steady a && is_whole_array ~lays_out facts a in
        if List.exists (fun (_, a, is_store) -> is_store && not (inside a)) !accesses then raise Kept;
        let proved = List.filter_map (fun (access, a, _) -> if inside a then Some (access, a) else None) !accesses in
        if not limit_steady || not (is_integer facts i) || proved = [] then None
        else
          (* Each array once, the last access to it first met from the end,
             as before: the arrays met in a table, not a scan of those
             found at each access. *)
          let met = Program_facts.Binding_table.create 8 in
          let arrays =
            List.filter_map
              (fun (_, a) -> if Program_facts.Binding_table.mem met a then None else (Program_facts.Binding_table.replace met a (); Some a))
              (List.rev proved)
          in
          Some { index = i; limit; arrays; accesses = List.rev proved }
      with Kept -> None)
  | Some _ | None -> None
