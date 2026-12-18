(* Register allocation (the X2 design's section 3): linear scan (Poletto
   and Sarkar) over each virtual register's live interval, the machine
   instructions numbered in their blocks' order (the walk's, which places
   a loop's blocks between its header and its exit, so a value live
   around the loop is live over all of it). Liveness is the blocks'
   dataflow; an interval runs from its first definition (or the start of
   a block it is live into) to its last read (or the end of a block it is
   live out of).

   Allocatable: rax rcx rdx rsi rdi r8 r9, then rbx r12 r13 (10). Reserved: rsp,
   rbp (the frame), r14 and r15 (the range test's constants, Select), and
   r10 and r11, the scratch registers a spilled value is carried in
   around each instruction that reads or writes it (the design's 12 less
   these two: X2 has no interval splitting and no memory operands, the
   design's F11; X5's remedy). A fixed register an instruction writes
   (Select's clobbers) is never given a value live across it. When no
   register is free, the interval of least weight (its reads and writes,
   each 10^loop depth) among the active ones and the new one is spilled to
   its own stack slot, [rbp - 8(k + 1)]. A move's destination takes its
   source's register when that is free (the coalescing hint; a move from a
   fixed register, a parameter's or a call's result, hints that register),
   and a move from a register to itself is not written. A move into a
   fixed register (an argument's, a result's, a dividend's, a shift
   count's) that ends its source's interval doesn't forbid that register
   to its source, and hints it at the source's start, so the value is
   computed where it goes (the x22 review's Q1).

   Calls (the x21 review's F4, the design's calls plan): a kava call spoils
   every caller-saved register. An interval live across one takes a free
   callee-saved register (rbx, r12, r13: the function's prologue saves
   those it uses, [saved]), else a caller-saved one, split at each call it
   crosses: stored to its own slot before the call and loaded after, the
   rest of its life in the register; when those saves would cost more
   than its own reads and writes (each 10^depth), it is spilled whole.
   Slots are [rsp + 8(outgoing + k)], above the calls' stack arguments
   (Select's [outgoing]), so the frame's pushes don't move them.

   INVARIANT (the x21 review's F4): every virtual register is written
   before it is read, in the instructions' linear order. Intervals ignore
   lifetime holes and an interval ending at p frees its register for one
   starting at p (`finish > start` keeps an active one), which is right
   only because nothing reads a register at an instruction before some
   earlier instruction wrote it. kava guarantees it today (a binding is
   declared with its value; the walk writes each temporary before its
   use). A form that breaks it (a join defined on two paths, a parameter
   defined at entry with no instruction) must give its register a
   definition point first, or this expiry must change. *)

open X86_instr

let allocatable = Register.[ Rax; Rcx; Rdx; Rsi; Rdi; R8; R9; Rbx; R12; R13 ]
let callee_saved = Register.[ Rbx; R12; R13 ]
let scratch = Register.[ R10; R11 ]

(* The double class (X3's step 7): xmm0 to xmm13, xmm14 and xmm15 carrying
   spilled ones as r10 and r11 carry the general class's. SysV saves no
   SSE register across a call, so a double live across one is split at it
   or spilled whole, by the same rule as a caller-saved general one. *)
let allocatable_doubles = Register.[ Xmm0; Xmm1; Xmm2; Xmm3; Xmm4; Xmm5; Xmm6; Xmm7; Xmm8; Xmm9; Xmm10; Xmm11; Xmm12; Xmm13 ]
let scratch_doubles = Register.[ Xmm14; Xmm15 ]

(* A word between a register of either class and memory. *)
let loaded x address : X86_instr.t = if Register.is_xmm x then Movsd_load (x, address) else Load (x, address)
let stored address x : X86_instr.t = if Register.is_xmm x then Movsd_store (address, x) else Store (address, x)

module Ints = Set.Make (Int)

type placed = Machine of Register.t | Slot of int

(* The part's code, its slots' count, and the callee-saved registers it
   uses (in callee_saved's order), which its prologue saves. *)
type allocation = { items : Assembly.item list; slots : int; saved : Register.t list }

type interval = { register : int; mutable start : int; mutable finish : int; mutable weight : int; mutable forbidden : Register.t list }

let rec power10 n = if n <= 0 then 1 else 10 * power10 (n - 1)

(* The blocks' code as Assembly items, each virtual register coloured,
   and the stack slots the spilled ones need. *)
let allocated (s : Select.selected) : allocation =
  let blocks = Array.of_list s.blocks in
  let count = Array.length blocks in
  let block_index = Hashtbl.create count in
  Array.iteri (fun i (b : Select.machine_block) -> Hashtbl.replace block_index b.label i) blocks;
  (* Numbering: each block's first instruction's number. *)
  let starts = Array.make count 0 in
  let total = ref 0 in
  Array.iteri (fun i (b : Select.machine_block) -> starts.(i) <- !total; total := !total + List.length b.code + 1) blocks;
  (* Each block's reads before writes (gen) and writes (kill). *)
  let gen = Array.make count Ints.empty and kill = Array.make count Ints.empty in
  Array.iteri
    (fun i (b : Select.machine_block) ->
      List.iter
        (fun (m : Select.machine) ->
          List.iter (fun u -> if not (Ints.mem u kill.(i)) then gen.(i) <- Ints.add u gen.(i)) m.uses;
          List.iter (fun d -> kill.(i) <- Ints.add d kill.(i)) m.defs)
        b.code)
    blocks;
  let live_entering = Array.make count Ints.empty and live_leaving = Array.make count Ints.empty in
  let changed = ref true in
  while !changed do
    changed := false;
    for i = count - 1 downto 0 do
      let out =
        List.fold_left
          (fun acc l -> match Hashtbl.find_opt block_index l with Some j -> Ints.union acc live_entering.(j) | None -> acc)
          Ints.empty blocks.(i).successors
      in
      let inn = Ints.union gen.(i) (Ints.diff out kill.(i)) in
      if not (Ints.equal out live_leaving.(i) && Ints.equal inn live_entering.(i)) then begin
        live_leaving.(i) <- out;
        live_entering.(i) <- inn;
        changed := true
      end
    done
  done;
  (* The intervals. *)
  let intervals = Hashtbl.create 64 in
  let interval r =
    match Hashtbl.find_opt intervals r with
    | Some v -> v
    | None ->
        let v = { register = r; start = max_int; finish = min_int; weight = 0; forbidden = [] } in
        Hashtbl.replace intervals r v;
        v
  in
  let touch r p = let v = interval r in v.start <- min v.start p; v.finish <- max v.finish p in
  let clobber_points = ref [] in
  let call_points = ref [] in  (* each kava call's place and weight *)
  let moves_into = Hashtbl.create 16 in  (* a move into a fixed register, by its place: the register and its source *)
  Array.iteri
    (fun i (b : Select.machine_block) ->
      let first = starts.(i) and last = starts.(i) + List.length b.code in
      Ints.iter (fun r -> touch r first) live_entering.(i);
      Ints.iter (fun r -> touch r last) live_leaving.(i);
      List.iteri
        (fun k (m : Select.machine) ->
          let p = first + k in
          let weight = power10 (min b.depth 6) in
          List.iter (fun r -> touch r p; (interval r).weight <- (interval r).weight + weight) (List.rev_append m.uses m.defs);
          if m.clobbers <> [] then clobber_points := (p, m.clobbers) :: !clobber_points;
          Option.iter (fun target -> Hashtbl.replace moves_into p target) m.moves_into;
          if m.is_call then call_points := (p, weight) :: !call_points)
        b.code)
    blocks;
  (* A clobber at p forbids its registers to every interval live across p,
     but for a move into a fixed register at the end of its source's
     interval: the source may sit in that register already (Select's
     into_fixed, the x22 review's Q1). *)
  let is_moved_into (v : interval) p r : bool = v.finish = p && Hashtbl.find_opt moves_into p = Some (r, v.register) in
  Hashtbl.iter
    (fun _ v ->
      List.iter
        (fun (p, regs) ->
          if v.start < p && p <= v.finish then v.forbidden <- List.rev_append (List.filter (fun r -> not (is_moved_into v p r)) regs) v.forbidden)
        !clobber_points)
    intervals;
  (* Each value an into_fixed move ends: the register it is moved to, its
     hint where no move's is. *)
  let target_hints = Hashtbl.create 16 in
  Hashtbl.iter (fun p (r, source) -> match Hashtbl.find_opt intervals source with Some v when v.finish = p -> Hashtbl.replace target_hints source r | _ -> ()) moves_into;
  (* Each move's source, by its destination and place: the hint. *)
  let hints = Hashtbl.create 64 and fixed_hints = Hashtbl.create 16 in
  Array.iteri
    (fun i (b : Select.machine_block) ->
      List.iteri
        (fun k (m : Select.machine) ->
          (match m.move with Some (d, src) -> Hashtbl.replace hints (d, starts.(i) + k) src | None -> ());
          match m.fixed_source with Some (d, r) -> Hashtbl.replace fixed_hints (d, starts.(i) + k) r | None -> ())
        b.code)
    blocks;
  (* The calls an interval lives across. *)
  let crossed (v : interval) = List.filter (fun (p, _) -> v.start < p && p < v.finish) !call_points in
  (* The intervals split at calls: each one's save slot. *)
  let split = Hashtbl.create 16 in
  let placed = Hashtbl.create 64 in
  let slots = ref 0 in
  let spill (v : interval) = Hashtbl.remove split v.register; Hashtbl.replace placed v.register (Slot !slots); incr slots in
  let given (v : interval) r =
    Hashtbl.replace placed v.register (Machine r);
    if crossed v <> [] && not (List.mem r callee_saved) then begin Hashtbl.replace split v.register !slots; incr slots end
  in
  let sorted = List.sort (fun a b -> compare (a.start, a.register) (b.start, b.register)) (Hashtbl.fold (fun _ v acc -> v :: acc) intervals []) in
  let active = ref [] in
  let machine_register (v : interval) = match Hashtbl.find_opt placed v.register with Some (Machine r) -> r | _ -> failwith "x86 bug: an active interval with no register" in
  List.iter
    (fun (v : interval) ->
      active := List.filter (fun (a : interval) -> a.finish > v.start) !active;
      let taken = Long_lists.map machine_register !active in
      let is_double : bool = Hashtbl.mem s.doubles v.register in
      let pool = if is_double then allocatable_doubles else allocatable in
      let free = List.filter (fun r -> not (List.mem r taken) && not (List.mem r v.forbidden)) pool in
      (* The hints in order: its defining move's source's register, the
         fixed register it is moved from, the fixed one it is moved to. *)
      let is_free r : bool = List.mem r free in
      let hinted =
        match Option.bind (Hashtbl.find_opt hints (v.register, v.start)) (Hashtbl.find_opt placed) with
        | Some (Machine r) when is_free r -> Some r
        | _ -> (
            match Hashtbl.find_opt fixed_hints (v.register, v.start) with
            | Some r when is_free r -> Some r
            | _ -> (match Hashtbl.find_opt target_hints v.register with Some r when is_free r -> Some r | _ -> None))
      in
      let crossings = crossed v in
      let choice =
        if crossings = [] then (match hinted, free with Some r, _ | None, r :: _ -> Some r | None, [] -> None)
        else
          match hinted, List.filter (fun r -> List.mem r free) callee_saved with
          | Some r, _ when List.mem r callee_saved -> Some r
          | _, r :: _ -> Some r
          | _, [] ->
              let saves = List.fold_left (fun sum (_, weight) -> sum + (2 * weight)) 0 crossings in
              if saves > v.weight then None else (match hinted, free with Some r, _ | None, r :: _ -> Some r | None, [] -> None)
      in
      match choice, free with
      | Some r, _ -> given v r; active := v :: !active
      | None, _ :: _ -> spill v  (* its saves around calls would cost more than its own loads *)
      | None, [] -> (
          let candidates =
            List.filter (fun (a : interval) -> Hashtbl.mem s.doubles a.register = is_double && not (List.mem (machine_register a) v.forbidden)) !active
          in
          let lightest = List.fold_left (fun best (a : interval) -> match best with Some (b : interval) when b.weight <= a.weight -> best | _ -> Some a) None candidates in
          match lightest with
          | Some a when a.weight < v.weight ->
              let r = machine_register a in
              spill a;
              active := v :: List.filter (fun (x : interval) -> x != a) !active;
              given v r
          | _ -> spill v))
    sorted;
  let slot_address k = Memory { base = Some Register.Rsp; index = None; displacement = Int32.of_int (8 * (s.outgoing + k)) } in
  (* At each call, the split intervals it crosses, with their registers
     and save slots. *)
  let saves_at p =
    Hashtbl.fold
      (fun r k acc ->
        let v = Hashtbl.find intervals r in
        match Hashtbl.find_opt placed r with
        | Some (Machine x) when v.start < p && p < v.finish -> (x, k) :: acc
        | _ -> acc)
      split []
    |> List.sort compare
  in
  let items = ref [] in
  let add item = items := item :: !items in
  Array.iteri
    (fun i (b : Select.machine_block) ->
      add (Assembly.Label b.label);
      List.iteri
        (fun k (m : Select.machine) ->
          let saved = if m.is_call then saves_at (starts.(i) + k) else [] in
          List.iter (fun (x, slot) -> add (Assembly.Instruction (stored (slot_address slot) x))) saved;
          let touched = List.sort_uniq compare (List.rev_append m.uses m.defs) in
          let spilled = List.filter (fun r -> match Hashtbl.find_opt placed r with Some (Slot _) -> true | _ -> false) touched in
          (* Each spilled register its class's carrier, in order. *)
          let carried =
            let doubles, generals = List.partition (fun r -> Hashtbl.mem s.doubles r) spilled in
            let paired rs carriers =
              if List.length rs > List.length carriers then failwith "x86 bug: an instruction with more spilled registers than scratch ones";
              Long_lists.combine rs (List.filteri (fun k _ -> k < List.length rs) carriers)
            in
            Long_lists.append (paired generals scratch) (paired doubles scratch_doubles)
          in
          let slot r = match Hashtbl.find_opt placed r with Some (Slot k) -> k | _ -> failwith "x86 bug: no slot" in
          List.iter (fun (r, x) -> if List.mem r m.uses then add (Assembly.Instruction (loaded x (slot_address (slot r))))) carried;
          let colour r =
            match List.assoc_opt r carried with
            | Some x -> x
            | None -> (match Hashtbl.find_opt placed r with Some (Machine x) -> x | _ -> failwith (Printf.sprintf "x86 bug: register %d has no place" r))
          in
          (match m.emit colour with
           | Mov_rr (d, src) | Movapd_rr (d, src) when d = src -> ()
           | i -> add (Assembly.Instruction i));
          List.iter (fun (r, x) -> if List.mem r m.defs then add (Assembly.Instruction (stored (slot_address (slot r)) x))) carried;
          List.iter (fun (x, slot) -> add (Assembly.Instruction (loaded x (slot_address slot)))) saved)
        b.code)
    blocks;
  let used = Hashtbl.fold (fun _ p acc -> match p with Machine r -> r :: acc | Slot _ -> acc) placed [] in
  { items = List.rev !items; slots = !slots; saved = List.filter (fun r -> List.mem r used) callee_saved }
