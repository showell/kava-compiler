(* Instruction selection (the X2 design's section 3): the IR's graph to
   machine instructions over virtual registers, which Allocate colours.
   Two-address forms, each led by a move the allocator coalesces when it
   can (Allocate's hint); a compare feeding only its block's branch fused
   into cmp and jcc; a select a cmov; a multiply by a constant
   `imul r, r, imm`, a compare with one `cmp r, imm`. Fixed registers
   (idiv's rax and rdx, a variable shift's cl, a runtime routine's
   argument) are written by a move that names them clobbered, so no value
   live across it is given them. Each check is its branch to its stub
   (`<part>.trap<n>`), whose code the stubs list holds.

   The runtime routines X2 calls (rt.print_i64, rt.print_boolean,
   rt.write_text, rt.exit) preserve every register (Runtime), so a call
   clobbers only the argument registers the moves before it name.

   A kava function follows SysV (the design's calling convention): its
   arguments in rdi, rsi, rdx, rcx, r8 and r9, then the stack (stored at
   [rsp + 8k] in the caller's outgoing words, read at [rbp + 16 + 8k]), its
   result in rax. A call is marked [is_call]: Allocate keeps a value live
   across it in a callee-saved register, or saves its caller-saved one
   around the call. A parameter is defined at the entry by a move from its
   register (Ir.Parameter), and a `return` moves its value to rax and
   jumps to the part's epilogue, `<part>.return`, which Program_executable
   writes with the frame. *)

open X86_instr

(* A machine instruction: the virtual registers it reads and writes, the
   fixed registers it writes, the move it is (the allocator's coalescing
   hint), and its instruction once each virtual register has its machine
   register. At most two virtual registers each, so two scratch
   registers carry any spilled ones. *)
type machine = {
  uses : int list;
  defs : int list;
  clobbers : Register.t list;  (* fixed registers it writes, or reads (a parameter's, a call's result): no other value is in them across it *)
  move : (int * int) option;  (* destination, source *)
  fixed_source : (int * Register.t) option;  (* destination, the fixed register it is moved from: a hint as [move] is *)
  moves_into : (Register.t * int) option;  (* a move into a fixed register from a virtual one, its source free to sit there already *)
  is_call : bool;  (* a kava function's call: every caller-saved register spoilt *)
  emit : (int -> Register.t) -> X86_instr.t;
}

type machine_block = { label : string; depth : int; code : machine list; successors : string list }

(* A part's selection: its blocks in order, its stubs' items (cold, after
   the blocks), its texts (read-only data), its register count, and the
   words its calls' stack arguments take at the bottom of its frame. *)
type selected = {
  blocks : machine_block list;
  stubs : Assembly.item list;
  texts : Assembly.item list;
  registers : int;
  outgoing : int;
  stub_traps : (string * Ir.stub) list;  (* each stub's label and the stub (its trap: the check that branches to it) *)
  doubles : (int, unit) Hashtbl.t;  (* the virtual registers of the double class (Ir's and Select's own), which Allocate colours from the SSE registers *)
  unplaced_stubs : Ir.stub list;  (* the stubs a check in a block the entry doesn't reach (not placed) branches to *)
}

let instruction ?(uses = []) ?(defs = []) ?(clobbers = []) ?move ?fixed_source ?moves_into ?(is_call = false) emit =
  { uses; defs; clobbers; move; fixed_source; moves_into; is_call; emit }

(* [r] = [v], a move into a fixed register (an argument's, rax for a
   result or a dividend, rcx for a shift's count): [r] clobbered for every
   other value live across it, while [v], when this is its last read, may
   sit in [r] already, so the move is no instruction (Allocate's
   moves_into rule, the x22 review's Q1). *)
let into_fixed r v = instruction ~uses:[ v ] ~clobbers:[ r ] ~moves_into:(r, v) (fun m -> Mov_rr (r, m v))
let fixed i = instruction (fun _ -> i)

(* A call of a runtime routine that follows SysV (the string routines,
   which allocate or loop: Runtime), its arguments moved into rdi, rsi, ...,
   its result from rax: marked a call, so Allocate saves what is live
   across it, as around a kava function's. *)
let runtime_call emit name (arguments : int list) result =
  List.iteri (fun k v -> emit (into_fixed (List.nth [ Register.Rdi; Register.Rsi; Register.Rdx ] k) v)) arguments;
  emit (instruction ~is_call:true (fun _ -> Call name));
  emit (instruction ~defs:[ result ] ~clobbers:[ Register.Rax ] ~fixed_source:(result, Register.Rax) (fun m -> Mov_rr (m result, Register.Rax)))

(* The pinned range-test constants (docs/X86.md's overflow check): r14 =
   2^53 - 1, r15 = 2^54 - 2, set once at the program's entry. *)
let range_offset = Register.R14
let range_span = Register.R15

(* SysV's integer argument registers, in order. *)
let argument_registers = Register.[ Rdi; Rsi; Rdx; Rcx; R8; R9 ]

(* A part's epilogue, the label every `return` jumps to. *)
let return_label part = part ^ ".return"

let jump_condition (c : Ir.comparison) : condition =
  match c with
  | Equal -> E | Unequal -> Ne | Less -> L | Less_or_equal -> Le | Greater -> G | Greater_or_equal -> Ge
  | Below -> B | Below_or_equal -> Be | Above -> A | Above_or_equal -> Ae

let inverted (c : condition) : condition =
  match c with
  | E -> Ne | Ne -> E | L -> Ge | Ge -> L | Le -> G | G -> Le | B -> Ae | Ae -> B | Be -> A | A -> Be
  | O -> No | No -> O | S -> Ns | Ns -> S | P -> Np | Np -> P

(* A UTF-8 text's length in UTF-16 units, JavaScript's `.length`: one a
   code point, two for one past U+FFFF (a 4-byte sequence's lead byte). *)
let utf16_units (s : string) : int =
  let units = ref 0 in
  String.iter (fun c -> let b = Char.code c in if b land 0xC0 <> 0x80 then incr units; if b >= 0xF0 then incr units) s;
  !units

let constant_instruction r (n : int64) : X86_instr.t =
  if Int64.compare n 0L >= 0 && Int64.compare n 0xFFFFFFFFL <= 0 then Mov_r32_imm (r, Int64.to_int32 n)
  else if Int64.compare n (Int64.of_int32 Int32.min_int) >= 0 && Int64.compare n 0L < 0 then Mov_r64_simm (r, Int64.to_int32 n)
  else Movabs (r, n)

let move d s = instruction ~uses:[ s ] ~defs:[ d ] ~move:(d, s) (fun m -> Mov_rr (m d, m s))

(* An instruction's second operand, by its virtual register's number. *)
type operand = Virtual of int | Immediate of int32

let operand (s : Ir.source) : operand = match s with Register r -> Virtual (Ir.integer_number r) | Immediate n -> Immediate n

(* d op= b, two-address, 64 bits. *)
let alu op d (b : operand) =
  match b with
  | Virtual r -> instruction ~uses:[ d; r ] ~defs:[ d ] (fun m -> Alu_rr (op, m d, m r))
  | Immediate n -> instruction ~uses:[ d ] ~defs:[ d ] (fun m -> Alu_ri (op, m d, n))

let alu32 op d (b : operand) =
  match b with
  | Virtual r -> instruction ~uses:[ d; r ] ~defs:[ d ] (fun m -> Alu32_rr (op, m d, m r))
  | Immediate n -> instruction ~uses:[ d ] ~defs:[ d ] (fun m -> Alu32_ri (op, m d, n))

let multiplied d (b : operand) =
  match b with
  | Virtual r -> instruction ~uses:[ d; r ] ~defs:[ d ] (fun m -> Imul_rr (m d, m r))
  | Immediate n -> instruction ~uses:[ d ] ~defs:[ d ] (fun m -> Imul_rri (m d, m d, n))

let compare_instruction a (b : operand) =
  match b with
  | Virtual r -> instruction ~uses:[ a; r ] (fun m -> Alu_rr (Cmp, m a, m r))
  | Immediate n -> instruction ~uses:[ a ] (fun m -> Alu_ri (Cmp, m a, n))

let sign_extended d = instruction ~uses:[ d ] ~defs:[ d ] (fun m -> Movsxd (m d, m d))

(* d = a op b, two-address: `mov d, a; op d, b`. When b is d itself (and a
   isn't), a commutative op is `op d, a`; another goes through a
   temporary, so the move doesn't overwrite b first. *)
let two_address emit ~temporary ~commutative d a (b : operand) operated =
  match b with
  | Virtual r when r = d && a <> d ->
      if commutative then emit (operated d (Virtual a))
      else begin
        let t = temporary () in
        emit (move t a);
        emit (operated t b);
        emit (move d t)
      end
  | _ -> emit (move d a); emit (operated d b)

let selected ~(part : string) (graph : Ir.graph) : selected =
  let next = ref graph.registers in
  let outgoing = ref 0 in
  let temporary () = let r = !next in incr next; r in
  let doubles = Hashtbl.create 16 in
  List.iter (fun d -> Hashtbl.replace doubles (Ir.double_number d) ()) graph.doubles;
  let double_temporary () = let r = temporary () in Hashtbl.replace doubles r (); r in
  let is_double r : bool = Hashtbl.mem doubles r in
  (* A word between a virtual register and a fixed general one (an
     argument's, a parameter's, a result's) or memory: a double crosses a
     call as its 64 bits in a general register (x86's own convention, the
     X3 design's step 7: one argument sequence for every class). *)
  let into_fixed_word r v = if is_double v then instruction ~uses:[ v ] ~clobbers:[ r ] (fun m -> Movq_of_xmm (r, m v)) else into_fixed r v in
  let of_fixed_word d r =
    if is_double d then instruction ~defs:[ d ] ~clobbers:[ r ] (fun m -> Movq_to_xmm (m d, r))
    else instruction ~defs:[ d ] ~clobbers:[ r ] ~fixed_source:(d, r) (fun m -> Mov_rr (m d, r))
  in
  let load_word v x address = if is_double v then Movsd_load (x, address) else Load (x, address) in
  let store_word v address x = if is_double v then Movsd_store (address, x) else Store (address, x) in
  let block_label l = Printf.sprintf "%s.b%d" part l in
  let stub_label (s : Ir.stub) = Printf.sprintf "%s.trap%d" part s.stub in
  let texts = ref [] and text_count = ref 0 in
  (* A double's constant in the read-only data, one label for its bits. *)
  let double_labels = Hashtbl.create 8 in
  let double_label (bits : int64) =
    match Hashtbl.find_opt double_labels bits with
    | Some l -> l
    | None ->
        let l = Printf.sprintf "%s.double%d" part (Hashtbl.length double_labels) in
        Hashtbl.replace double_labels bits l;
        let word = Bytes.create 8 in
        Bytes.set_int64_le word 0 bits;
        texts := Assembly.Data (Bytes.to_string word) :: Assembly.Label l :: Assembly.Align 8 :: !texts;
        l
  in
  let text_label s =
    let l = Printf.sprintf "%s.text%d" part !text_count in
    incr text_count;
    texts := Assembly.Data s :: Assembly.Label l :: !texts;
    l
  in
  (* A string constant's place (the X3 design's section 1): 8-aligned, its
     UTF-16 units and its bytes (an i64 each), then its UTF-8 bytes; each
     text once a part. *)
  let strings = Hashtbl.create 8 in
  let string_label s =
    match Hashtbl.find_opt strings s with
    | Some l -> l
    | None ->
        let l = Printf.sprintf "%s.string%d" part (Hashtbl.length strings) in
        Hashtbl.replace strings s l;
        let words = Bytes.create 16 in
        Bytes.set_int64_le words 0 (Int64.of_int (utf16_units s));
        Bytes.set_int64_le words 8 (Int64.of_int (String.length s));
        texts := Assembly.Data (Bytes.to_string words ^ s) :: Assembly.Label l :: Assembly.Align 8 :: !texts;
        l
  in
  (* How many times each boolean is read: a compare read only by its
     block's branch is fused. *)
  let reads = Hashtbl.create 64 in
  let read r = Hashtbl.replace reads r (1 + Option.value ~default:0 (Hashtbl.find_opt reads r)) in
  List.iter
    (fun (b : Ir.block) ->
      List.iter
        (fun (i : Ir.instruction) ->
          match i with
          | Integer_of_boolean (_, t) | Boolean_move (_, t) | Boolean_not (_, t) | Print_boolean t -> read (Ir.boolean_number t)
          | Integer_select { test; _ } | Reference_select { test; _ } -> read (Ir.boolean_number test)
          | Boolean_text (_, t) -> read (Ir.boolean_number t)
          | Item_store { value = Boolean_register t; _ } | Array_push { value = Boolean_register t; _ } -> read (Ir.boolean_number t)
          | Boolean_and (_, a, c) | Boolean_or (_, a, c) | Boolean_equal (_, a, c) -> read (Ir.boolean_number a); read (Ir.boolean_number c)
          | Boolean_select { test; yes; no; _ } -> read (Ir.boolean_number test); read (Ir.boolean_number yes); read (Ir.boolean_number no)
          | Call { arguments; _ } -> List.iter (function Ir.Boolean_register a -> read (Ir.boolean_number a) | Integer_register _ | Reference_register _ | Double_register _ -> ()) arguments
          | Global_store (_, Boolean_register a) -> read (Ir.boolean_number a)
          | _ -> ())
        b.instructions;
      match b.terminator with
      | Branch (t, _, _) | Return (Some (Boolean_register t)) -> read (Ir.boolean_number t)
      | Jump _ | Exit | Return _ -> ())
    graph.blocks;
  (* Jumps threaded past empty blocks that only jump on (an `if` with no
     else, a loop's continue point with no update), which are then not
     placed; the entry block always is. A chain that comes back to a block
     it has visited (`for (;;) {}`: empty blocks jumping round a cycle)
     ends at that block, so every block of the cycle is its own chain's end
     and is placed (a `jmp` round the loop). *)
  let by_label = Hashtbl.create 64 in
  List.iter (fun (b : Ir.block) -> Hashtbl.replace by_label b.label b) graph.blocks;
  (* The chain's labels visited, in a table, not a list scanned at each step. *)
  let rec target l visited =
    if Hashtbl.mem visited l then l
    else
      match Hashtbl.find_opt by_label l with
      | Some { instructions = []; terminator = Jump next; _ } -> Hashtbl.replace visited l (); target next visited
      | _ -> l
  in
  let target l = target l (Hashtbl.create 8) in
  let threaded (b : Ir.block) : Ir.block =
    match b.terminator with
    | Jump l -> { b with terminator = Jump (target l) }
    | Branch (t, yes, no) -> { b with terminator = Branch (t, target yes, target no) }
    | Exit | Return _ -> b
  in
  (* The blocks the entry reaches through the threaded jumps: a passed
     block is never a target, and the block the walk opens after a
     `return` or a `break`, which nothing jumps to, is not placed. *)
  let reached = Hashtbl.create 64 in
  let pending = ref (match graph.blocks with entry :: _ -> [ entry.label ] | [] -> []) in
  while !pending <> [] do
    let l = List.hd !pending in
    pending := List.tl !pending;
    if not (Hashtbl.mem reached l) then begin
      Hashtbl.replace reached l ();
      match Option.map threaded (Hashtbl.find_opt by_label l) with
      | Some { terminator = Jump next; _ } -> pending := next :: !pending
      | Some { terminator = Branch (_, yes, no); _ } -> pending := yes :: no :: !pending
      | Some { terminator = Exit | Return _; _ } | None -> ()
    end
  done;
  let placed = List.filter (fun (b : Ir.block) -> Hashtbl.mem reached b.label) graph.blocks in
  let unplaced_stubs =
    Long_lists.concat_map
      (fun (b : Ir.block) ->
        if Hashtbl.mem reached b.label then [] else List.filter_map (function Ir.Trap_if (_, (stub : Ir.stub)) -> Some stub | _ -> None) b.instructions)
      graph.blocks
  in
  let rec select_blocks acc = function
    | [] -> List.rev acc
    | (b : Ir.block) :: rest ->
        let b = threaded b in
        let following = match rest with (n : Ir.block) :: _ -> Some n.label | [] -> None in
        let code = ref [] in
        let emit m = code := m :: !code in
        let fused =
          match b.terminator, List.rev b.instructions with
          | Branch (t, _, _), Compare (d, c, a, s) :: _ when Ir.boolean_number t = Ir.boolean_number d && Hashtbl.find_opt reads (Ir.boolean_number d) = Some 1 ->
              Some (jump_condition c, Ir.integer_number a, s)
          | _ -> None
        in
        let count = List.length b.instructions in
        List.iteri
          (fun k (i : Ir.instruction) ->
            match i with
            | Compare _ when k = count - 1 && fused <> None -> ()
            | Integer_constant (d, n) -> let d = Ir.integer_number d in emit (instruction ~defs:[ d ] (fun m -> constant_instruction (m d) n))
            | Integer_move (d, s) -> emit (move (Ir.integer_number d) (Ir.integer_number s))
            | Arithmetic (op, d, a, b) -> (
                let d = Ir.integer_number d and a = Ir.integer_number a in
                let operated d b = match op with Multiply -> multiplied d b | Add -> alu Add d b | Subtract -> alu Sub d b in
                match op, b with
                | Multiply, Immediate n -> emit (instruction ~uses:[ a ] ~defs:[ d ] (fun m -> Imul_rri (m d, m a, n)))
                | _ -> two_address emit ~temporary ~commutative:(op <> Subtract) d a (operand b) operated)
            | Negated (d, a) ->
                let d = Ir.integer_number d in
                emit (move d (Ir.integer_number a));
                emit (instruction ~uses:[ d ] ~defs:[ d ] (fun m -> Neg (m d)))
            | Bitwise (op, d, a, b) -> (
                let d = Ir.integer_number d in
                let b =
                  (* d = a op d: b kept in a temporary before d is written. *)
                  match operand b with
                  | Virtual r when r = d && Ir.integer_number a <> d ->
                      let t = temporary () in
                      emit (move t d);
                      Virtual t
                  | b -> b
                in
                emit (move d (Ir.integer_number a));
                let shift s =
                  match b with
                  | Virtual r ->
                      emit (into_fixed Register.Rcx r);
                      emit (instruction ~uses:[ d ] ~defs:[ d ] (fun m -> Shift32_cl (s, m d)))
                  | Immediate n ->
                      let count = Int32.to_int n land 31 in
                      if count <> 0 then emit (instruction ~uses:[ d ] ~defs:[ d ] (fun m -> Shift32_ri (s, m d, count)))
                      else if s = Shr then emit (instruction ~uses:[ d ] ~defs:[ d ] (fun m -> Mov32_rr (m d, m d)))
                in
                match op with
                | And -> emit (alu32 And d b); emit (sign_extended d)
                | Or -> emit (alu32 Or d b); emit (sign_extended d)
                | Exclusive_or -> emit (alu32 Xor d b); emit (sign_extended d)
                | Shift_left -> shift Shl; emit (sign_extended d)
                | Shift_right -> shift Sar; emit (sign_extended d)
                | Shift_right_unsigned -> shift Shr)
            | Bit_not (d, a) ->
                let d = Ir.integer_number d in
                emit (move d (Ir.integer_number a));
                emit (instruction ~uses:[ d ] ~defs:[ d ] (fun m -> Not32 (m d)));
                emit (sign_extended d)
            | Remainder (d, a, b) ->
                let d = Ir.integer_number d and a = Ir.integer_number a and b = Ir.integer_number b in
                emit (into_fixed Register.Rax a);
                emit (instruction ~clobbers:[ Register.Rdx ] (fun _ -> Cqo));
                emit (instruction ~uses:[ b ] ~clobbers:[ Register.Rax; Register.Rdx ] (fun m -> Idiv (m b)));
                emit (instruction ~defs:[ d ] ~fixed_source:(d, Register.Rdx) (fun m -> Mov_rr (m d, Register.Rdx)))
            | Quotient { destination; dividend; divisor; floored } ->
                (* A 64-bit cqo; idiv on the sign-extended operands (an i32's
                   -2^31 / -1 can't fault; its overflow is the check after).
                   divFloor: a nonzero remainder of the divisor's other sign
                   takes 1 from the quotient, branch-free: t = (r ^ b) >> 63,
                   0 when r is (cmovz), added. *)
                let d = Ir.integer_number destination and a = Ir.integer_number dividend and b = Ir.integer_number divisor in
                emit (into_fixed Register.Rax a);
                emit (instruction ~clobbers:[ Register.Rdx ] (fun _ -> Cqo));
                emit (instruction ~uses:[ b ] ~clobbers:[ Register.Rax; Register.Rdx ] (fun m -> Idiv (m b)));
                if floored then begin
                  let t = temporary () in
                  let fixed = Register.[ Rax; Rdx ] in
                  emit (instruction ~defs:[ t ] ~clobbers:fixed (fun m -> Mov_rr (m t, Register.Rdx)));
                  emit (instruction ~uses:[ t; b ] ~defs:[ t ] ~clobbers:fixed (fun m -> Alu_rr (Xor, m t, m b)));
                  emit (instruction ~uses:[ t ] ~defs:[ t ] ~clobbers:fixed (fun m -> Shift_ri (Sar, m t, 63)));
                  emit (instruction ~clobbers:fixed (fun _ -> Test_rr (Register.Rdx, Register.Rdx)));
                  emit (instruction ~uses:[ t ] ~defs:[ t ] ~clobbers:fixed (fun m -> Cmov (E, m t, Register.Rdx)));
                  emit (instruction ~uses:[ t ] ~clobbers:fixed (fun m -> Alu_rr (Add, Register.Rax, m t)))
                end;
                emit (instruction ~defs:[ d ] ~fixed_source:(d, Register.Rax) (fun m -> Mov_rr (m d, Register.Rax)))
            | Absolute (d, a) ->
                (* d = -a, then a where -a is negative (a positive): cmovl. *)
                let d = Ir.integer_number d and a = Ir.integer_number a in
                if d = a then failwith "x86 bug: an absolute value written over its operand";
                emit (move d a);
                emit (instruction ~uses:[ d ] ~defs:[ d ] (fun m -> Neg (m d)));
                emit (instruction ~uses:[ d; a ] ~defs:[ d ] (fun m -> Cmov (L, m d, m a)))
            | Wrapped_product (d, a, b) ->
                let d = Ir.integer_number d in
                emit (move d (Ir.integer_number a));
                (match operand b with
                 | Virtual r -> emit (instruction ~uses:[ d; r ] ~defs:[ d ] (fun m -> Imul32_rr (m d, m r)))
                 | Immediate n -> emit (instruction ~uses:[ d ] ~defs:[ d ] (fun m -> Imul32_rri (m d, m d, n))));
                emit (sign_extended d)
            | Low_word (d, a) -> let d = Ir.integer_number d and a = Ir.integer_number a in emit (instruction ~uses:[ a ] ~defs:[ d ] (fun m -> Movsxd (m d, m a)))
            | Integer_of_boolean (d, b) -> emit (move (Ir.integer_number d) (Ir.boolean_number b))
            | Integer_select { destination; test; yes; no } ->
                let d = Ir.integer_number destination and t = Ir.boolean_number test and y = Ir.integer_number yes in
                emit (move d (Ir.integer_number no));
                emit (instruction ~uses:[ t ] (fun m -> Test_rr (m t, m t)));
                emit (instruction ~uses:[ d; y ] ~defs:[ d ] (fun m -> Cmov (Ne, m d, m y)))
            | Compare (d, c, a, b) ->
                let d = Ir.boolean_number d in
                emit (compare_instruction (Ir.integer_number a) (operand b));
                emit (instruction ~defs:[ d ] (fun m -> Setcc (jump_condition c, m d)));
                emit (instruction ~uses:[ d ] ~defs:[ d ] (fun m -> Movzx_r32_r8 (m d, m d)))
            | Boolean_constant (d, v) -> let d = Ir.boolean_number d in emit (instruction ~defs:[ d ] (fun m -> Mov_r32_imm (m d, if v then 1l else 0l)))
            | Boolean_move (d, s) -> emit (move (Ir.boolean_number d) (Ir.boolean_number s))
            | Boolean_not (d, a) ->
                let d = Ir.boolean_number d in
                emit (move d (Ir.boolean_number a));
                emit (instruction ~uses:[ d ] ~defs:[ d ] (fun m -> Alu_ri (Xor, m d, 1l)))
            | Boolean_and (d, a, b) | Boolean_or (d, a, b) | Boolean_equal (d, a, b) ->
                let op = match i with Boolean_and _ -> And | Boolean_or _ -> Or | _ -> Xor in
                let d = Ir.boolean_number d and b = Ir.boolean_number b in
                emit (move d (Ir.boolean_number a));
                emit (instruction ~uses:[ d; b ] ~defs:[ d ] (fun m -> Alu_rr (op, m d, m b)));
                (match i with Boolean_equal _ -> emit (instruction ~uses:[ d ] ~defs:[ d ] (fun m -> Alu_ri (Xor, m d, 1l))) | _ -> ())
            | Boolean_select { destination; test; yes; no } ->
                let d = Ir.boolean_number destination and t = Ir.boolean_number test and y = Ir.boolean_number yes in
                emit (move d (Ir.boolean_number no));
                emit (instruction ~uses:[ t ] (fun m -> Test_rr (m t, m t)));
                emit (instruction ~uses:[ d; y ] ~defs:[ d ] (fun m -> Cmov (Ne, m d, m y)))
            | Trap_if (check, stub) -> (
                let target = stub_label stub in
                let range_tested v =
                  let t = temporary () in
                  emit (instruction ~uses:[ v ] ~defs:[ t ] (fun m -> Lea (m t, Memory { base = Some (m v); index = Some (range_offset, 1); displacement = 0l })));
                  emit (instruction ~uses:[ t ] (fun m -> Alu_rr (Cmp, m t, range_span)));
                  emit (fixed (Jcc (A, target)))
                in
                match check with
                | Converted_outside { value; integer_type } ->
                    (* The range test, then the value into rdi for the stub to
                       print (a mov leaves the flags), then the branch. *)
                    let v = Ir.integer_number value and t = temporary () in
                    (match integer_type with
                     | I32 ->
                         emit (instruction ~uses:[ v ] ~defs:[ t ] (fun m -> Movsxd (m t, m v)));
                         emit (instruction ~uses:[ t; v ] (fun m -> Alu_rr (Cmp, m t, m v)));
                         emit (into_fixed Register.Rdi v);
                         emit (fixed (Jcc (Ne, target)))
                     | I64 ->
                         emit (instruction ~uses:[ v ] ~defs:[ t ] (fun m -> Lea (m t, Memory { base = Some (m v); index = Some (range_offset, 1); displacement = 0l })));
                         emit (instruction ~uses:[ t ] (fun m -> Alu_rr (Cmp, m t, range_span)));
                         emit (into_fixed Register.Rdi v);
                         emit (fixed (Jcc (A, target))))
                | Converted_number_outside { value; truncated; integer_type } ->
                    (* The truncated integer's double against the number (a
                       fraction unequal), then the range, which NaN and the
                       infinities fail too (cvttsd2si gives them 2^63's
                       bits); each branch with the number's bits in rdi (a
                       movq leaves the flags) for the stub to write. *)
                    let v = Ir.double_number value and n = Ir.integer_number truncated in
                    let back = double_temporary () and t = temporary () in
                    emit (instruction ~uses:[ n ] ~defs:[ back ] (fun m -> Cvtsi2sd (m back, m n)));
                    emit (instruction ~uses:[ back; v ] (fun m -> Float_rr (Ucomisd, m back, m v)));
                    emit (into_fixed_word Register.Rdi v);
                    emit (fixed (Jcc (Ne, target)));
                    (match integer_type with
                     | I32 ->
                         emit (instruction ~uses:[ n ] ~defs:[ t ] (fun m -> Movsxd (m t, m n)));
                         emit (instruction ~uses:[ t; n ] (fun m -> Alu_rr (Cmp, m t, m n)));
                         emit (into_fixed_word Register.Rdi v);
                         emit (fixed (Jcc (Ne, target)))
                     | I64 ->
                         emit (instruction ~uses:[ n ] ~defs:[ t ] (fun m -> Lea (m t, Memory { base = Some (m n); index = Some (range_offset, 1); displacement = 0l })));
                         emit (instruction ~uses:[ t ] (fun m -> Alu_rr (Cmp, m t, range_span)));
                         emit (into_fixed_word Register.Rdi v);
                         emit (fixed (Jcc (A, target))))
                | Item_outside { index; array; stored } ->
                    let i = Ir.integer_number index and a = Ir.reference_number array and t = temporary () in
                    emit (instruction ~uses:[ a ] ~defs:[ t ] (fun m -> Load (m t, X86_instr.at ~displacement:8l (m a))));
                    emit (instruction ~uses:[ i; t ] (fun m -> Alu_rr (Cmp, m i, m t)));
                    emit (fixed (Jcc ((if stored then A else Ae), target)))
                | Outside (v, I64) -> range_tested (Ir.integer_number v)
                | Outside (v, I32) ->
                    let v = Ir.integer_number v and t = temporary () in
                    emit (instruction ~uses:[ v ] ~defs:[ t ] (fun m -> Movsxd (m t, m v)));
                    emit (instruction ~uses:[ t; v ] (fun m -> Alu_rr (Cmp, m t, m v)));
                    emit (fixed (Jcc (Ne, target)))
                | Product_outside { product; left; right } ->
                    let p = Ir.integer_number product and l = Ir.integer_number left in
                    (match right with
                     | Immediate n -> emit (instruction ~uses:[ l ] ~defs:[ p ] (fun m -> Imul_rri (m p, m l, n)))
                     | Register _ -> two_address emit ~temporary ~commutative:true p l (operand right) multiplied);
                    emit (fixed (Jcc (O, target)));
                    range_tested p
                | Zero v ->
                    let v = Ir.integer_number v in
                    emit (instruction ~uses:[ v ] (fun m -> Test_rr (m v, m v)));
                    emit (fixed (Jcc (E, target))))
            | Print_integer v ->
                let v = Ir.integer_number v in
                emit (into_fixed Register.Rdi v);
                emit (fixed (Call "rt.print_i64"))
            | Print_boolean v ->
                let v = Ir.boolean_number v in
                emit (into_fixed Register.Rdi v);
                emit (fixed (Call "rt.print_boolean"))
            | Print_text s ->
                let l = text_label s in
                emit (instruction ~clobbers:[ Register.Rsi ] (fun _ -> Lea (Register.Rsi, Rip_label l)));
                emit (instruction ~clobbers:[ Register.Rdx ] (fun _ -> Mov_r32_imm (Register.Rdx, Int32.of_int (String.length s))));
                emit (fixed (Call "rt.write_text"))
            | Text_constant (d, s) ->
                let d = Ir.reference_number d and l = string_label s in
                emit (instruction ~defs:[ d ] (fun m -> Lea (m d, Rip_label l)))
            | Reference_move (d, s) -> emit (move (Ir.reference_number d) (Ir.reference_number s))
            | Print_string v ->
                let v = Ir.reference_number v in
                emit (into_fixed Register.Rdi v);
                emit (fixed (Call "rt.print_string"))
            | Concatenated (d, a, b) -> runtime_call emit "rt.concat" [ Ir.reference_number a; Ir.reference_number b ] (Ir.reference_number d)
            | Text_appended (d, s, x) -> runtime_call emit "rt.append" [ Ir.reference_number s; Ir.reference_number x ] (Ir.reference_number d)
            | Integer_text (d, a) -> runtime_call emit "rt.integer_text" [ Ir.integer_number a ] (Ir.reference_number d)
            | Boolean_text (d, a) -> runtime_call emit "rt.boolean_text" [ Ir.boolean_number a ] (Ir.reference_number d)
            | Texts_equal (d, a, b) -> runtime_call emit "rt.strings_equal" [ Ir.reference_number a; Ir.reference_number b ] (Ir.boolean_number d)
            | Text_order (d, a, b) -> runtime_call emit "rt.string_order" [ Ir.reference_number a; Ir.reference_number b ] (Ir.integer_number d)
            | Text_length (d, s) ->
                let d = Ir.integer_number d and s = Ir.reference_number s in
                emit (instruction ~uses:[ s ] ~defs:[ d ] (fun m -> Load (m d, X86_instr.at (m s))))
            | Array_new { destination; count; layout } ->
                let c = temporary () and w = temporary () in
                emit (instruction ~defs:[ c ] (fun m -> Mov_r32_imm (m c, Int32.of_int count)));
                emit (instruction ~defs:[ w ] (fun m -> Mov_r32_imm (m w, Int32.of_int (Ir.item_width layout))));
                runtime_call emit "rt.array_new" [ c; w ] (Ir.reference_number destination)
            | Array_length (d, a) ->
                let d = Ir.integer_number d and a = Ir.reference_number a in
                emit (instruction ~uses:[ a ] ~defs:[ d ] (fun m -> Load (m d, X86_instr.at ~displacement:8l (m a))))
            | Items_address (d, a) ->
                let d = Ir.integer_number d and a = Ir.reference_number a in
                emit (instruction ~uses:[ a ] ~defs:[ d ] (fun m -> Load (m d, X86_instr.at (m a))))
            | Item_load { destination; items; index; layout } ->
                let d = Ir.register_number destination and items = Ir.integer_number items and i = Ir.integer_number index in
                (match layout with
                 | Word -> emit (instruction ~uses:[ items; i ] ~defs:[ d ] (fun m -> load_word d (m d) (Memory { base = Some (m items); index = Some (m i, 8); displacement = 0l })))
                 | Byte -> emit (instruction ~uses:[ items; i ] ~defs:[ d ] (fun m -> Load_byte (m d, Memory { base = Some (m items); index = Some (m i, 1); displacement = 0l }))))
            | Item_store { items; index; value; layout } ->
                let items = Ir.integer_number items and i = Ir.integer_number index and v = Ir.register_number value in
                (* At most two virtual registers an instruction (the header): the
                   item's address first, then the store through it. *)
                let address = temporary () in
                emit
                  (instruction ~uses:[ items; i ] ~defs:[ address ] (fun m ->
                       Lea (m address, Memory { base = Some (m items); index = Some (m i, Ir.item_width layout); displacement = 0l })));
                (match layout with
                 | Word -> emit (instruction ~uses:[ address; v ] (fun m -> store_word v (X86_instr.at (m address)) (m v)))
                 | Byte -> emit (instruction ~uses:[ address; v ] (fun m -> Store_byte (X86_instr.at (m address), m v))))
            | Array_push { array; value; layout } ->
                let w = temporary () and ignored = temporary () in
                emit (instruction ~defs:[ w ] (fun m -> Mov_r32_imm (m w, Int32.of_int (Ir.item_width layout))));
                let v = Ir.register_number value in
                let v =
                  if is_double v then begin
                    let g = temporary () in
                    emit (instruction ~uses:[ v ] ~defs:[ g ] (fun m -> Movq_of_xmm (m g, m v)));
                    g
                  end
                  else v
                in
                runtime_call emit "rt.array_push" [ Ir.reference_number array; v; w ] ignored
            | Array_join (d, a, s) -> runtime_call emit "rt.join" [ Ir.reference_number a; Ir.reference_number s ] (Ir.reference_number d)
            | Program_arguments d -> runtime_call emit "rt.arguments" [] (Ir.reference_number d)
            | Number_of_text (d, s) -> runtime_call emit "rt.number_of_text" [ Ir.reference_number s ] (Ir.integer_number d)
            | Text_slice (d, s, a, b) -> runtime_call emit "rt.slice" [ Ir.reference_number s; Ir.integer_number a; Ir.integer_number b ] (Ir.reference_number d)
            | Reference_select { destination; test; yes; no } ->
                let d = Ir.reference_number destination and t = Ir.boolean_number test and y = Ir.reference_number yes in
                emit (move d (Ir.reference_number no));
                emit (instruction ~uses:[ t ] (fun m -> Test_rr (m t, m t)));
                emit (instruction ~uses:[ d; y ] ~defs:[ d ] (fun m -> Cmov (Ne, m d, m y)))
            | Parameter (d, index) -> (
                let d = Ir.register_number d in
                match List.nth_opt argument_registers index with
                | Some a -> emit (of_fixed_word d a)
                | None ->
                    let at = Int32.of_int (16 + (8 * (index - List.length argument_registers))) in
                    emit (instruction ~defs:[ d ] (fun m -> load_word d (m d) (X86_instr.at ~displacement:at Register.Rbp))))
            | Call { callee; arguments; result } ->
                let arguments = Long_lists.map Ir.register_number arguments in
                let in_registers = List.filteri (fun k _ -> k < List.length argument_registers) arguments in
                let on_stack = List.filteri (fun k _ -> k >= List.length argument_registers) arguments in
                outgoing := max !outgoing (List.length on_stack);
                List.iteri
                  (fun k v -> emit (instruction ~uses:[ v ] (fun m -> store_word v (X86_instr.at ~displacement:(Int32.of_int (8 * k)) Register.Rsp) (m v))))
                  on_stack;
                List.iteri (fun k v -> emit (into_fixed_word (List.nth argument_registers k) v)) in_registers;
                emit (instruction ~is_call:true (fun _ -> Call callee));
                Option.iter
                  (fun d ->
                    emit (of_fixed_word (Ir.register_number d) Register.Rax))
                  result
            | Global_load (d, label) -> let d = Ir.register_number d in emit (instruction ~defs:[ d ] (fun m -> load_word d (m d) (Rip_label label)))
            | Global_store (label, v) -> let v = Ir.register_number v in emit (instruction ~uses:[ v ] (fun m -> store_word v (Rip_label label) (m v)))
            | Double_constant (d, bits) ->
                let d = Ir.double_number d in
                if bits = 0L then emit (instruction ~defs:[ d ] (fun m -> Float_rr (Xorpd, m d, m d)))
                else
                  let l = double_label bits in
                  emit (instruction ~defs:[ d ] (fun m -> Movsd_load (m d, Rip_label l)))
            | Double_move (d, s) -> let d = Ir.double_number d and s = Ir.double_number s in emit (instruction ~uses:[ s ] ~defs:[ d ] ~move:(d, s) (fun m -> Movapd_rr (m d, m s)))
            | Double_arithmetic (op, d, a, b) ->
                (* Two-address, as an integer's: movapd d, a; op d, b (b in a
                   temporary first when it is d and a isn't, unless the op
                   commutes). *)
                let d = Ir.double_number d and a = Ir.double_number a and b = Ir.double_number b in
                let sse = match op with Double_add -> Addsd | Double_subtract -> Subsd | Double_multiply -> Mulsd | Double_divide -> Divsd in
                let commutative = (match op with Double_add | Double_multiply -> true | Double_subtract | Double_divide -> false) in
                let operated d b = instruction ~uses:[ d; b ] ~defs:[ d ] (fun m -> Float_rr (sse, m d, m b)) in
                let double_move d s = instruction ~uses:[ s ] ~defs:[ d ] ~move:(d, s) (fun m -> Movapd_rr (m d, m s)) in
                if b = d && a <> d then begin
                  if commutative then emit (operated d a)
                  else begin
                    let t = double_temporary () in
                    emit (double_move t a);
                    emit (operated t b);
                    emit (double_move d t)
                  end
                end
                else begin
                  emit (double_move d a);
                  emit (operated d b)
                end
            | Double_negated (d, a) ->
                (* The sign bit flipped by xorpd with -0's bits, so 0 gives -0. *)
                let d = Ir.double_number d and a = Ir.double_number a in
                if d = a then failwith "x86 bug: a negation written over its operand";
                let mask = double_temporary () and l = double_label Int64.min_int in
                emit (instruction ~defs:[ mask ] (fun m -> Movsd_load (m mask, Rip_label l)));
                emit (instruction ~uses:[ a ] ~defs:[ d ] ~move:(d, a) (fun m -> Movapd_rr (m d, m a)));
                emit (instruction ~uses:[ d; mask ] ~defs:[ d ] (fun m -> Float_rr (Xorpd, m d, m mask)))
            | Double_compare (d, c, a, b) -> (
                (* ucomisd: an unordered pair (a NaN) sets ZF, PF and CF, so
                   a < b is seta after ucomisd b, a (CF and ZF clear) and <=
                   setae; both false for NaN. === is sete and setnp; !== setne
                   or setp. *)
                let d = Ir.boolean_number d and a = Ir.double_number a and b = Ir.double_number b in
                let ucomisd x y = instruction ~uses:[ x; y ] (fun m -> Float_rr (Ucomisd, m x, m y)) in
                let set c r = emit (instruction ~defs:[ r ] (fun m -> Setcc (c, m r))); emit (instruction ~uses:[ r ] ~defs:[ r ] (fun m -> Movzx_r32_r8 (m r, m r))) in
                let both c1 c2 op = let t = temporary () in emit (ucomisd a b); set c1 d; set c2 t; emit (instruction ~uses:[ d; t ] ~defs:[ d ] (fun m -> Alu32_rr (op, m d, m t))) in
                match c with
                | Less -> emit (ucomisd b a); set A d
                | Less_or_equal -> emit (ucomisd b a); set Ae d
                | Greater -> emit (ucomisd a b); set A d
                | Greater_or_equal -> emit (ucomisd a b); set Ae d
                | Equal -> both E Np And
                | Unequal -> both Ne P Or
                | Below | Below_or_equal | Above | Above_or_equal -> failwith "x86 bug: an unsigned comparison of doubles")
            | Double_truth (d, a) ->
                (* a against 0: ZF set for 0, -0 and NaN (unordered), so setne. *)
                let d = Ir.boolean_number d and a = Ir.double_number a and zero = double_temporary () in
                emit (instruction ~defs:[ zero ] (fun m -> Float_rr (Xorpd, m zero, m zero)));
                emit (instruction ~uses:[ a; zero ] (fun m -> Float_rr (Ucomisd, m a, m zero)));
                emit (instruction ~defs:[ d ] (fun m -> Setcc (Ne, m d)));
                emit (instruction ~uses:[ d ] ~defs:[ d ] (fun m -> Movzx_r32_r8 (m d, m d)))
            | Double_of_integer (d, a) ->
                let d = Ir.double_number d and a = Ir.integer_number a in
                emit (instruction ~uses:[ a ] ~defs:[ d ] (fun m -> Cvtsi2sd (m d, m a)))
            | Word_bitwise (op, d, a, b) -> (
                let d = Ir.integer_number d in
                let b =
                  (* d = a op d: b kept in a temporary before d is written. *)
                  match operand b with
                  | Virtual r when r = d && Ir.integer_number a <> d ->
                      let t = temporary () in
                      emit (move t d);
                      Virtual t
                  | b -> b
                in
                emit (move d (Ir.integer_number a));
                let shift s =
                  match b with
                  | Virtual r ->
                      emit (into_fixed Register.Rcx r);
                      emit (instruction ~uses:[ d ] ~defs:[ d ] (fun m -> Shift_cl (s, m d)))
                  | Immediate n ->
                      let count = Int32.to_int n land 63 in
                      if count <> 0 then emit (instruction ~uses:[ d ] ~defs:[ d ] (fun m -> Shift_ri (s, m d, count)))
                in
                match op with
                | Word_and -> emit (alu And d b)
                | Word_or -> emit (alu Or d b)
                | Word_shift_left -> shift Shl
                | Word_shift_right -> shift Shr
                | Word_shift_right_signed -> shift Sar)
            | High_product (d, a, b) ->
                (* mul: rdx:rax = rax * b, unsigned; the high half in rdx. *)
                let d = Ir.integer_number d and a = Ir.integer_number a and b = Ir.integer_number b in
                emit (into_fixed Register.Rax a);
                emit (instruction ~uses:[ b ] ~clobbers:[ Register.Rax; Register.Rdx ] (fun m -> Mul (m b)));
                emit (instruction ~defs:[ d ] ~fixed_source:(d, Register.Rdx) (fun m -> Mov_rr (m d, Register.Rdx)))
            | Table_word { destination; label; index; word } ->
                (* At most two virtual registers an instruction: the table's
                   address, 2 index, then the entry's address, then the word. *)
                let d = Ir.integer_number destination and i = Ir.integer_number index in
                let base = temporary () and at = temporary () in
                emit (instruction ~defs:[ base ] (fun m -> Lea (m base, Rip_label label)));
                emit (instruction ~uses:[ i ] ~defs:[ at ] (fun m -> Lea (m at, Memory { base = Some (m i); index = Some (m i, 1); displacement = 0l })));
                emit (instruction ~uses:[ base; at ] ~defs:[ at ] (fun m -> Lea (m at, Memory { base = Some (m base); index = Some (m at, 8); displacement = 0l })));
                emit (instruction ~uses:[ at ] ~defs:[ d ] (fun m -> Load (m d, X86_instr.at ~displacement:(Int32.of_int (8 * word)) (m at))))
            | Integer_of_double (d, a) ->
                let d = Ir.integer_number d and a = Ir.double_number a in
                emit (instruction ~uses:[ a ] ~defs:[ d ] (fun m -> Cvttsd2si (m d, m a)))
            | Double_bits (d, a) ->
                let d = Ir.integer_number d and a = Ir.double_number a in
                emit (instruction ~uses:[ a ] ~defs:[ d ] (fun m -> Movq_of_xmm (m d, m a)))
            | Double_of_bits (d, a) ->
                let d = Ir.double_number d and a = Ir.integer_number a in
                emit (instruction ~uses:[ a ] ~defs:[ d ] (fun m -> Movq_to_xmm (m d, m a)))
            | Double_sqrt (d, a) ->
                let d = Ir.double_number d and a = Ir.double_number a in
                emit (instruction ~uses:[ a ] ~defs:[ d ] (fun m -> Float_rr (Sqrtsd, m d, m a)))
            | Text_shared s ->
                emit (into_fixed Register.Rdi (Ir.reference_number s));
                emit (fixed (Call "rt.text_shared"))
            | Text_dropped s ->
                emit (into_fixed Register.Rdi (Ir.reference_number s));
                emit (fixed (Call "rt.text_dropped"))
            | Double_remainder (d, a, b) ->
                (* rt.remainder, its doubles' bits in rdi and rsi, its answer's in rax. *)
                emit (into_fixed_word Register.Rdi (Ir.double_number a));
                emit (into_fixed_word Register.Rsi (Ir.double_number b));
                emit (instruction ~is_call:true (fun _ -> Call "rt.remainder"));
                emit (of_fixed_word (Ir.double_number d) Register.Rax))
          b.instructions;
        let jump_unless_next l = if following <> Some l then emit (fixed (Jmp (block_label l))) in
        let successors =
          match b.terminator with
          | Jump l -> jump_unless_next l; [ block_label l ]
          | Exit -> emit (fixed (Jmp "rt.exit")); []
          | Return value ->
              Option.iter
                (fun v -> emit (into_fixed_word Register.Rax (Ir.register_number v)))
                value;
              if following <> None then emit (fixed (Jmp (return_label part)));
              []
          | Branch (t, yes, no) ->
              let c =
                match fused with
                | Some (c, a, s) -> emit (compare_instruction a (operand s)); c
                | None -> let t = Ir.boolean_number t in emit (instruction ~uses:[ t ] (fun m -> Test_rr (m t, m t))); Ne
              in
              if following = Some yes then emit (fixed (Jcc (inverted c, block_label no)))
              else begin
                emit (fixed (Jcc (c, block_label yes)));
                jump_unless_next no
              end;
              [ block_label yes; block_label no ]
        in
        select_blocks ({ label = block_label b.label; depth = b.depth; code = List.rev !code; successors } :: acc) rest
  in
  let blocks = select_blocks [] placed in
  let stubs =
    Long_lists.concat_map
      (fun (s : Ir.stub) ->
        match s.value_after with
        | None ->
            let message = text_label (s.message ^ "\n") in
            Assembly.
              [
                Label (stub_label s);
                Instruction (Lea (Register.Rsi, Rip_label message));
                Instruction (Mov_r32_imm (Register.Rdx, Int32.of_int (String.length s.message + 1)));
                Instruction (Jmp "rt.trap");
              ]
        | Some after when s.prints_number ->
            (* A number's conversion: its bits in rdi (its check moved them
               there), its text made by rt.number_text, then written between
               the message's two parts by rt.trap_string. *)
            let before = text_label s.message and after_label = text_label (after ^ "\n") in
            Assembly.
              [
                Label (stub_label s);
                Instruction (Call Number_text.name);
                Instruction (Mov_rr (Register.Rdi, Register.Rax));
                Instruction (Lea (Register.Rsi, Rip_label before));
                Instruction (Mov_r32_imm (Register.Rdx, Int32.of_int (String.length s.message)));
                Instruction (Lea (Register.R8, Rip_label after_label));
                Instruction (Mov_r32_imm (Register.R9, Int32.of_int (String.length after + 1)));
                Instruction (Jmp "rt.trap_string");
              ]
        | Some after ->
            (* A conversion's stub: the value is in rdi (its check moved it
               there), printed between the message's two parts. *)
            let before = text_label s.message and after_label = text_label (after ^ "\n") in
            Assembly.
              [
                Label (stub_label s);
                Instruction (Lea (Register.Rsi, Rip_label before));
                Instruction (Mov_r32_imm (Register.Rdx, Int32.of_int (String.length s.message)));
                Instruction (Lea (Register.R8, Rip_label after_label));
                Instruction (Mov_r32_imm (Register.R9, Int32.of_int (String.length after + 1)));
                Instruction (Jmp "rt.trap_value");
              ])
      graph.stubs
  in
  let stub_traps = Long_lists.map (fun (s : Ir.stub) -> (stub_label s, s)) graph.stubs in
  { blocks; stubs; texts = List.rev !texts; registers = !next; outgoing = !outgoing; stub_traps; unplaced_stubs; doubles }
