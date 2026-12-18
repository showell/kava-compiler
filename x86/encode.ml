(* One instruction's bytes (X86_instr's forms), as the Intel manual
   encodes them and as GNU as assembles the same text (the as/objdump
   check, scripts/x86_encodings.shale). A rel32 to a label is left 0, with
   a fixup Assembly patches: the label's place less the instruction's end
   (no form here writes an immediate after a rel32).

   ModRM and SIB, the corner cases: a base of rsp or r12 (low bits 100)
   needs a SIB byte; a base of rbp or r13 (low bits 101) with mode 00 would
   mean rip or no base, so it takes a disp8 of 0; no base with an index is
   mode 00, SIB base 101, and a disp32. *)

open X86_instr

(* A rel32 at byte [at] of the instruction, to [label]. *)
type fixup = { at : int; label : string }

type encoded = { bytes : string; fixups : fixup list }

let fits_int8 (n : int32) : bool = Int32.compare n (-128l) >= 0 && Int32.compare n 127l <= 0

let add_int32 b (n : int32) = Buffer.add_int32_le b n

let rex ~w ~r ~x ~b : int =
  0x40 lor (if w then 8 else 0) lor (if r then 4 else 0) lor (if x then 2 else 0) lor if b then 1 else 0

let scale_bits = function
  | 1 -> 0
  | 2 -> 1
  | 4 -> 2
  | 8 -> 3
  | n -> invalid_arg (Printf.sprintf "Encode: a scale of %d (1, 2, 4 or 8)" n)

(* The r/m operand of a ModRM form: a register, or memory. *)
type rm = Direct of Register.t | Indirect of address

(* Writes a ModRM form: the REX prefix when one is needed ([w], or any
   extended register, or [byte_rex]: a byte register that needs one),
   [opcode], ModRM with [reg] (a register's number, or an opcode's /n), then
   SIB and the displacement. A mandatory [prefix] (SSE's F2 or 66) comes
   first, before the REX prefix. *)
let modrm_form ?(byte_rex = false) ?prefix b fixups ~w ~(opcode : int list) ~(reg : int) (operand : rm) =
  Option.iter (fun p -> Buffer.add_char b (Char.chr p)) prefix;
  let r = reg >= 8 in
  let x, base_extended =
    match operand with
    | Direct d -> (false, Register.is_extended d)
    | Indirect (Rip_label _) -> (false, false)
    | Indirect (Memory m) ->
        ( (match m.index with Some (i, _) -> Register.is_extended i | None -> false),
          match m.base with Some d -> Register.is_extended d | None -> false )
  in
  if w || r || x || base_extended || byte_rex then Buffer.add_char b (Char.chr (rex ~w ~r ~x ~b:base_extended));
  List.iter (fun byte -> Buffer.add_char b (Char.chr byte)) opcode;
  let modrm mode rm = Buffer.add_char b (Char.chr ((mode lsl 6) lor ((reg land 7) lsl 3) lor rm)) in
  match operand with
  | Direct d -> modrm 3 (Register.low_bits d)
  | Indirect (Rip_label label) ->
      modrm 0 5;
      fixups := { at = Buffer.length b; label } :: !fixups;
      add_int32 b 0l
  | Indirect (Memory { base = None; index = None; _ }) -> invalid_arg "Encode: a memory operand with no base and no index"
  | Indirect (Memory { base = None; index = Some (i, scale); displacement }) ->
      if i = Register.Rsp then invalid_arg "Encode: rsp as an index";
      modrm 0 4;
      Buffer.add_char b (Char.chr ((scale_bits scale lsl 6) lor (Register.low_bits i lsl 3) lor 5));
      add_int32 b displacement
  | Indirect (Memory { base = Some base; index; displacement }) ->
      let needs_sib : bool = index <> None || Register.low_bits base = 4 in
      let mode = if displacement = 0l && Register.low_bits base <> 5 then 0 else if fits_int8 displacement then 1 else 2 in
      modrm mode (if needs_sib then 4 else Register.low_bits base);
      (if needs_sib then
         let index_bits, scale =
           match index with
           | Some (i, scale) ->
               if i = Register.Rsp then invalid_arg "Encode: rsp as an index";
               (Register.low_bits i, scale)
           | None -> (4, 1)
         in
         Buffer.add_char b (Char.chr ((scale_bits scale lsl 6) lor (index_bits lsl 3) lor Register.low_bits base)));
      if mode = 1 then Buffer.add_char b (Char.chr (Int32.to_int displacement land 0xFF))
      else if mode = 2 then add_int32 b displacement

(* A one-byte opcode plus the register's low bits, with REX.B (and REX.W
   when [w]) as needed. *)
let plus_register b ~w opcode r =
  if w || Register.is_extended r then Buffer.add_char b (Char.chr (rex ~w ~r:false ~x:false ~b:(Register.is_extended r)));
  Buffer.add_char b (Char.chr (opcode + Register.low_bits r))

let rel32 b fixups ~(opcode : int list) label =
  List.iter (fun byte -> Buffer.add_char b (Char.chr byte)) opcode;
  fixups := { at = Buffer.length b; label } :: !fixups;
  add_int32 b 0l

(* An ALU operation with an immediate, 64 bits when [w] (Alu_ri, Alu32_ri):
   83 /n ib when it fits a byte, else rax's accumulator form, else 81 /n id. *)
let alu_immediate b fixups ~w op r n =
  if fits_int8 n then begin
    modrm_form b fixups ~w ~opcode:[ 0x83 ] ~reg:(alu_number op) (Direct r);
    Buffer.add_char b (Char.chr (Int32.to_int n land 0xFF))
  end
  else if r = Register.Rax then begin
    if w then Buffer.add_char b (Char.chr (rex ~w:true ~r:false ~x:false ~b:false));
    Buffer.add_char b (Char.chr ((alu_number op * 8) + 5));
    add_int32 b n
  end
  else begin
    modrm_form b fixups ~w ~opcode:[ 0x81 ] ~reg:(alu_number op) (Direct r);
    add_int32 b n
  end

(* imul dst, src, n: 6B /r ib when n fits a byte, else 69 /r id. *)
let multiply_immediate b fixups ~w dst src n =
  if fits_int8 n then begin
    modrm_form b fixups ~w ~opcode:[ 0x6B ] ~reg:(Register.number dst) (Direct src);
    Buffer.add_char b (Char.chr (Int32.to_int n land 0xFF))
  end
  else begin
    modrm_form b fixups ~w ~opcode:[ 0x69 ] ~reg:(Register.number dst) (Direct src);
    add_int32 b n
  end

(* A shift by an immediate: D1 /n for 1 (as GNU as writes it), else C1 /n ib. *)
let shift_immediate b fixups ~w ~bits s r n =
  if n < 1 || n >= bits then invalid_arg (Printf.sprintf "Encode: a shift by %d (1 to %d)" n (bits - 1));
  if n = 1 then modrm_form b fixups ~w ~opcode:[ 0xD1 ] ~reg:(shift_number s) (Direct r)
  else begin
    modrm_form b fixups ~w ~opcode:[ 0xC1 ] ~reg:(shift_number s) (Direct r);
    Buffer.add_char b (Char.chr n)
  end

(* Each register an instruction names, with whether its form wants an
   xmm (the float class) there; Encode refuses a register of the other
   class, since one number encodes both. *)
let operands (i : X86_instr.t) : (Register.t * bool) list =
  let gp r = (r, false) and xmm r = (r, true) in
  let in_address = function Memory { base; index; _ } -> List.filter_map Fun.id [ base; Option.map fst index ] | Rip_label _ -> [] in
  let addressed rest a = List.rev_append (List.rev_map gp (in_address a)) rest in
  match i with
  | Movapd_rr (d, s) | Float_rr (_, d, s) -> [ xmm d; xmm s ]
  | Movsd_load (x, a) | Movsd_store (a, x) -> addressed [ xmm x ] a
  | Cvtsi2sd (x, r) | Movq_to_xmm (x, r) | Cvttsd2si (r, x) | Movq_of_xmm (r, x) -> [ xmm x; gp r ]
  | Mov_r32_imm (r, _) | Mov_r64_simm (r, _) | Movabs (r, _) | Alu_ri (_, r, _) | Alu32_ri (_, r, _) | Neg r | Neg32 r | Not32 r
  | Shift_cl (_, r) | Shift32_cl (_, r) | Shift_ri (_, r, _) | Shift32_ri (_, r, _) | Idiv r | Mul r | Setcc (_, r) | Push r | Pop r -> [ gp r ]
  | Mov_rr (d, s) | Alu_rr (_, d, s) | Imul_rr (d, s) | Imul_rri (d, s, _) | Alu32_rr (_, d, s) | Imul32_rr (d, s) | Imul32_rri (d, s, _)
  | Test_rr (d, s) | Movsxd (d, s) | Mov32_rr (d, s) | Movzx_r32_r8 (d, s) | Cmov (_, d, s) -> [ gp d; gp s ]
  | Load (r, a) | Store (a, r) | Lea (r, a) | Load_byte (r, a) | Store_byte (a, r) -> addressed [ gp r ] a
  | Fld_m64 a | Fstp_m64 a -> addressed [] a
  | Cqo | Call _ | Jmp _ | Jcc _ | Ret | Syscall | Fstp_top | Fprem | Fnstsw_ax -> []

let instruction (i : X86_instr.t) : encoded =
  List.iter
    (fun (r, wants_xmm) ->
      if Register.is_xmm r <> wants_xmm then
        invalid_arg (Printf.sprintf "Encode: %s where the form wants %s" (Register.name64 r) (if wants_xmm then "an xmm register" else "a general register")))
    (operands i);
  let b = Buffer.create 16 and fixups = ref [] in
  (match i with
   | Mov_r32_imm (r, n) -> plus_register b ~w:false 0xB8 r; add_int32 b n
   | Mov_r64_simm (r, n) -> modrm_form b fixups ~w:true ~opcode:[ 0xC7 ] ~reg:0 (Direct r); add_int32 b n
   | Movabs (r, n) -> plus_register b ~w:true 0xB8 r; Buffer.add_int64_le b n
   | Mov_rr (dst, src) -> modrm_form b fixups ~w:true ~opcode:[ 0x89 ] ~reg:(Register.number src) (Direct dst)
   | Load (r, a) -> modrm_form b fixups ~w:true ~opcode:[ 0x8B ] ~reg:(Register.number r) (Indirect a)
   | Store (a, r) -> modrm_form b fixups ~w:true ~opcode:[ 0x89 ] ~reg:(Register.number r) (Indirect a)
   | Lea (r, a) -> modrm_form b fixups ~w:true ~opcode:[ 0x8D ] ~reg:(Register.number r) (Indirect a)
   | Alu_rr (op, dst, src) -> modrm_form b fixups ~w:true ~opcode:[ (alu_number op * 8) + 1 ] ~reg:(Register.number src) (Direct dst)
   | Alu_ri (op, r, n) -> alu_immediate b fixups ~w:true op r n
   | Imul_rr (dst, src) -> modrm_form b fixups ~w:true ~opcode:[ 0x0F; 0xAF ] ~reg:(Register.number dst) (Direct src)
   | Imul_rri (dst, src, n) -> multiply_immediate b fixups ~w:true dst src n
   | Alu32_rr (op, dst, src) -> modrm_form b fixups ~w:false ~opcode:[ (alu_number op * 8) + 1 ] ~reg:(Register.number src) (Direct dst)
   | Alu32_ri (op, r, n) -> alu_immediate b fixups ~w:false op r n
   | Imul32_rr (dst, src) -> modrm_form b fixups ~w:false ~opcode:[ 0x0F; 0xAF ] ~reg:(Register.number dst) (Direct src)
   | Imul32_rri (dst, src, n) -> multiply_immediate b fixups ~w:false dst src n
   | Test_rr (a, c) -> modrm_form b fixups ~w:true ~opcode:[ 0x85 ] ~reg:(Register.number c) (Direct a)
   | Neg r -> modrm_form b fixups ~w:true ~opcode:[ 0xF7 ] ~reg:3 (Direct r)
   | Neg32 r -> modrm_form b fixups ~w:false ~opcode:[ 0xF7 ] ~reg:3 (Direct r)
   | Not32 r -> modrm_form b fixups ~w:false ~opcode:[ 0xF7 ] ~reg:2 (Direct r)
   | Shift_cl (s, r) -> modrm_form b fixups ~w:true ~opcode:[ 0xD3 ] ~reg:(shift_number s) (Direct r)
   | Shift32_cl (s, r) -> modrm_form b fixups ~w:false ~opcode:[ 0xD3 ] ~reg:(shift_number s) (Direct r)
   | Shift_ri (s, r, n) -> shift_immediate b fixups ~w:true ~bits:64 s r n
   | Shift32_ri (s, r, n) -> shift_immediate b fixups ~w:false ~bits:32 s r n
   | Cqo -> Buffer.add_string b "\x48\x99"
   | Idiv r -> modrm_form b fixups ~w:true ~opcode:[ 0xF7 ] ~reg:7 (Direct r)
   | Mul r -> modrm_form b fixups ~w:true ~opcode:[ 0xF7 ] ~reg:4 (Direct r)
   | Fld_m64 a -> modrm_form b fixups ~w:false ~opcode:[ 0xDD ] ~reg:0 (Indirect a)
   | Fstp_m64 a -> modrm_form b fixups ~w:false ~opcode:[ 0xDD ] ~reg:3 (Indirect a)
   | Fstp_top -> Buffer.add_string b "\xDD\xD8"
   | Fprem -> Buffer.add_string b "\xD9\xF8"
   | Fnstsw_ax -> Buffer.add_string b "\xDF\xE0"
   | Movsxd (dst, src) -> modrm_form b fixups ~w:true ~opcode:[ 0x63 ] ~reg:(Register.number dst) (Direct src)
   | Mov32_rr (dst, src) -> modrm_form b fixups ~w:false ~opcode:[ 0x89 ] ~reg:(Register.number src) (Direct dst)
   | Setcc (c, r) -> modrm_form ~byte_rex:(Register.byte_needs_rex r) b fixups ~w:false ~opcode:[ 0x0F; 0x90 + condition_number c ] ~reg:0 (Direct r)
   | Movzx_r32_r8 (dst, src) ->
       modrm_form ~byte_rex:(Register.byte_needs_rex src) b fixups ~w:false ~opcode:[ 0x0F; 0xB6 ] ~reg:(Register.number dst) (Direct src)
   | Load_byte (r, a) -> modrm_form b fixups ~w:false ~opcode:[ 0x0F; 0xB6 ] ~reg:(Register.number r) (Indirect a)
   | Store_byte (a, r) -> modrm_form ~byte_rex:(Register.byte_needs_rex r) b fixups ~w:false ~opcode:[ 0x88 ] ~reg:(Register.number r) (Indirect a)
   | Cmov (c, dst, src) -> modrm_form b fixups ~w:true ~opcode:[ 0x0F; 0x40 + condition_number c ] ~reg:(Register.number dst) (Direct src)
   | Push r -> plus_register b ~w:false 0x50 r
   | Pop r -> plus_register b ~w:false 0x58 r
   | Call label -> rel32 b fixups ~opcode:[ 0xE8 ] label
   | Jmp label -> rel32 b fixups ~opcode:[ 0xE9 ] label
   | Jcc (c, label) -> rel32 b fixups ~opcode:[ 0x0F; 0x80 + condition_number c ] label
   | Ret -> Buffer.add_char b '\xC3'
   | Syscall -> Buffer.add_string b "\x0F\x05"
   | Movapd_rr (dst, src) -> modrm_form ~prefix:0x66 b fixups ~w:false ~opcode:[ 0x0F; 0x28 ] ~reg:(Register.number dst) (Direct src)
   | Movsd_load (x, a) -> modrm_form ~prefix:0xF2 b fixups ~w:false ~opcode:[ 0x0F; 0x10 ] ~reg:(Register.number x) (Indirect a)
   | Movsd_store (a, x) -> modrm_form ~prefix:0xF2 b fixups ~w:false ~opcode:[ 0x0F; 0x11 ] ~reg:(Register.number x) (Indirect a)
   | Float_rr (op, dst, src) ->
       let prefix, second = float_op_encoding op in
       modrm_form ~prefix b fixups ~w:false ~opcode:[ 0x0F; second ] ~reg:(Register.number dst) (Direct src)
   | Cvtsi2sd (x, r) -> modrm_form ~prefix:0xF2 b fixups ~w:true ~opcode:[ 0x0F; 0x2A ] ~reg:(Register.number x) (Direct r)
   | Cvttsd2si (r, x) -> modrm_form ~prefix:0xF2 b fixups ~w:true ~opcode:[ 0x0F; 0x2C ] ~reg:(Register.number r) (Direct x)
   | Movq_to_xmm (x, r) -> modrm_form ~prefix:0x66 b fixups ~w:true ~opcode:[ 0x0F; 0x6E ] ~reg:(Register.number x) (Direct r)
   | Movq_of_xmm (r, x) -> modrm_form ~prefix:0x66 b fixups ~w:true ~opcode:[ 0x0F; 0x7E ] ~reg:(Register.number x) (Direct r));
  { bytes = Buffer.contents b; fixups = List.rev !fixups }
