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
   extended register), [opcode], ModRM with [reg] (a register's number, or
   an opcode's /n), then SIB and the displacement. *)
let modrm_form b fixups ~w ~(opcode : int list) ~(reg : int) (operand : rm) =
  let r = reg >= 8 in
  let x, base_extended =
    match operand with
    | Direct d -> (false, Register.is_extended d)
    | Indirect (Rip_label _) -> (false, false)
    | Indirect (Memory m) ->
        ( (match m.index with Some (i, _) -> Register.is_extended i | None -> false),
          match m.base with Some d -> Register.is_extended d | None -> false )
  in
  if w || r || x || base_extended then Buffer.add_char b (Char.chr (rex ~w ~r ~x ~b:base_extended));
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

let instruction (i : X86_instr.t) : encoded =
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
   | Alu_ri (op, r, n) ->
       if fits_int8 n then begin
         modrm_form b fixups ~w:true ~opcode:[ 0x83 ] ~reg:(alu_number op) (Direct r);
         Buffer.add_char b (Char.chr (Int32.to_int n land 0xFF))
       end
       else if r = Register.Rax then begin
         Buffer.add_char b (Char.chr (rex ~w:true ~r:false ~x:false ~b:false));
         Buffer.add_char b (Char.chr ((alu_number op * 8) + 5));
         add_int32 b n
       end
       else begin
         modrm_form b fixups ~w:true ~opcode:[ 0x81 ] ~reg:(alu_number op) (Direct r);
         add_int32 b n
       end
   | Imul_rr (dst, src) -> modrm_form b fixups ~w:true ~opcode:[ 0x0F; 0xAF ] ~reg:(Register.number dst) (Direct src)
   | Push r -> plus_register b ~w:false 0x50 r
   | Pop r -> plus_register b ~w:false 0x58 r
   | Call label -> rel32 b fixups ~opcode:[ 0xE8 ] label
   | Jmp label -> rel32 b fixups ~opcode:[ 0xE9 ] label
   | Jcc (c, label) -> rel32 b fixups ~opcode:[ 0x0F; 0x80 + condition_number c ] label
   | Ret -> Buffer.add_char b '\xC3'
   | Syscall -> Buffer.add_string b "\x0F\x05");
  { bytes = Buffer.contents b; fixups = List.rev !fixups }
