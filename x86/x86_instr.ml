(* The x86-64 instructions the lowering writes, each one form of one
   encoding (Encode): the one allow-list of what the backend emits. A
   label names a place Assembly fixes; every jump, call and rip-relative
   address reaches its label by a rel32, so an instruction's size never
   depends on where its label lands. *)

(* A memory operand: [base + index * scale + displacement], scale 1, 2, 4
   or 8; rsp is no index. A base is optional when an index is given. *)
type memory = { base : Register.t option; index : (Register.t * int) option; displacement : int32 }

type address =
  | Memory of memory
  | Rip_label of string  (* [rip + rel32], the label's place *)

(* The condition codes, by their encoding's number (Jcc is 0F 80+cc). *)
type condition = O | No | B | Ae | E | Ne | Be | A | S | Ns | P | Np | L | Ge | Le | G

(* The ALU operations of the 01/03, 81/83 and accumulator forms. *)
type alu = Add | Or | And | Sub | Xor | Cmp

(* The shifts of the C1, D1 and D3 forms. *)
type shift = Shl | Shr | Sar

(* SSE2's operations on a double, register to register (X3's float
   class): the sd ones on the low lane (F2 0F op), ucomisd's compare and
   the bitwise pd ones (66 0F op). *)
type float_op = Addsd | Subsd | Mulsd | Divsd | Sqrtsd | Ucomisd | Xorpd | Andpd

type t =
  | Mov_r32_imm of Register.t * int32  (* mov r32, imm32: B8+r, zero-extended into the 64 bits *)
  | Mov_r64_simm of Register.t * int32  (* mov r64, simm32: REX.W C7 /0, sign-extended *)
  | Movabs of Register.t * int64  (* mov r64, imm64: REX.W B8+r *)
  | Mov_rr of Register.t * Register.t  (* mov dst, src (64 bits): REX.W 89 /r *)
  | Load of Register.t * address  (* mov r64, [m]: REX.W 8B /r *)
  | Store of address * Register.t  (* mov [m], r64: REX.W 89 /r *)
  | Lea of Register.t * address  (* lea r64, [m]: REX.W 8D /r *)
  | Alu_rr of alu * Register.t * Register.t  (* dst op= src (64 bits): REX.W 01/09/21/29/31/39 /r *)
  | Alu_ri of alu * Register.t * int32  (* dst op= simm (64 bits): 83 /n ib when it fits a byte, else the accumulator's short form for rax, else 81 /n id *)
  | Imul_rr of Register.t * Register.t  (* dst *= src (64 bits): REX.W 0F AF /r *)
  | Imul_rri of Register.t * Register.t * int32  (* dst = src * simm (64 bits): REX.W 6B /r ib when it fits a byte, else 69 /r id *)
  | Alu32_rr of alu * Register.t * Register.t  (* the 32-bit Alu_rr (no REX.W); the upper half zeroed, OF and CF the 32-bit result's *)
  | Alu32_ri of alu * Register.t * int32  (* the 32-bit Alu_ri *)
  | Imul32_rr of Register.t * Register.t  (* the 32-bit Imul_rr *)
  | Imul32_rri of Register.t * Register.t * int32  (* the 32-bit Imul_rri *)
  | Test_rr of Register.t * Register.t  (* flags of a and b (64 bits): REX.W 85 /r *)
  | Neg of Register.t  (* 64 bits: REX.W F7 /3 *)
  | Neg32 of Register.t  (* F7 /3 *)
  | Not32 of Register.t  (* F7 /2 *)
  | Shift_cl of shift * Register.t  (* by cl (64 bits): REX.W D3 /n *)
  | Shift32_cl of shift * Register.t  (* D3 /n *)
  | Shift_ri of shift * Register.t * int  (* by an immediate, 1 to 63 (64 bits): REX.W D1 /n for 1, else C1 /n ib *)
  | Shift32_ri of shift * Register.t * int  (* 1 to 31: D1 /n or C1 /n ib *)
  | Cqo  (* rdx:rax from rax's sign: REX.W 99 *)
  | Idiv of Register.t  (* rdx:rax / r, quotient in rax, remainder in rdx (64 bits): REX.W F7 /7 *)
  | Mul of Register.t  (* rdx:rax = rax * r, unsigned (64 bits): REX.W F7 /4 *)
  | Fld_m64 of address  (* push the double at [m] onto the x87 stack: DD /0 (rt.remainder alone) *)
  | Fstp_m64 of address  (* pop the x87 stack's top into the double at [m]: DD /3 *)
  | Fstp_top  (* pop the x87 stack's top, written nowhere: fstp st(0), DD D8 *)
  | Fprem  (* st0 = st0's partial remainder by st1, C2 set while unfinished: D9 F8 *)
  | Fnstsw_ax  (* ax = the x87 status word: DF E0 *)
  | Movsxd of Register.t * Register.t  (* dst = src's low 32 bits sign-extended: REX.W 63 /r *)
  | Mov32_rr of Register.t * Register.t  (* dst = src's low 32 bits zero-extended: 89 /r *)
  | Setcc of condition * Register.t  (* the low byte of r = 1 when the condition holds, else 0: 0F 90+cc /0; a REX prefix for spl, bpl, sil and dil, which without one are ah, ch, dh and bh *)
  | Movzx_r32_r8 of Register.t * Register.t  (* dst (32 bits, so 64) = src's low byte: 0F B6 /r; a REX prefix as Setcc's *)
  | Cmov of condition * Register.t * Register.t  (* dst = src when the condition holds (64 bits): REX.W 0F 40+cc /r *)
  | Load_byte of Register.t * address  (* movzx r32, byte [m]: 0F B6 /r *)
  | Store_byte of address * Register.t  (* mov byte [m], r8: 88 /r; a REX prefix as Setcc's *)
  | Push of Register.t
  | Pop of Register.t
  | Call of string  (* E8 rel32 *)
  | Jmp of string  (* E9 rel32 *)
  | Jcc of condition * string  (* 0F 80+cc rel32 *)
  | Ret
  | Syscall
  | Movapd_rr of Register.t * Register.t  (* xmm = xmm (the whole register, so no merge with its old value): 66 0F 28 /r *)
  | Movsd_load of Register.t * address  (* xmm's low lane = 8 bytes at [m], the high zeroed: F2 0F 10 /r *)
  | Movsd_store of address * Register.t  (* 8 bytes at [m] = xmm's low lane: F2 0F 11 /r *)
  | Float_rr of float_op * Register.t * Register.t  (* dst op= src (ucomisd: flags of dst against src) *)
  | Cvtsi2sd of Register.t * Register.t  (* xmm = the i64 r as a double: F2 REX.W 0F 2A /r *)
  | Cvttsd2si of Register.t * Register.t  (* r = xmm truncated to an i64 (0x8000000000000000 when outside): F2 REX.W 0F 2C /r *)
  | Movq_to_xmm of Register.t * Register.t  (* xmm = r's 64 bits: 66 REX.W 0F 6E /r *)
  | Movq_of_xmm of Register.t * Register.t  (* r = xmm's low 64 bits: 66 REX.W 0F 7E /r, the xmm in reg *)

let condition_number = function
  | O -> 0 | No -> 1 | B -> 2 | Ae -> 3 | E -> 4 | Ne -> 5 | Be -> 6 | A -> 7
  | S -> 8 | Ns -> 9 | P -> 10 | Np -> 11 | L -> 12 | Ge -> 13 | Le -> 14 | G -> 15

(* The /n of the C1, D1 and D3 forms. *)
let shift_number = function Shl -> 4 | Shr -> 5 | Sar -> 7

(* A float operation's prefix and second opcode byte (after 0F), and its name. *)
let float_op_encoding = function
  | Addsd -> (0xF2, 0x58) | Mulsd -> (0xF2, 0x59) | Subsd -> (0xF2, 0x5C) | Divsd -> (0xF2, 0x5E) | Sqrtsd -> (0xF2, 0x51)
  | Ucomisd -> (0x66, 0x2E) | Xorpd -> (0x66, 0x57) | Andpd -> (0x66, 0x54)

let float_op_name = function
  | Addsd -> "addsd" | Subsd -> "subsd" | Mulsd -> "mulsd" | Divsd -> "divsd" | Sqrtsd -> "sqrtsd" | Ucomisd -> "ucomisd" | Xorpd -> "xorpd" | Andpd -> "andpd"

(* The /n of the 81 and 83 forms; the 01-style opcode is 8n + 1. *)
let alu_number = function Add -> 0 | Or -> 1 | And -> 4 | Sub -> 5 | Xor -> 6 | Cmp -> 7

(* The memory operand [base + displacement]. *)
let at ?(displacement = 0l) base = Memory { base = Some base; index = None; displacement }
