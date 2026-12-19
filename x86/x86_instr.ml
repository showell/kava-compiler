type memory = { base : Register.t option; index : (Register.t * int) option; displacement : int32 }

type address =
  | Memory of memory
  | Rip_label of string

type condition = O | No | B | Ae | E | Ne | Be | A | S | Ns | P | Np | L | Ge | Le | G

type alu = Add | Or | And | Sub | Xor | Cmp

type shift = Shl | Shr | Sar

type float_op = Addsd | Subsd | Mulsd | Divsd | Sqrtsd | Ucomisd | Xorpd | Andpd | Cvtsd2ss | Cvtss2sd

type t =
  | Mov_r32_imm of Register.t * int32
  | Mov_r64_simm of Register.t * int32
  | Movabs of Register.t * int64
  | Mov_rr of Register.t * Register.t
  | Load of Register.t * address
  | Store of address * Register.t
  | Lea of Register.t * address
  | Alu_rr of alu * Register.t * Register.t
  | Alu_ri of alu * Register.t * int32
  | Imul_rr of Register.t * Register.t
  | Imul_rri of Register.t * Register.t * int32
  | Alu32_rr of alu * Register.t * Register.t
  | Alu32_ri of alu * Register.t * int32
  | Imul32_rr of Register.t * Register.t
  | Imul32_rri of Register.t * Register.t * int32
  | Test_rr of Register.t * Register.t
  | Neg of Register.t
  | Neg32 of Register.t
  | Not32 of Register.t
  | Shift_cl of shift * Register.t
  | Shift32_cl of shift * Register.t
  | Shift_ri of shift * Register.t * int
  | Shift32_ri of shift * Register.t * int
  | Cqo
  | Idiv of Register.t
  | Mul of Register.t
  | Fld_m64 of address
  | Fstp_m64 of address
  | Fstp_top
  | Fprem
  | Fnstsw_ax
  | Movsxd of Register.t * Register.t
  | Mov32_rr of Register.t * Register.t
  | Setcc of condition * Register.t
  | Movzx_r32_r8 of Register.t * Register.t
  | Cmov of condition * Register.t * Register.t
  | Load_byte of Register.t * address
  | Store_byte of address * Register.t
  | Push of Register.t
  | Pop of Register.t
  | Call of string
  | Jmp of string
  | Jcc of condition * string
  | Ret
  | Syscall
  | Movapd_rr of Register.t * Register.t
  | Movsd_load of Register.t * address
  | Movsd_store of address * Register.t
  | Float_rr of float_op * Register.t * Register.t
  | Cvtsi2sd of Register.t * Register.t
  | Cvttsd2si of Register.t * Register.t
  | Movq_to_xmm of Register.t * Register.t
  | Movq_of_xmm of Register.t * Register.t

let condition_number = function
  | O -> 0 | No -> 1 | B -> 2 | Ae -> 3 | E -> 4 | Ne -> 5 | Be -> 6 | A -> 7
  | S -> 8 | Ns -> 9 | P -> 10 | Np -> 11 | L -> 12 | Ge -> 13 | Le -> 14 | G -> 15

let shift_number = function Shl -> 4 | Shr -> 5 | Sar -> 7

let float_op_encoding = function
  | Addsd -> (0xF2, 0x58) | Mulsd -> (0xF2, 0x59) | Subsd -> (0xF2, 0x5C) | Divsd -> (0xF2, 0x5E) | Sqrtsd -> (0xF2, 0x51)
  | Ucomisd -> (0x66, 0x2E) | Xorpd -> (0x66, 0x57) | Andpd -> (0x66, 0x54) | Cvtsd2ss -> (0xF2, 0x5A) | Cvtss2sd -> (0xF3, 0x5A)

let float_op_name = function
  | Addsd -> "addsd" | Subsd -> "subsd" | Mulsd -> "mulsd" | Divsd -> "divsd" | Sqrtsd -> "sqrtsd" | Ucomisd -> "ucomisd" | Xorpd -> "xorpd" | Andpd -> "andpd" | Cvtsd2ss -> "cvtsd2ss" | Cvtss2sd -> "cvtss2sd"

let alu_number = function Add -> 0 | Or -> 1 | And -> 4 | Sub -> 5 | Xor -> 6 | Cmp -> 7

let at ?(displacement = 0l) base = Memory { base = Some base; index = None; displacement }
