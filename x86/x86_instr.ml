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
  | Push of Register.t
  | Pop of Register.t
  | Call of string  (* E8 rel32 *)
  | Jmp of string  (* E9 rel32 *)
  | Jcc of condition * string  (* 0F 80+cc rel32 *)
  | Ret
  | Syscall

let condition_number = function
  | O -> 0 | No -> 1 | B -> 2 | Ae -> 3 | E -> 4 | Ne -> 5 | Be -> 6 | A -> 7
  | S -> 8 | Ns -> 9 | P -> 10 | Np -> 11 | L -> 12 | Ge -> 13 | Le -> 14 | G -> 15

(* The /n of the 81 and 83 forms; the 01-style opcode is 8n + 1. *)
let alu_number = function Add -> 0 | Or -> 1 | And -> 4 | Sub -> 5 | Xor -> 6 | Cmp -> 7

(* The memory operand [base + displacement]. *)
let at ?(displacement = 0l) base = Memory { base = Some base; index = None; displacement }
