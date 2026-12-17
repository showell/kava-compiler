(* The sixteen general registers of x86-64, by their encoding's number:
   the low three bits go in a ModRM or SIB field or an opcode, the fourth
   in a REX prefix's R, X or B bit. *)

type t = Rax | Rcx | Rdx | Rbx | Rsp | Rbp | Rsi | Rdi | R8 | R9 | R10 | R11 | R12 | R13 | R14 | R15

let number = function
  | Rax -> 0 | Rcx -> 1 | Rdx -> 2 | Rbx -> 3 | Rsp -> 4 | Rbp -> 5 | Rsi -> 6 | Rdi -> 7
  | R8 -> 8 | R9 -> 9 | R10 -> 10 | R11 -> 11 | R12 -> 12 | R13 -> 13 | R14 -> 14 | R15 -> 15

(* The three bits a ModRM, SIB or opcode field holds. *)
let low_bits r = number r land 7

(* Whether the register needs a REX bit (r8 to r15). *)
let is_extended r : bool = number r >= 8

let all = [ Rax; Rcx; Rdx; Rbx; Rsp; Rbp; Rsi; Rdi; R8; R9; R10; R11; R12; R13; R14; R15 ]

(* Its names as GNU as and objdump write them: the 64-bit and the 32-bit. *)
let name64 = function
  | Rax -> "rax" | Rcx -> "rcx" | Rdx -> "rdx" | Rbx -> "rbx" | Rsp -> "rsp" | Rbp -> "rbp" | Rsi -> "rsi" | Rdi -> "rdi"
  | R8 -> "r8" | R9 -> "r9" | R10 -> "r10" | R11 -> "r11" | R12 -> "r12" | R13 -> "r13" | R14 -> "r14" | R15 -> "r15"

(* The low byte's name (with a REX prefix for spl to dil). *)
let name8 = function
  | Rax -> "al" | Rcx -> "cl" | Rdx -> "dl" | Rbx -> "bl" | Rsp -> "spl" | Rbp -> "bpl" | Rsi -> "sil" | Rdi -> "dil"
  | R8 -> "r8b" | R9 -> "r9b" | R10 -> "r10b" | R11 -> "r11b" | R12 -> "r12b" | R13 -> "r13b" | R14 -> "r14b" | R15 -> "r15b"

(* Whether its low byte needs a REX prefix even with no REX bit set: spl,
   bpl, sil and dil, which without one encode ah, ch, dh and bh. *)
let byte_needs_rex r : bool = let n = number r in n >= 4 && n <= 7

let name32 = function
  | Rax -> "eax" | Rcx -> "ecx" | Rdx -> "edx" | Rbx -> "ebx" | Rsp -> "esp" | Rbp -> "ebp" | Rsi -> "esi" | Rdi -> "edi"
  | R8 -> "r8d" | R9 -> "r9d" | R10 -> "r10d" | R11 -> "r11d" | R12 -> "r12d" | R13 -> "r13d" | R14 -> "r14d" | R15 -> "r15d"
