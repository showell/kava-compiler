(* The routines every executable carries, as Assembly items: the one home
   of how the program reaches Linux (its system calls by number: write 1,
   exit_group 231). X1's: rt.write_all and the exits. Every label here starts `rt.`
   (Assembly's names). *)

open X86_instr
open Register

let sys_write = 1l
let sys_exit_group = 231l

(* rt.write_all: the rdx bytes at rsi to file 1, again for what a short
   write left; a failed write (rax at most 0) exits 1, as wasm's
   write_all traps. Spoils rax, rcx, rdx, rsi, rdi, r11. *)
let write_all =
  Assembly.
    [
      Function "rt.write_all";
      Label "rt.write_all.loop";
      Instruction (Alu_ri (Cmp, Rdx, 0l));
      Instruction (Jcc (E, "rt.write_all.done"));
      Instruction (Mov_r32_imm (Rax, sys_write));
      Instruction (Mov_r32_imm (Rdi, 1l));
      Instruction Syscall;
      Instruction (Alu_ri (Cmp, Rax, 0l));
      Instruction (Jcc (Le, "rt.write_all.failed"));
      Instruction (Alu_rr (Add, Rsi, Rax));
      Instruction (Alu_rr (Sub, Rdx, Rax));
      Instruction (Jmp "rt.write_all.loop");
      Label "rt.write_all.done";
      Instruction Ret;
      Label "rt.write_all.failed";
      Instruction (Mov_r32_imm (Rax, sys_exit_group));
      Instruction (Mov_r32_imm (Rdi, 1l));
      Instruction Syscall;
    ]

(* The program's end: exit_group with code [code]. *)
let exited code = Assembly.[ Instruction (Mov_r32_imm (Rax, sys_exit_group)); Instruction (Mov_r32_imm (Rdi, code)); Instruction Syscall ]
