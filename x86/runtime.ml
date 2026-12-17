(* The routines every executable carries, as Assembly items: the one home
   of how the program reaches Linux (its system calls by number: write 1,
   exit_group 231), of its output buffer and of how a value is printed.
   Every label here starts `rt.` (Assembly's names).

   Output goes through a 64 KiB buffer in .bss (rt.out, its length
   rt.out_length), flushed when full, at the program's end (rt.exit) and
   before a trap's message (rt.trap), so stdout's text always comes before
   stderr's. The routines the lowering calls (rt.write_text,
   rt.print_i64, rt.print_boolean) preserve every register, so a call
   spoils only the argument registers loaded for it (Select). *)

open X86_instr
open Register

let sys_write = 1l
let sys_exit_group = 231l
let output_capacity = 65536

let i x = Assembly.Instruction x
let pushed registers = List.rev (List.rev_map (fun r -> i (Push r)) registers)
let popped registers = List.rev_map (fun r -> i (Pop r)) registers

(* exit_group with code [code]. *)
let exited code = [ i (Mov_r32_imm (Rax, sys_exit_group)); i (Mov_r32_imm (Rdi, code)); i Syscall ]

(* rt.write_all: the rdx bytes at rsi to file rdi, again for what a short
   write left; a failed write (rax at most 0) exits 1, as wasm's
   write_all traps. Spoils rax, rcx, rdx, rsi, r11. *)
let write_all =
  List.concat_map Fun.id
    [
      Assembly.
        [
          Function "rt.write_all";
          Label "rt.write_all.loop";
          i (Alu_ri (Cmp, Rdx, 0l));
          i (Jcc (E, "rt.write_all.done"));
          i (Mov_r32_imm (Rax, sys_write));
          i Syscall;
          i (Alu_ri (Cmp, Rax, 0l));
          i (Jcc (Le, "rt.write_all.failed"));
          i (Alu_rr (Add, Rsi, Rax));
          i (Alu_rr (Sub, Rdx, Rax));
          i (Jmp "rt.write_all.loop");
          Label "rt.write_all.done";
          i Ret;
          Label "rt.write_all.failed";
        ];
      exited 1l;
    ]

(* rt.flush: the buffer to file 1, emptied. Preserves every register. *)
let flush =
  let saved = [ Rax; Rcx; Rdx; Rsi; Rdi; R11 ] in
  List.concat_map Fun.id
    [
      [ Assembly.Function "rt.flush" ];
      pushed saved;
      [
        i (Mov_r32_imm (Rdi, 1l));
        i (Lea (Rsi, Rip_label "rt.out"));
        i (Load (Rdx, Rip_label "rt.out_length"));
        i (Call "rt.write_all");
        i (Mov_r32_imm (Rax, 0l));
        i (Store (Rip_label "rt.out_length", Rax));
      ];
      popped saved;
      [ i Ret ];
    ]

(* rt.write_text: the rdx bytes at rsi into the buffer, flushing it when
   full. Preserves every register. *)
let write_text =
  let saved = [ Rax; Rcx; Rdx; Rsi; Rdi ] in
  List.concat_map Fun.id
    [
      [ Assembly.Function "rt.write_text" ];
      pushed saved;
      Assembly.
        [
          Label "rt.write_text.loop";
          i (Alu_ri (Cmp, Rdx, 0l));
          i (Jcc (E, "rt.write_text.done"));
          i (Load (Rax, Rip_label "rt.out_length"));
          i (Alu_ri (Cmp, Rax, Int32.of_int output_capacity));
          i (Jcc (B, "rt.write_text.room"));
          i (Call "rt.flush");
          i (Load (Rax, Rip_label "rt.out_length"));
          Label "rt.write_text.room";
          i (Lea (Rdi, Rip_label "rt.out"));
          i (Load_byte (Rcx, at Rsi));
          i (Store_byte (Memory { base = Some Rdi; index = Some (Rax, 1); displacement = 0l }, Rcx));
          i (Alu_ri (Add, Rax, 1l));
          i (Store (Rip_label "rt.out_length", Rax));
          i (Alu_ri (Add, Rsi, 1l));
          i (Alu_ri (Sub, Rdx, 1l));
          i (Jmp "rt.write_text.loop");
          Label "rt.write_text.done";
        ];
      popped saved;
      [ i Ret ];
    ]

(* rt.print_i64: the integer in rdi in decimal (a `-` first when
   negative), into the buffer. Preserves every register. *)
let print_i64 =
  let saved = [ Rax; Rcx; Rdx; Rsi ] in
  List.concat_map Fun.id
    [
      [ Assembly.Function "rt.print_i64" ];
      pushed saved;
      Assembly.
        [
          i (Lea (Rsi, Rip_label "rt.digits"));
          i (Alu_ri (Add, Rsi, 32l));
          i (Mov_rr (Rax, Rdi));
          i (Test_rr (Rax, Rax));
          i (Jcc (Ns, "rt.print_i64.digit"));
          i (Neg Rax);
          Label "rt.print_i64.digit";
          i (Mov_r32_imm (Rcx, 10l));
          i (Alu32_rr (Xor, Rdx, Rdx));
          i (Idiv Rcx);
          i (Alu_ri (Add, Rdx, 48l));
          i (Alu_ri (Sub, Rsi, 1l));
          i (Store_byte (at Rsi, Rdx));
          i (Test_rr (Rax, Rax));
          i (Jcc (Ne, "rt.print_i64.digit"));
          i (Test_rr (Rdi, Rdi));
          i (Jcc (Ns, "rt.print_i64.written"));
          i (Alu_ri (Sub, Rsi, 1l));
          i (Mov_r32_imm (Rcx, 45l));
          i (Store_byte (at Rsi, Rcx));
          Label "rt.print_i64.written";
          i (Lea (Rdx, Rip_label "rt.digits"));
          i (Alu_ri (Add, Rdx, 32l));
          i (Alu_rr (Sub, Rdx, Rsi));
          i (Call "rt.write_text");
        ];
      popped saved;
      [ i Ret ];
    ]

(* rt.print_boolean: "true" when rdi is 1, "false" when 0, into the
   buffer. Preserves every register. *)
let print_boolean =
  let saved = [ Rsi; Rdx ] in
  List.concat_map Fun.id
    [
      [ Assembly.Function "rt.print_boolean" ];
      pushed saved;
      Assembly.
        [
          i (Test_rr (Rdi, Rdi));
          i (Jcc (Ne, "rt.print_boolean.true"));
          i (Lea (Rsi, Rip_label "rt.false"));
          i (Mov_r32_imm (Rdx, 5l));
          i (Jmp "rt.print_boolean.written");
          Label "rt.print_boolean.true";
          i (Lea (Rsi, Rip_label "rt.true"));
          i (Mov_r32_imm (Rdx, 4l));
          Label "rt.print_boolean.written";
          i (Call "rt.write_text");
        ];
      popped saved;
      [ i Ret ];
    ]

(* rt.exit: the buffer flushed, then exit 0. *)
let exit_routine = List.concat_map Fun.id [ [ Assembly.Function "rt.exit"; i (Call "rt.flush") ]; exited 0l ]

(* rt.trap: the buffer flushed, then the rdx bytes at rsi (a trap's
   message and its line break) to file 2, then exit 1. *)
let trap =
  List.concat_map Fun.id
    [ [ Assembly.Function "rt.trap"; i (Call "rt.flush"); i (Mov_r32_imm (Rdi, 2l)); i (Call "rt.write_all") ]; exited 1l ]

(* Every routine, its read-only texts, and its zeroed words. *)
let routines = List.concat_map Fun.id [ write_all; flush; write_text; print_i64; print_boolean; exit_routine; trap ]
let texts = Assembly.[ Align 8; Label "rt.true"; Data "true"; Label "rt.false"; Data "false" ]
let zeroed = Assembly.[ Bss ("rt.out", output_capacity); Bss ("rt.out_length", 8); Bss ("rt.digits", 32) ]
