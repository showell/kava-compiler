(* The routines every executable carries, as Assembly items: the one home
   of how the program reaches Linux (its system calls by number: write 1,
   exit_group 231), of its output buffer and of how a value is printed.
   Every label here starts `rt.` (Assembly's names).

   Output goes through a 64 KiB buffer in .bss (rt.out, its length
   rt.out_length), flushed when full, at the program's end (rt.exit) and
   before a trap's message (rt.trap), so stdout's text always comes before
   stderr's; and when the program dies by a signal, SIGSEGV (a stack
   overflow: deep recursion stays a plain segfault in X2, Steve's call of
   12-17), by rt.overflow on its own stack (rt.guard), so no text printed
   before it is lost (the x24 review's F-pre). The routines the lowering calls (rt.write_text,
   rt.print_i64, rt.print_boolean, rt.print_string) preserve every register, so a call
   spoils only the argument registers loaded for it (Select). *)

open X86_instr
open Register

let sys_write = 1l
let sys_exit_group = 231l
let sys_rt_sigaction = 13l
let sys_rt_sigreturn = 15l
let sys_getpid = 39l
let sys_kill = 62l
let sys_sigaltstack = 131l
let sigsegv = 11l

(* rt.overflow's own stack: a stack overflow leaves no room on the
   program's, and the kernel's signal frame (up to a few KiB with the
   vector state) and rt.flush's pushes fit in this with room to spare. *)
let signal_stack_size = 32768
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

(* The guard against losing printed text to a SIGSEGV (the x24 review's
   F-pre). Of the three ways, flushing at safe points (each line, each
   call) costs every print a system call, and writing directly costs
   every print one; a handler costs two system calls at the start and
   nothing after, so the buffer stays (the races' speed) and the death
   stays a plain SIGSEGV. For a fault the program causes (a push past the
   stack's end), the buffer is whole at the faulting instruction: a byte
   is stored before rt.out_length counts it, and rt.flush empties it only
   after its write, where no push can fault; so the handler writes each
   byte once. A SIGSEGV sent from outside (kill) can land between a write
   and its emptying and write text twice; no program can cause one (the x25
   review's G3). A line cut by the overflow inside console.log is printed
   as far as it got.

   rt.guard, the entry's first call: rt.signal_stack made the signal stack
   (sigaltstack), then rt.overflow installed for SIGSEGV (rt_sigaction):
   on that stack (SA_ONSTACK), reset to the default action as it starts
   (SA_RESETHAND), the signal not blocked inside it (SA_NODEFER), and a
   restorer the x86-64 kernel requires (SA_RESTORER; never reached). A
   failed call leaves the default, the old behaviour. Spoils rax, rcx,
   rdx, rsi, rdi, r10, r11. *)
let guard =
  let sa_flags = Int64.logor 0x08000000L (Int64.logor 0x80000000L (Int64.logor 0x40000000L 0x04000000L)) in
  Assembly.
    [
      Function "rt.guard";
      (* stack_t: ss_sp, ss_flags (0, as zeroed), ss_size *)
      i (Lea (Rdi, Rip_label "rt.signal_stack_record"));
      i (Lea (Rax, Rip_label "rt.signal_stack"));
      i (Store (at Rdi, Rax));
      i (Mov_r32_imm (Rax, Int32.of_int signal_stack_size));
      i (Store (at ~displacement:16l Rdi, Rax));
      i (Alu32_rr (Xor, Rsi, Rsi));
      i (Mov_r32_imm (Rax, sys_sigaltstack));
      i Syscall;
      (* struct sigaction (the kernel's): handler, flags, restorer, mask (none, as zeroed) *)
      i (Lea (Rsi, Rip_label "rt.overflow_action"));
      i (Lea (Rax, Rip_label "rt.overflow"));
      i (Store (at Rsi, Rax));
      i (Movabs (Rax, sa_flags));
      i (Store (at ~displacement:8l Rsi, Rax));
      i (Lea (Rax, Rip_label "rt.overflow_restorer"));
      i (Store (at ~displacement:16l Rsi, Rax));
      i (Mov_r32_imm (Rdi, sigsegv));
      i (Alu32_rr (Xor, Rdx, Rdx));
      i (Mov_r32_imm (R10, 8l));
      i (Mov_r32_imm (Rax, sys_rt_sigaction));
      i Syscall;
      i Ret;
    ]

(* rt.overflow, the SIGSEGV handler: the buffer flushed, then SIGSEGV
   sent again, which the default action (SA_RESETHAND), unblocked
   (SA_NODEFER), takes at once: the program dies by the signal, as
   before. The exit after it is never reached. *)
let overflow =
  List.concat_map Fun.id
    [
      Assembly.
        [
          Function "rt.overflow";
          i (Call "rt.flush");
          i (Mov_r32_imm (Rax, sys_getpid));
          i Syscall;
          i (Mov_rr (Rdi, Rax));
          i (Mov_r32_imm (Rsi, sigsegv));
          i (Mov_r32_imm (Rax, sys_kill));
          i Syscall;
        ];
      exited 1l;
      Assembly.[ Function "rt.overflow_restorer"; i (Mov_r32_imm (Rax, sys_rt_sigreturn)); i Syscall ];
    ]

(* rt.print_string: the string at rdi (its units at +0, its bytes' count
   at +8, its UTF-8 bytes from +16: the X3 design's section 1) into the
   buffer. Preserves every register. *)
let print_string =
  let saved = [ Rsi; Rdx ] in
  List.concat_map Fun.id
    [
      [ Assembly.Function "rt.print_string" ];
      pushed saved;
      [ i (Lea (Rsi, at ~displacement:16l Rdi)); i (Load (Rdx, at ~displacement:8l Rdi)); i (Call "rt.write_text") ];
      popped saved;
      [ i Ret ];
    ]

(* Every routine, its read-only texts, and its zeroed words. *)
let routines = List.concat_map Fun.id [ write_all; flush; write_text; print_i64; print_boolean; print_string; exit_routine; trap; guard; overflow ]
let texts = Assembly.[ Align 8; Label "rt.true"; Data "true"; Label "rt.false"; Data "false" ]
let zeroed =
  Assembly.
    [
      Bss ("rt.out", output_capacity);
      Bss ("rt.out_length", 8);
      Bss ("rt.digits", 32);
      Bss ("rt.signal_stack", signal_stack_size);
      Bss ("rt.signal_stack_record", 24);
      Bss ("rt.overflow_action", 32);
    ]
