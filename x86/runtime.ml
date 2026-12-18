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

let signal_stack_size = 32768
let output_capacity = 65536

let i x = Assembly.Instruction x
let pushed registers = List.rev (List.rev_map (fun r -> i (Push r)) registers)
let popped registers = List.rev_map (fun r -> i (Pop r)) registers

let exited code = [ i (Mov_r32_imm (Rax, sys_exit_group)); i (Mov_r32_imm (Rdi, code)); i Syscall ]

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

let exit_routine = List.concat_map Fun.id [ [ Assembly.Function "rt.exit"; i (Call "rt.flush") ]; exited 0l ]

let trap =
  List.concat_map Fun.id
    [ [ Assembly.Function "rt.trap"; i (Call "rt.flush"); i (Mov_r32_imm (Rdi, 2l)); i (Call "rt.write_all") ]; exited 1l ]

let trap_value =
  List.concat_map Fun.id
    [
      Assembly.
        [
          Function "rt.trap_value";
          i (Mov_rr (R10, Rdi));
          i (Call "rt.flush");
          i (Mov_r32_imm (Rdi, 2l));
          i (Call "rt.write_all");
          i (Lea (Rsi, Rip_label "rt.digits"));
          i (Alu_ri (Add, Rsi, 32l));
          i (Mov_rr (Rax, R10));
          i (Test_rr (Rax, Rax));
          i (Jcc (Ns, "rt.trap_value.digit"));
          i (Neg Rax);
          Label "rt.trap_value.digit";
          i (Mov_r32_imm (Rcx, 10l));
          i (Alu32_rr (Xor, Rdx, Rdx));
          i (Idiv Rcx);
          i (Alu_ri (Add, Rdx, 48l));
          i (Alu_ri (Sub, Rsi, 1l));
          i (Store_byte (at Rsi, Rdx));
          i (Test_rr (Rax, Rax));
          i (Jcc (Ne, "rt.trap_value.digit"));
          i (Test_rr (R10, R10));
          i (Jcc (Ns, "rt.trap_value.written"));
          i (Alu_ri (Sub, Rsi, 1l));
          i (Mov_r32_imm (Rcx, 45l));
          i (Store_byte (at Rsi, Rcx));
          Label "rt.trap_value.written";
          i (Lea (Rdx, Rip_label "rt.digits"));
          i (Alu_ri (Add, Rdx, 32l));
          i (Alu_rr (Sub, Rdx, Rsi));
          i (Mov_r32_imm (Rdi, 2l));
          i (Call "rt.write_all");
          i (Mov_rr (Rsi, R8));
          i (Mov_rr (Rdx, R9));
          i (Mov_r32_imm (Rdi, 2l));
          i (Call "rt.write_all");
        ];
      exited 1l;
    ]

let remainder =
  let l s = "rt.remainder." ^ s in
  Assembly.
    [
      Function "rt.remainder";
      i (Alu_ri (Sub, Rsp, 16l));
      i (Store (at Rsp, Rsi));
      i (Store (at ~displacement:8l Rsp, Rdi));
      i (Fld_m64 (at Rsp));
      i (Fld_m64 (at ~displacement:8l Rsp));
      Label (l "pass");
      i Fprem;
      i Fnstsw_ax;
      i (Alu32_ri (And, Rax, 0x400l));
      i (Jcc (Ne, l "pass"));
      i (Fstp_m64 (at ~displacement:8l Rsp));
      i Fstp_top;
      i (Load (Rax, at ~displacement:8l Rsp));
      i (Alu_ri (Add, Rsp, 16l));
      i Ret;
    ]

let trap_string =
  List.concat_map Fun.id
    [
      Assembly.
        [
          Function "rt.trap_string";
          i (Mov_rr (R10, Rdi));
          i (Call "rt.flush");
          i (Mov_r32_imm (Rdi, 2l));
          i (Call "rt.write_all");
          i (Lea (Rsi, at ~displacement:16l R10));
          i (Load (Rdx, at ~displacement:8l R10));
          i (Mov_r32_imm (Rdi, 2l));
          i (Call "rt.write_all");
          i (Mov_rr (Rsi, R8));
          i (Mov_rr (Rdx, R9));
          i (Mov_r32_imm (Rdi, 2l));
          i (Call "rt.write_all");
        ];
      exited 1l;
    ]

let number_of_text =
  let l s = "rt.number_of_text." ^ s in
  let space_tested byte = [ i (Mov_rr (R11, byte)); i (Alu_ri (Sub, R11, 9l)); i (Alu_ri (Cmp, R11, 5l)) ] in
  List.concat_map Fun.id
    [
      Assembly.
        [
          Function "rt.number_of_text";
          i (Lea (R8, at ~displacement:16l Rdi));
          i (Load (R9, at ~displacement:8l Rdi));
          i (Alu_rr (Add, R9, R8));
          Label (l "lead");
          i (Alu_rr (Cmp, R8, R9));
          i (Jcc (Ae, l "trimmed"));
          i (Load_byte (Rcx, at R8));
          i (Alu_ri (Cmp, Rcx, 32l));
          i (Jcc (E, l "lead_next"));
        ];
      space_tested Rcx;
      Assembly.
        [
          i (Jcc (Ae, l "trail"));
          Label (l "lead_next");
          i (Alu_ri (Add, R8, 1l));
          i (Jmp (l "lead"));
          Label (l "trail");
          i (Alu_rr (Cmp, R9, R8));
          i (Jcc (Be, l "trimmed"));
          i (Load_byte (Rcx, at ~displacement:(-1l) R9));
          i (Alu_ri (Cmp, Rcx, 32l));
          i (Jcc (E, l "trail_next"));
        ];
      space_tested Rcx;
      Assembly.
        [
          i (Jcc (Ae, l "trimmed"));
          Label (l "trail_next");
          i (Alu_ri (Sub, R9, 1l));
          i (Jmp (l "trail"));
          Label (l "trimmed");
          i (Alu32_rr (Xor, Rax, Rax));
          i (Alu_rr (Cmp, R8, R9));
          i (Jcc (Ae, l "done"));
          i (Alu32_rr (Xor, R10, R10));
          i (Load_byte (Rcx, at R8));
          i (Alu_ri (Cmp, Rcx, 45l));
          i (Jcc (Ne, l "plus"));
          i (Mov_r32_imm (R10, 1l));
          i (Alu_ri (Add, R8, 1l));
          i (Jmp (l "signed"));
          Label (l "plus");
          i (Alu_ri (Cmp, Rcx, 43l));
          i (Jcc (Ne, l "signed"));
          i (Alu_ri (Add, R8, 1l));
          Label (l "signed");
          i (Alu_rr (Cmp, R8, R9));
          i (Jcc (Ae, l "stop"));
          i (Alu32_rr (Xor, Rdx, Rdx));
          Label (l "digit");
          i (Alu_rr (Cmp, R8, R9));
          i (Jcc (Ae, l "read"));
          i (Load_byte (Rcx, at R8));
          i (Alu_ri (Sub, Rcx, 48l));
          i (Alu_ri (Cmp, Rcx, 9l));
          i (Jcc (A, l "stop"));
          i (Alu_ri (Cmp, Rdx, 15l));
          i (Jcc (Ae, l "stop"));
          i (Imul_rri (Rax, Rax, 10l));
          i (Alu_rr (Add, Rax, Rcx));
          i (Alu_ri (Add, Rdx, 1l));
          i (Alu_ri (Add, R8, 1l));
          i (Jmp (l "digit"));
          Label (l "read");
          i (Test_rr (R10, R10));
          i (Jcc (E, l "done"));
          i (Neg Rax);
          Label (l "done");
          i Ret;
          Label (l "stop");
          i (Lea (Rsi, Rip_label "rt.number_stop_text"));
          i (Mov_r32_imm (Rdx, Int32.of_int (String.length Stop_texts.number_of_text + 1)));
          i (Jmp "rt.trap");
        ];
    ]

let guard =
  let sa_flags = Int64.logor 0x08000000L (Int64.logor 0x80000000L (Int64.logor 0x40000000L 0x04000000L)) in
  Assembly.
    [
      Function "rt.guard";
      i (Lea (Rdi, Rip_label "rt.signal_stack_record"));
      i (Lea (Rax, Rip_label "rt.signal_stack"));
      i (Store (at Rdi, Rax));
      i (Mov_r32_imm (Rax, Int32.of_int signal_stack_size));
      i (Store (at ~displacement:16l Rdi, Rax));
      i (Alu32_rr (Xor, Rsi, Rsi));
      i (Mov_r32_imm (Rax, sys_sigaltstack));
      i Syscall;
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

let heap_cap = 0x1_0000_0000L
let sys_mmap = 9l
let string_kind = 1l

let heap_init cap =
  Assembly.
    [
      Function "rt.heap_init";
      i (Mov_r32_imm (Rax, sys_mmap));
      i (Alu32_rr (Xor, Rdi, Rdi));
      i (Movabs (Rsi, cap));
      i (Mov_r32_imm (Rdx, 3l));
      i (Mov_r32_imm (R10, 0x4022l));
      i (Mov_r64_simm (R8, -1l));
      i (Alu32_rr (Xor, R9, R9));
      i Syscall;
      i (Alu_ri (Cmp, Rax, -4096l));
      i (Jcc (A, "rt.out_of_memory"));
      i (Store (Rip_label "rt.heap", Rax));
      i (Store (Rip_label "rt.heap_base", Rax));
      i (Movabs (Rcx, cap));
      i (Alu_rr (Add, Rax, Rcx));
      i (Store (Rip_label "rt.heap_end", Rax));
      i Ret;
    ]

let allocate =
  Assembly.
    [
      Function "rt.allocate";
      i (Lea (Rcx, at ~displacement:8l Rdi));
      i (Mov_r32_imm (R8, 4l));
      i (Mov_r32_imm (Rdx, 16l));
      Label "rt.allocate.class";
      i (Alu_rr (Cmp, Rdx, Rcx));
      i (Jcc (Ae, "rt.allocate.sized"));
      i (Shift_ri (Shl, Rdx, 1));
      i (Alu_ri (Add, R8, 1l));
      i (Jmp "rt.allocate.class");
      Label "rt.allocate.sized";
      i (Lea (R9, Rip_label "rt.free_lists"));
      i (Load (Rax, Memory { base = Some R9; index = Some (R8, 8); displacement = 0l }));
      i (Test_rr (Rax, Rax));
      i (Jcc (E, "rt.allocate.bump"));
      i (Load (Rcx, at ~displacement:8l Rax));
      i (Store (Memory { base = Some R9; index = Some (R8, 8); displacement = 0l }, Rcx));
      i (Jmp "rt.allocate.header");
      Label "rt.allocate.bump";
      i (Load (Rax, Rip_label "rt.heap"));
      i (Lea (Rcx, Memory { base = Some Rax; index = Some (Rdx, 1); displacement = 0l }));
      i (Load (R9, Rip_label "rt.heap_end"));
      i (Alu_rr (Cmp, Rcx, R9));
      i (Jcc (A, "rt.out_of_memory"));
      i (Store (Rip_label "rt.heap", Rcx));
      Label "rt.allocate.header";
      i (Shift_ri (Shl, R8, 32));
      i (Shift_ri (Shl, Rsi, 40));
      i (Alu_rr (Or, R8, Rsi));
      i (Store (at Rax, R8));
      i (Alu_ri (Add, Rax, 8l));
      i Ret;
    ]

let poison_kind = 0xFFl

let free ~poison =
  let l s = "rt.free." ^ s in
  if poison then
    Assembly.
      [
        Function "rt.free";
        i (Lea (Rax, at ~displacement:(-8l) Rdi));
        i (Load (Rcx, at Rax));
        i (Shift_ri (Shr, Rcx, 32));
        i (Alu_ri (And, Rcx, 0xFFl));
        i (Mov_r32_imm (Rdx, 1l));
        i (Shift_cl (Shl, Rdx));
        i (Mov_rr (R9, Rcx));
        i (Shift_ri (Shl, R9, 32));
        i (Mov_r32_imm (Rcx, poison_kind));
        i (Shift_ri (Shl, Rcx, 40));
        i (Alu_rr (Or, R9, Rcx));
        i (Store (at Rax, R9));
        i (Alu_rr (Add, Rdx, Rax));
        i (Alu_ri (Add, Rax, 8l));
        i (Mov_r64_simm (Rcx, -1l));
        Label (l "fill");
        i (Alu_rr (Cmp, Rax, Rdx));
        i (Jcc (Ae, l "filled"));
        i (Store (at Rax, Rcx));
        i (Alu_ri (Add, Rax, 8l));
        i (Jmp (l "fill"));
        Label (l "filled");
        i Ret;
      ]
  else
    Assembly.
      [
        Function "rt.free";
        i (Lea (Rax, at ~displacement:(-8l) Rdi));
        i (Load (Rcx, at Rax));
        i (Shift_ri (Shr, Rcx, 32));
        i (Alu_ri (And, Rcx, 0xFFl));
        i (Lea (R9, Rip_label "rt.free_lists"));
        i (Load (Rdx, Memory { base = Some R9; index = Some (Rcx, 8); displacement = 0l }));
        i (Store (at ~displacement:8l Rax, Rdx));
        i (Store (Memory { base = Some R9; index = Some (Rcx, 8); displacement = 0l }, Rax));
        i Ret;
      ]

let poison_tested ~poison =
  if poison then
    [ i (Push Rax); i (Shift_ri (Shr, Rax, 40)); i (Alu_ri (And, Rax, 0xFFl)); i (Alu_ri (Cmp, Rax, poison_kind)); i (Pop Rax); i (Jcc (E, "rt.poisoned")) ]
  else []

let text_shared ~poison =
  let l s = "rt.text_shared." ^ s in
  List.concat_map Fun.id
    [
      Assembly.
        [
          Function "rt.text_shared";
          i (Push Rax);
          i (Load (Rax, Rip_label "rt.heap_base"));
          i (Alu_rr (Cmp, Rdi, Rax));
          i (Jcc (B, l "done"));
          i (Load (Rax, at ~displacement:(-8l) Rdi));
        ];
      poison_tested ~poison;
      Assembly.
        [
          i (Alu_ri (Add, Rax, 1l));
          i (Store (at ~displacement:(-8l) Rdi, Rax));
          Label (l "done");
          i (Pop Rax);
          i Ret;
        ];
    ]

let text_dropped ~poison =
  let l s = "rt.text_dropped." ^ s in
  List.concat_map Fun.id
    [
      Assembly.
        [
          Function "rt.text_dropped";
          i (Push Rax);
          i (Load (Rax, Rip_label "rt.heap_base"));
          i (Alu_rr (Cmp, Rdi, Rax));
          i (Jcc (B, l "done"));
          i (Load (Rax, at ~displacement:(-8l) Rdi));
        ];
      poison_tested ~poison;
      Assembly.
        [
          i (Mov32_rr (Rax, Rax));
          i (Test_rr (Rax, Rax));
          i (Jcc (E, l "last"));
          i (Load (Rax, at ~displacement:(-8l) Rdi));
          i (Alu_ri (Sub, Rax, 1l));
          i (Store (at ~displacement:(-8l) Rdi, Rax));
          i (Jmp (l "done"));
          Label (l "last");
          i (Push Rcx);
          i (Push Rdx);
          i (Push R9);
          i (Call "rt.free");
          i (Pop R9);
          i (Pop Rdx);
          i (Pop Rcx);
          Label (l "done");
          i (Pop Rax);
          i Ret;
        ];
    ]

let copy_bytes =
  Assembly.
    [
      Function "rt.copy_bytes";
      Label "rt.copy_bytes.loop";
      i (Test_rr (Rcx, Rcx));
      i (Jcc (E, "rt.copy_bytes.done"));
      i (Load_byte (Rdx, at Rsi));
      i (Store_byte (at Rdi, Rdx));
      i (Alu_ri (Add, Rsi, 1l));
      i (Alu_ri (Add, Rdi, 1l));
      i (Alu_ri (Sub, Rcx, 1l));
      i (Jmp "rt.copy_bytes.loop");
      Label "rt.copy_bytes.done";
      i Ret;
    ]

let concat =
  Assembly.
    [
      Function "rt.concat";
      i (Mov_rr (R10, Rdi));
      i (Mov_rr (R11, Rsi));
      i (Load (Rdi, at ~displacement:8l R10));
      i (Load (Rax, at ~displacement:8l R11));
      i (Alu_rr (Add, Rdi, Rax));
      i (Alu_ri (Add, Rdi, 16l));
      i (Mov_r32_imm (Rsi, string_kind));
      i (Call "rt.allocate");
      i (Load (Rcx, at R10));
      i (Load (Rdx, at R11));
      i (Alu_rr (Add, Rcx, Rdx));
      i (Store (at Rax, Rcx));
      i (Load (Rcx, at ~displacement:8l R10));
      i (Load (Rdx, at ~displacement:8l R11));
      i (Alu_rr (Add, Rcx, Rdx));
      i (Store (at ~displacement:8l Rax, Rcx));
      i (Lea (Rdi, at ~displacement:16l Rax));
      i (Lea (Rsi, at ~displacement:16l R10));
      i (Load (Rcx, at ~displacement:8l R10));
      i (Call "rt.copy_bytes");
      i (Lea (Rsi, at ~displacement:16l R11));
      i (Load (Rcx, at ~displacement:8l R11));
      i (Call "rt.copy_bytes");
      i Ret;
    ]

let append =
  let l s = "rt.append." ^ s in
  Assembly.
    [
      Function "rt.append";
      i (Mov_rr (R10, Rdi));
      i (Mov_rr (R11, Rsi));
      i (Load (R8, at R11));
      i (Load (R9, at ~displacement:8l R11));
      i (Load (Rax, Rip_label "rt.heap_base"));
      i (Alu_rr (Cmp, R10, Rax));
      i (Jcc (B, l "copy"));
      i (Load (Rax, at ~displacement:(-8l) R10));
      i (Mov32_rr (Rcx, Rax));
      i (Test_rr (Rcx, Rcx));
      i (Jcc (Ne, l "copy"));
      i (Shift_ri (Shr, Rax, 32));
      i (Alu_ri (And, Rax, 0xFFl));
      i (Mov_rr (Rcx, Rax));
      i (Mov_r32_imm (Rdx, 1l));
      i (Shift_cl (Shl, Rdx));
      i (Alu_ri (Sub, Rdx, 24l));
      i (Load (Rax, at ~displacement:8l R10));
      i (Alu_rr (Add, Rax, R9));
      i (Alu_rr (Cmp, Rax, Rdx));
      i (Jcc (A, l "copy"));
      i (Load (Rcx, at ~displacement:8l R10));
      i (Lea (Rdi, Memory { base = Some R10; index = Some (Rcx, 1); displacement = 16l }));
      i (Lea (Rsi, at ~displacement:16l R11));
      i (Mov_rr (Rcx, R9));
      i (Call "rt.copy_bytes");
      i (Load (Rax, at R10));
      i (Alu_rr (Add, Rax, R8));
      i (Store (at R10, Rax));
      i (Load (Rax, at ~displacement:8l R10));
      i (Alu_rr (Add, Rax, R9));
      i (Store (at ~displacement:8l R10, Rax));
      i (Mov_rr (Rax, R10));
      i Ret;
      Label (l "copy");
      i (Load (Rdi, at ~displacement:8l R10));
      i (Alu_rr (Add, Rdi, R9));
      i (Alu_rr (Add, Rdi, Rdi));
      i (Alu_ri (Add, Rdi, 16l));
      i (Mov_r32_imm (Rsi, string_kind));
      i (Call "rt.allocate");
      i (Load (Rcx, at R10));
      i (Load (Rdx, at R11));
      i (Alu_rr (Add, Rcx, Rdx));
      i (Store (at Rax, Rcx));
      i (Load (Rcx, at ~displacement:8l R10));
      i (Load (Rdx, at ~displacement:8l R11));
      i (Alu_rr (Add, Rcx, Rdx));
      i (Store (at ~displacement:8l Rax, Rcx));
      i (Lea (Rdi, at ~displacement:16l Rax));
      i (Lea (Rsi, at ~displacement:16l R10));
      i (Load (Rcx, at ~displacement:8l R10));
      i (Call "rt.copy_bytes");
      i (Lea (Rsi, at ~displacement:16l R11));
      i (Load (Rcx, at ~displacement:8l R11));
      i (Call "rt.copy_bytes");
      i (Mov_rr (Rdi, R10));
      i (Call "rt.text_dropped");
      i Ret;
    ]

let integer_text =
  Assembly.
    [
      Function "rt.integer_text";
      i (Lea (Rsi, Rip_label "rt.digits"));
      i (Alu_ri (Add, Rsi, 32l));
      i (Mov_rr (Rax, Rdi));
      i (Test_rr (Rax, Rax));
      i (Jcc (Ns, "rt.integer_text.digit"));
      i (Neg Rax);
      Label "rt.integer_text.digit";
      i (Mov_r32_imm (Rcx, 10l));
      i (Alu32_rr (Xor, Rdx, Rdx));
      i (Idiv Rcx);
      i (Alu_ri (Add, Rdx, 48l));
      i (Alu_ri (Sub, Rsi, 1l));
      i (Store_byte (at Rsi, Rdx));
      i (Test_rr (Rax, Rax));
      i (Jcc (Ne, "rt.integer_text.digit"));
      i (Test_rr (Rdi, Rdi));
      i (Jcc (Ns, "rt.integer_text.written"));
      i (Alu_ri (Sub, Rsi, 1l));
      i (Mov_r32_imm (Rcx, 45l));
      i (Store_byte (at Rsi, Rcx));
      Label "rt.integer_text.written";
      i (Lea (R11, Rip_label "rt.digits"));
      i (Alu_ri (Add, R11, 32l));
      i (Alu_rr (Sub, R11, Rsi));
      i (Mov_rr (R10, Rsi));
      i (Lea (Rdi, at ~displacement:16l R11));
      i (Mov_r32_imm (Rsi, string_kind));
      i (Call "rt.allocate");
      i (Store (at Rax, R11));
      i (Store (at ~displacement:8l Rax, R11));
      i (Lea (Rdi, at ~displacement:16l Rax));
      i (Mov_rr (Rsi, R10));
      i (Mov_rr (Rcx, R11));
      i (Call "rt.copy_bytes");
      i Ret;
    ]

let boolean_text =
  Assembly.
    [
      Function "rt.boolean_text";
      i (Lea (Rax, Rip_label "rt.false_string"));
      i (Lea (Rcx, Rip_label "rt.true_string"));
      i (Test_rr (Rdi, Rdi));
      i (Cmov (Ne, Rax, Rcx));
      i Ret;
    ]

let strings_equal =
  Assembly.
    [
      Function "rt.strings_equal";
      i (Alu_rr (Cmp, Rdi, Rsi));
      i (Jcc (E, "rt.strings_equal.yes"));
      i (Load (Rcx, at ~displacement:8l Rdi));
      i (Load (Rdx, at ~displacement:8l Rsi));
      i (Alu_rr (Cmp, Rcx, Rdx));
      i (Jcc (Ne, "rt.strings_equal.no"));
      i (Alu_ri (Add, Rdi, 16l));
      i (Alu_ri (Add, Rsi, 16l));
      Label "rt.strings_equal.loop";
      i (Test_rr (Rcx, Rcx));
      i (Jcc (E, "rt.strings_equal.yes"));
      i (Load_byte (Rax, at Rdi));
      i (Load_byte (Rdx, at Rsi));
      i (Alu_rr (Cmp, Rax, Rdx));
      i (Jcc (Ne, "rt.strings_equal.no"));
      i (Alu_ri (Add, Rdi, 1l));
      i (Alu_ri (Add, Rsi, 1l));
      i (Alu_ri (Sub, Rcx, 1l));
      i (Jmp "rt.strings_equal.loop");
      Label "rt.strings_equal.yes";
      i (Mov_r32_imm (Rax, 1l));
      i Ret;
      Label "rt.strings_equal.no";
      i (Alu32_rr (Xor, Rax, Rax));
      i Ret;
    ]

let string_order =
  let lead = "rt.string_order" in
  let l s = lead ^ "." ^ s in
  Assembly.
    [
      Function lead;
      i (Load (R8, at ~displacement:8l Rdi));
      i (Load (R9, at ~displacement:8l Rsi));
      i (Mov_rr (Rcx, R8));
      i (Alu_rr (Cmp, R9, Rcx));
      i (Cmov (B, Rcx, R9));
      i (Alu_ri (Add, Rdi, 16l));
      i (Alu_ri (Add, Rsi, 16l));
      Label (l "loop");
      i (Test_rr (Rcx, Rcx));
      i (Jcc (E, l "by_length"));
      i (Load_byte (Rax, at Rdi));
      i (Load_byte (R10, at Rsi));
      i (Alu_rr (Cmp, Rax, R10));
      i (Jcc (Ne, l "differ"));
      i (Alu_ri (Add, Rdi, 1l));
      i (Alu_ri (Add, Rsi, 1l));
      i (Alu_ri (Sub, Rcx, 1l));
      i (Jmp (l "loop"));
      Label (l "differ");
      i (Alu_ri (Cmp, Rax, 0xF0l));
      i (Jcc (B, l "second"));
      i (Alu_ri (Cmp, R10, 0xEEl));
      i (Jcc (B, l "plain"));
      i (Alu_ri (Cmp, R10, 0xEFl));
      i (Jcc (A, l "plain"));
      i (Jmp (l "less"));
      Label (l "second");
      i (Alu_ri (Cmp, R10, 0xF0l));
      i (Jcc (B, l "plain"));
      i (Alu_ri (Cmp, Rax, 0xEEl));
      i (Jcc (B, l "plain"));
      i (Alu_ri (Cmp, Rax, 0xEFl));
      i (Jcc (A, l "plain"));
      i (Jmp (l "greater"));
      Label (l "plain");
      i (Alu_rr (Cmp, Rax, R10));
      i (Jcc (B, l "less"));
      i (Jmp (l "greater"));
      Label (l "by_length");
      i (Alu_rr (Cmp, R8, R9));
      i (Jcc (B, l "less"));
      i (Jcc (A, l "greater"));
      i (Alu32_rr (Xor, Rax, Rax));
      i Ret;
      Label (l "less");
      i (Mov_r64_simm (Rax, -1l));
      i Ret;
      Label (l "greater");
      i (Mov_r32_imm (Rax, 1l));
      i Ret;
    ]

let array_kind = 2l
let items_kind = 3l

let array_new =
  Assembly.
    [
      Function "rt.array_new";
      i (Mov_rr (R10, Rdi));
      i (Mov_rr (Rax, Rdi));
      i (Imul_rr (Rax, Rsi));
      i (Lea (Rdi, at ~displacement:24l Rax));
      i (Mov_r32_imm (Rsi, array_kind));
      i (Call "rt.allocate");
      i (Lea (Rcx, at ~displacement:24l Rax));
      i (Store (at Rax, Rcx));
      i (Store (at ~displacement:8l Rax, R10));
      i (Store (at ~displacement:16l Rax, R10));
      i Ret;
    ]

let array_push =
  let l s = "rt.array_push." ^ s in
  Assembly.
    [
      Function "rt.array_push";
      i (Mov_rr (R10, Rdi));
      i (Mov_rr (R11, Rsi));
      i (Load (Rcx, at ~displacement:8l R10));
      i (Load (R8, at ~displacement:16l R10));
      i (Alu_rr (Cmp, Rcx, R8));
      i (Jcc (B, l "room"));
      i (Push Rdx);
      i (Lea (Rax, Memory { base = Some R8; index = Some (R8, 1); displacement = 0l }));
      i (Mov_r32_imm (R9, 4l));
      i (Alu_rr (Cmp, Rax, R9));
      i (Cmov (B, Rax, R9));
      i (Push Rax);
      i (Imul_rr (Rax, Rdx));
      i (Mov_rr (Rdi, Rax));
      i (Mov_r32_imm (Rsi, items_kind));
      i (Call "rt.allocate");
      i (Mov_rr (R9, Rax));
      i (Mov_rr (Rdi, Rax));
      i (Load (Rsi, at R10));
      i (Load (Rcx, at ~displacement:8l R10));
      i (Load (Rdx, at ~displacement:8l Rsp));
      i (Imul_rr (Rcx, Rdx));
      i (Call "rt.copy_bytes");
      i (Load (Rdi, at R10));
      i (Lea (Rcx, at ~displacement:24l R10));
      i (Alu_rr (Cmp, Rdi, Rcx));
      i (Jcc (E, l "inline"));
      i (Push R9);
      i (Call "rt.free");
      i (Pop R9);
      Label (l "inline");
      i (Store (at R10, R9));
      i (Pop Rax);
      i (Store (at ~displacement:16l R10, Rax));
      i (Pop Rdx);
      Label (l "room");
      i (Load (Rcx, at ~displacement:8l R10));
      i (Load (Rax, at R10));
      i (Alu_ri (Cmp, Rdx, 1l));
      i (Jcc (E, l "byte"));
      i (Store (Memory { base = Some Rax; index = Some (Rcx, 8); displacement = 0l }, R11));
      i (Jmp (l "stored"));
      Label (l "byte");
      i (Store_byte (Memory { base = Some Rax; index = Some (Rcx, 1); displacement = 0l }, R11));
      Label (l "stored");
      i (Alu_ri (Add, Rcx, 1l));
      i (Store (at ~displacement:8l R10, Rcx));
      i (Mov_rr (Rax, Rcx));
      i Ret;
    ]

let join =
  let l s = "rt.join." ^ s in
  Assembly.
    [
      Function "rt.join";
      i (Mov_rr (R10, Rdi));
      i (Mov_rr (R11, Rsi));
      i (Alu32_rr (Xor, Rcx, Rcx));
      i (Alu32_rr (Xor, R8, R8));
      i (Alu32_rr (Xor, R9, R9));
      Label (l "sum");
      i (Load (Rdi, at ~displacement:8l R10));
      i (Alu_rr (Cmp, Rcx, Rdi));
      i (Jcc (Ae, l "summed"));
      i (Load (Rax, at R10));
      i (Load (Rax, Memory { base = Some Rax; index = Some (Rcx, 8); displacement = 0l }));
      i (Load (Rdx, at ~displacement:8l Rax));
      i (Alu_rr (Add, R8, Rdx));
      i (Load (Rdx, at Rax));
      i (Alu_rr (Add, R9, Rdx));
      i (Alu_ri (Add, Rcx, 1l));
      i (Jmp (l "sum"));
      Label (l "summed");
      i (Test_rr (Rcx, Rcx));
      i (Jcc (E, l "sized"));
      i (Alu_ri (Sub, Rcx, 1l));
      i (Load (Rdx, at ~displacement:8l R11));
      i (Imul_rr (Rdx, Rcx));
      i (Alu_rr (Add, R8, Rdx));
      i (Load (Rdx, at R11));
      i (Imul_rr (Rdx, Rcx));
      i (Alu_rr (Add, R9, Rdx));
      Label (l "sized");
      i (Push R9);
      i (Push R8);
      i (Lea (Rdi, at ~displacement:16l R8));
      i (Mov_r32_imm (Rsi, string_kind));
      i (Call "rt.allocate");
      i (Pop R8);
      i (Pop R9);
      i (Store (at Rax, R9));
      i (Store (at ~displacement:8l Rax, R8));
      i (Push Rax);
      i (Lea (Rdi, at ~displacement:16l Rax));
      i (Alu32_rr (Xor, R8, R8));
      Label (l "copy");
      i (Load (Rax, at ~displacement:8l R10));
      i (Alu_rr (Cmp, R8, Rax));
      i (Jcc (Ae, l "copied"));
      i (Test_rr (R8, R8));
      i (Jcc (E, l "item"));
      i (Lea (Rsi, at ~displacement:16l R11));
      i (Load (Rcx, at ~displacement:8l R11));
      i (Call "rt.copy_bytes");
      Label (l "item");
      i (Load (Rax, at R10));
      i (Load (Rax, Memory { base = Some Rax; index = Some (R8, 8); displacement = 0l }));
      i (Lea (Rsi, at ~displacement:16l Rax));
      i (Load (Rcx, at ~displacement:8l Rax));
      i (Call "rt.copy_bytes");
      i (Alu_ri (Add, R8, 1l));
      i (Jmp (l "copy"));
      Label (l "copied");
      i (Pop Rax);
      i Ret;
    ]

let utf8_step =
  let l s = "rt.utf8_step." ^ s in
  let second lo hi =
      [
        i (Load_byte (Rdx, at ~displacement:1l Rsi));
        i (Alu_ri (Sub, Rdx, lo));
        i (Alu_ri (Cmp, Rdx, Int32.sub hi lo));
        i (Jcc (A, l "bad1"));
      ]
  in
  let continuation k =
      [
        i (Load_byte (Rdx, at ~displacement:(Int32.of_int k) Rsi));
        i (Alu_ri (And, Rdx, 0xC0l));
        i (Alu_ri (Cmp, Rdx, 0x80l));
        i (Jcc (Ne, l ("bad" ^ string_of_int k)));
      ]
  in
  let valid bytes units = [ i (Mov_r32_imm (Rax, bytes)); i (Mov_r32_imm (Rdx, units)); i Ret ] in
  let bad k = Assembly.[ Label (l ("bad" ^ string_of_int k)); i (Mov_r32_imm (Rax, Int32.of_int k)); i (Alu32_rr (Xor, Rdx, Rdx)); i Ret ] in
  List.concat_map Fun.id
    [
      Assembly.
        [
          Function "rt.utf8_step";
          i (Load_byte (Rax, at Rsi));
          i (Alu_ri (Cmp, Rax, 0x80l));
          i (Jcc (B, l "one"));
          i (Alu_ri (Cmp, Rax, 0xC2l));
          i (Jcc (B, l "bad1"));
          i (Alu_ri (Cmp, Rax, 0xE0l));
          i (Jcc (B, l "two"));
          i (Alu_ri (Cmp, Rax, 0xF0l));
          i (Jcc (B, l "three"));
          i (Alu_ri (Cmp, Rax, 0xF5l));
          i (Jcc (Ae, l "bad1"));
          i (Alu_ri (Cmp, Rax, 0xF0l));
          i (Jcc (E, l "four_f0"));
          i (Alu_ri (Cmp, Rax, 0xF4l));
          i (Jcc (E, l "four_f4"));
        ];
      second 0x80l 0xBFl;
      Assembly.[ i (Jmp (l "four_rest")); Label (l "four_f0") ];
      second 0x90l 0xBFl;
      Assembly.[ i (Jmp (l "four_rest")); Label (l "four_f4") ];
      second 0x80l 0x8Fl;
      [ Assembly.Label (l "four_rest") ];
      continuation 2;
      continuation 3;
      valid 4l 2l;
      Assembly.
        [
          Label (l "three");
          i (Alu_ri (Cmp, Rax, 0xE0l));
          i (Jcc (E, l "three_e0"));
          i (Alu_ri (Cmp, Rax, 0xEDl));
          i (Jcc (E, l "three_ed"));
        ];
      second 0x80l 0xBFl;
      Assembly.[ i (Jmp (l "three_rest")); Label (l "three_e0") ];
      second 0xA0l 0xBFl;
      Assembly.[ i (Jmp (l "three_rest")); Label (l "three_ed") ];
      second 0x80l 0x9Fl;
      [ Assembly.Label (l "three_rest") ];
      continuation 2;
      valid 3l 1l;
      [ Assembly.Label (l "two") ];
      second 0x80l 0xBFl;
      valid 2l 1l;
      [ Assembly.Label (l "one") ];
      valid 1l 1l;
      bad 1;
      bad 2;
      bad 3;
    ]

let c_string =
  let l s = "rt.c_string." ^ s in
  Assembly.
    [
      Function "rt.c_string";
      i (Mov_rr (R10, Rdi));
      i (Mov_rr (Rsi, Rdi));
      i (Alu32_rr (Xor, Rcx, Rcx));
      i (Alu32_rr (Xor, R11, R11));
      i (Test_rr (R10, R10));
      i (Jcc (E, l "counted"));
      Label (l "count");
      i (Load_byte (Rax, at Rsi));
      i (Test_rr (Rax, Rax));
      i (Jcc (E, l "counted"));
      i (Call "rt.utf8_step");
      i (Alu_rr (Add, Rsi, Rax));
      i (Test_rr (Rdx, Rdx));
      i (Jcc (E, l "count_bad"));
      i (Alu_rr (Add, Rcx, Rax));
      i (Alu_rr (Add, R11, Rdx));
      i (Jmp (l "count"));
      Label (l "count_bad");
      i (Alu_ri (Add, Rcx, 3l));
      i (Alu_ri (Add, R11, 1l));
      i (Jmp (l "count"));
      Label (l "counted");
      i (Push Rcx);
      i (Push R11);
      i (Lea (Rdi, at ~displacement:16l Rcx));
      i (Mov_r32_imm (Rsi, string_kind));
      i (Call "rt.allocate");
      i (Pop R11);
      i (Pop Rcx);
      i (Store (at Rax, R11));
      i (Store (at ~displacement:8l Rax, Rcx));
      i (Mov_rr (R9, Rax));
      i (Lea (Rdi, at ~displacement:16l Rax));
      i (Mov_rr (Rsi, R10));
      i (Test_rr (R10, R10));
      i (Jcc (E, l "copied"));
      Label (l "copy");
      i (Load_byte (Rax, at Rsi));
      i (Test_rr (Rax, Rax));
      i (Jcc (E, l "copied"));
      i (Call "rt.utf8_step");
      i (Test_rr (Rdx, Rdx));
      i (Jcc (E, l "copy_bad"));
      i (Mov_rr (Rcx, Rax));
      i (Call "rt.copy_bytes");
      i (Jmp (l "copy"));
      Label (l "copy_bad");
      i (Alu_rr (Add, Rsi, Rax));
      i (Mov_r32_imm (Rdx, 0xEFl));
      i (Store_byte (at Rdi, Rdx));
      i (Mov_r32_imm (Rdx, 0xBFl));
      i (Store_byte (at ~displacement:1l Rdi, Rdx));
      i (Mov_r32_imm (Rdx, 0xBDl));
      i (Store_byte (at ~displacement:2l Rdi, Rdx));
      i (Alu_ri (Add, Rdi, 3l));
      i (Jmp (l "copy"));
      Label (l "copied");
      i (Mov_rr (Rax, R9));
      i Ret;
    ]

let arguments =
  let l s = "rt.arguments." ^ s in
  List.concat_map Fun.id
    [
      Assembly.
        [
          Function "rt.arguments";
          i (Load (Rax, Rip_label "rt.arguments_array"));
          i (Test_rr (Rax, Rax));
          i (Jcc (E, l "make"));
          i Ret;
          Label (l "make");
        ];
      pushed [ Rbx; R12; R13 ];
      Assembly.
        [
          i (Load (Rax, Rip_label "rt.start_stack"));
          i (Load (Rbx, at Rax));
          i (Alu32_rr (Xor, Rdi, Rdi));
          i (Mov_r32_imm (Rsi, 8l));
          i (Call "rt.array_new");
          i (Mov_rr (R12, Rax));
          i (Alu32_rr (Xor, Rdi, Rdi));
          i (Test_rr (Rbx, Rbx));
          i (Jcc (E, l "path"));
          i (Load (Rax, Rip_label "rt.start_stack"));
          i (Load (Rdi, at ~displacement:8l Rax));
          Label (l "path");
          i (Call "rt.c_string");
          i (Mov_rr (R13, Rax));
          i (Mov_rr (Rdi, R12));
          i (Mov_rr (Rsi, R13));
          i (Mov_r32_imm (Rdx, 8l));
          i (Call "rt.array_push");
          i (Mov_rr (Rdi, R12));
          i (Mov_rr (Rsi, R13));
          i (Mov_r32_imm (Rdx, 8l));
          i (Call "rt.array_push");
          i (Mov_r32_imm (R13, 1l));
          Label (l "next");
          i (Alu_rr (Cmp, R13, Rbx));
          i (Jcc (Ae, l "made"));
          i (Load (Rax, Rip_label "rt.start_stack"));
          i (Load (Rdi, Memory { base = Some Rax; index = Some (R13, 8); displacement = 8l }));
          i (Call "rt.c_string");
          i (Mov_rr (Rdi, R12));
          i (Mov_rr (Rsi, Rax));
          i (Mov_r32_imm (Rdx, 8l));
          i (Call "rt.array_push");
          i (Alu_ri (Add, R13, 1l));
          i (Jmp (l "next"));
          Label (l "made");
          i (Store (Rip_label "rt.arguments_array", R12));
          i (Mov_rr (Rax, R12));
        ];
      popped [ Rbx; R12; R13 ];
      [ i Ret ];
    ]

let slice =
  let l s = "rt.slice." ^ s in
  let normalized r =
    [ i (Mov_rr (Rax, r)); i (Alu_rr (Add, Rax, R8)); i (Test_rr (r, r)); i (Cmov (S, r, Rax));
      i (Alu32_rr (Xor, R11, R11)); i (Test_rr (r, r)); i (Cmov (S, r, R11));
      i (Alu_rr (Cmp, r, R8)); i (Cmov (G, r, R8)) ]
  in
  let walked target name =
    Assembly.
      [
        Label (l (name ^ "_loop"));
        i (Alu_rr (Cmp, Rcx, target));
        i (Jcc (Ae, l (name ^ "_found")));
        i (Load_byte (R8, Memory { base = Some Rax; index = Some (Rdi, 1); displacement = 0l }));
        i (Alu_ri (Cmp, R8, 0x80l));
        i (Jcc (B, l (name ^ "_one")));
        i (Alu_ri (Cmp, R8, 0xE0l));
        i (Jcc (B, l (name ^ "_two")));
        i (Alu_ri (Cmp, R8, 0xF0l));
        i (Jcc (B, l (name ^ "_three")));
        i (Lea (R8, at ~displacement:1l Rcx));
        i (Alu_rr (Cmp, R8, target));
        i (Jcc (E, l "stop"));
        i (Alu_ri (Add, Rcx, 2l));
        i (Alu_ri (Add, Rdi, 4l));
        i (Jmp (l (name ^ "_loop")));
        Label (l (name ^ "_three"));
        i (Alu_ri (Add, Rdi, 1l));
        Label (l (name ^ "_two"));
        i (Alu_ri (Add, Rdi, 1l));
        Label (l (name ^ "_one"));
        i (Alu_ri (Add, Rdi, 1l));
        i (Alu_ri (Add, Rcx, 1l));
        i (Jmp (l (name ^ "_loop")));
        Label (l (name ^ "_found"));
      ]
  in
  List.concat_map Fun.id
    [
      Assembly.[ Function "rt.slice"; i (Mov_rr (R10, Rdi)); i (Load (R8, at R10)) ];
      normalized Rsi;
      normalized Rdx;
      Assembly.
        [
          i (Alu_rr (Cmp, Rdx, Rsi));
          i (Cmov (L, Rdx, Rsi));
          i (Alu32_rr (Xor, R11, R11));
          i (Alu32_rr (Xor, R9, R9));
          i (Alu_rr (Cmp, Rdx, Rsi));
          i (Jcc (E, l "make"));
          i (Load (Rcx, at ~displacement:8l R10));
          i (Alu_rr (Cmp, Rcx, R8));
          i (Jcc (Ne, l "walk"));
          i (Mov_rr (R11, Rsi));
          i (Mov_rr (R9, Rdx));
          i (Jmp (l "make"));
          Label (l "walk");
          i (Lea (Rax, at ~displacement:16l R10));
          i (Alu32_rr (Xor, Rcx, Rcx));
          i (Alu32_rr (Xor, Rdi, Rdi));
        ];
      walked Rsi "start";
      [ Assembly.Instruction (Mov_rr (R11, Rdi)) ];
      walked Rdx "end";
      Assembly.
        [
          i (Mov_rr (R9, Rdi));
          Label (l "make");
          i (Mov_rr (Rax, Rdx));
          i (Alu_rr (Sub, Rax, Rsi));
          i (Push Rax);
          i (Mov_rr (Rax, R9));
          i (Alu_rr (Sub, Rax, R11));
          i (Push Rax);
          i (Push R11);
          i (Lea (Rdi, at ~displacement:16l Rax));
          i (Mov_r32_imm (Rsi, string_kind));
          i (Call "rt.allocate");
          i (Pop R11);
          i (Pop Rcx);
          i (Pop Rdx);
          i (Store (at Rax, Rdx));
          i (Store (at ~displacement:8l Rax, Rcx));
          i (Mov_rr (R9, Rax));
          i (Lea (Rdi, at ~displacement:16l Rax));
          i (Lea (Rsi, at ~displacement:16l R10));
          i (Alu_rr (Add, Rsi, R11));
          i (Call "rt.copy_bytes");
          i (Mov_rr (Rax, R9));
          i Ret;
          Label (l "stop");
          i (Lea (Rsi, Rip_label "rt.slice_stop_text"));
          i (Mov_r32_imm (Rdx, Int32.of_int (String.length Stop_texts.slice_inside_pair + 1)));
          i (Jmp "rt.trap");
        ];
    ]

let poisoned =
  let text = "x86 check build: a freed string shared or dropped\n" in
  Assembly.
    [
      Function "rt.poisoned";
      i (Lea (Rsi, Rip_label "rt.poisoned_text"));
      i (Mov_r32_imm (Rdx, Int32.of_int (String.length text)));
      i (Jmp "rt.trap");
      Label "rt.poisoned_text";
      Data text;
    ]

let out_of_memory =
  let text = Stop_texts.out_of_memory in
  List.concat_map Fun.id
    [
      Assembly.
        [
          Function "rt.out_of_memory";
          i (Call "rt.flush");
          i (Mov_r32_imm (Rdi, 2l));
          i (Lea (Rsi, Rip_label "rt.out_of_memory_text"));
          i (Mov_r32_imm (Rdx, Int32.of_int (String.length text)));
          i (Call "rt.write_all");
        ];
      exited 1l;
    ]

let constant_string label text =
  let words = Bytes.create 16 in
  Bytes.set_int64_le words 0 (Int64.of_int (String.length text));
  Bytes.set_int64_le words 8 (Int64.of_int (String.length text));
  Assembly.[ Align 8; Label label; Data (Bytes.to_string words ^ text) ]

let routines ?(heap_cap = heap_cap) ?(poison = false) () =
  List.concat_map Fun.id
    [
      write_all; flush; write_text; print_i64; print_boolean; print_string; exit_routine; trap; guard; overflow; heap_init heap_cap; allocate;
      free ~poison; text_shared ~poison; text_dropped ~poison; poisoned; copy_bytes; concat; append; integer_text; boolean_text; strings_equal; string_order; array_new; array_push; join; utf8_step; c_string; arguments;
      trap_value; trap_string; number_of_text; slice; remainder;
      out_of_memory;
    ]

let texts =
  List.concat_map Fun.id
    [
      Assembly.[ Align 8; Label "rt.true"; Data "true"; Label "rt.false"; Data "false" ];
      constant_string "rt.true_string" "true";
      constant_string "rt.false_string" "false";
      Assembly.[ Label "rt.out_of_memory_text"; Data Stop_texts.out_of_memory ];
      Assembly.[ Label "rt.number_stop_text"; Data (Stop_texts.number_of_text ^ "\n") ];
      Assembly.[ Label "rt.slice_stop_text"; Data (Stop_texts.slice_inside_pair ^ "\n") ];
    ]
let zeroed =
  Assembly.
    [
      Bss ("rt.out", output_capacity);
      Bss ("rt.out_length", 8);
      Bss ("rt.digits", 32);
      Bss ("rt.signal_stack", signal_stack_size);
      Bss ("rt.signal_stack_record", 24);
      Bss ("rt.overflow_action", 32);
      Bss ("rt.heap", 8);
      Bss ("rt.heap_end", 8);
      Bss ("rt.heap_base", 8);
      Bss ("rt.free_lists", 8 * 33);
      Bss ("rt.start_stack", 8);
      Bss ("rt.arguments_array", 8);
    ]
