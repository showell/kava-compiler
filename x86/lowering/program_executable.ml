(* A read kava program to a static x86-64 executable (the x86 design's X1
   and X2): the one entry. The lowering's facts (Program_facts, and
   Proved_checks, every backend's one entry for the census and the ranges
   and products under it), then the
   program's top-level statements walked into the IR (Walk, the allow-list
   of what is compiled, every other form refused by name: "not compiled
   yet"), selected (Select), allocated (Allocate) and placed after
   the entry's (Elf.entry) with the runtime (Runtime). *)

type refusal = Refusals.refusal = { what : string; position : Lexer.source_position option }

type outcome = Compiled of string | Kava_refused of string | Lowering_refused of refusal

let supported =
  "X2 compiles a program's top-level statements and functions: integers and booleans, their operators, divTrunc, divFloor, \
   wrapI32 and Math's integer methods, if, while, do, for, switch, break, continue, return, calls of the program's functions and console.log of integers, booleans and string literals"

(* A refusal's text, as the wasm lowering's (Lower_refusals.text) reads. *)
let refusal_text (r : refusal) =
  let place = match r.position with Some p -> Printf.sprintf " (line %d, column %d)" p.line p.column | None -> "" in
  Printf.sprintf "not compiled yet: %s; %s%s" r.what supported place

(* A function's code (the design's frames): `push rbp; mov rbp, rsp`, a
   push of each callee-saved register Allocate used, `sub rsp, frame`
   (its slots and its calls' stack arguments, rounded so that the return
   address, rbp, the pushes and the frame are 0 mod 16: rsp 16-aligned at
   every call), its blocks, then the epilogue every `return` reaches, the
   mirror, and its stubs; and its texts. *)
let function_code name (graph : Ir.graph) : Assembly.item list * Assembly.item list =
  let open X86_instr in
  let selected = Select.selected ~part:name graph in
  let allocation = Allocate.allocated selected in
  let pushes = List.length allocation.saved in
  let words = allocation.slots + selected.outgoing in
  let frame = 8 * (words + ((pushes + words) mod 2)) in
  let instructions = Long_lists.map (fun i -> Assembly.Instruction i) in
  let code =
    Long_lists.concat_map Fun.id
      [
        [ Assembly.Function name ];
        instructions [ Push Register.Rbp; Mov_rr (Register.Rbp, Register.Rsp) ];
        instructions (Long_lists.map (fun r -> Push r) allocation.saved);
        (if frame > 0 then instructions [ Alu_ri (Sub, Register.Rsp, Int32.of_int frame) ] else []);
        allocation.items;
        [ Assembly.Label (Select.return_label name) ];
        (if frame > 0 then instructions [ Alu_ri (Add, Register.Rsp, Int32.of_int frame) ] else []);
        instructions (List.rev_map (fun r -> Pop r) allocation.saved);
        instructions [ Pop Register.Rbp; Ret ];
        selected.stubs;
      ]
  in
  (code, selected.texts)

(* The executable of [program]: the entry (Elf.entry) makes its frame (rbp, the spill
   slots and stack arguments, rsp 16-aligned; it never returns, so it
   saves nothing) and pins the range test's constants (r14 = 2^53 - 1, r15
   = 2^54 - 2), then runs the top-level statements, its stubs after it;
   then each function, the runtime, the texts and the zeroed words (the
   runtime's and the top-level bindings' the functions name). *)
let executable (program : Walk.program) =
  let open X86_instr in
  let selected = Select.selected ~part:Elf.entry program.entry in
  let allocation = Allocate.allocated selected in
  let frame = ((allocation.slots + selected.outgoing) * 8 + 15) / 16 * 16 in
  let entry =
    Assembly.
      [
        Function Elf.entry;
        Instruction (Mov_rr (Register.Rbp, Register.Rsp));
        Instruction (Alu_ri (Sub, Register.Rsp, Int32.of_int frame));
        Instruction (Movabs (Select.range_offset, 0x1FFFFFFFFFFFFFL));
        Instruction (Movabs (Select.range_span, 0x3FFFFFFFFFFFFEL));
      ]
  in
  let functions = Long_lists.map (fun (name, graph) -> function_code name graph) program.functions in
  let words = Long_lists.map (fun word -> Assembly.Bss (word, 8)) program.words in
  let items =
    Long_lists.concat_map Fun.id
      (Long_lists.concat_map Fun.id
         [
           [ entry; allocation.items; selected.stubs ];
           Long_lists.map fst functions;
           [ Runtime.routines; Runtime.texts; [ Assembly.Align 8 ]; selected.texts ];
           Long_lists.map snd functions;
           [ Runtime.zeroed; words ];
         ])
  in
  Elf.executable (Elf.assembled items)

(* The executable of a program kava has read (the growth probes count
   this part alone). *)
let of_read ~file (read : Kava_program.read) : outcome =
  let read = Comparators.lifted read in
  let facts = Program_facts.of_read ~exports:[] read in
  let checks = Proved_checks.of_program ~file ~calls:(Call_graph.of_program facts read.compilers_tree) facts read in
  match Walk.program ~facts ~census:checks.census read.compilers_tree.statements with
  | program -> Compiled (executable program)
  | exception Refusals.Refused refusal -> Lowering_refused refusal

let compiled ~file text : outcome =
  match Kava_program.read ~file text with
  | Error (refusal : Refusal.t) -> Kava_refused (Printf.sprintf "%s (line %d, column %d)" refusal.why refusal.position.line refusal.position.column)
  | Ok read -> of_read ~file read
