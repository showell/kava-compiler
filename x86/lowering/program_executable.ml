(* A read kava program to a static x86-64 executable (the x86 design's X1
   and X2): the one entry. The lowering's facts made as wasm's are
   (Program_facts, the census with its ranges and products), then the
   program's top-level statements walked into the IR (Walk, the allow-list
   of what is compiled, every other form refused by name: "not compiled
   yet"), selected (Select), allocated (Allocate) and placed after
   `_start`'s entry with the runtime (Runtime). *)

type refusal = Refusals.refusal = { what : string; position : Lexer.source_position option }

type outcome = Compiled of string | Kava_refused of string | Lowering_refused of refusal

let supported =
  "X2 compiles a program's top-level statements: integers and booleans, their operators but division's and Math's calls, if, while, do, for, \
   switch, break, continue and console.log of integers, booleans and string literals"

(* A refusal's text, as the wasm lowering's (Lower_refusals.text) reads. *)
let refusal_text (r : refusal) =
  let place = match r.position with Some p -> Printf.sprintf " (line %d, column %d)" p.line p.column | None -> "" in
  Printf.sprintf "not compiled yet: %s; %s%s" r.what supported place

(* The executable of [graph] (the program's top-level statements): `_start`
   makes its frame (rbp, the spill slots, rsp 16-aligned) and pins the
   range test's constants (r14 = 2^53 - 1, r15 = 2^54 - 2), then runs the
   program's code, its stubs after it. *)
let executable (graph : Ir.graph) =
  let open X86_instr in
  let selected = Select.selected ~part:"_start" graph in
  let allocation = Allocate.allocated selected in
  let frame = (allocation.slots * 8 + 15) / 16 * 16 in
  let entry =
    Assembly.
      [
        Function "_start";
        Instruction (Mov_rr (Register.Rbp, Register.Rsp));
        Instruction (Alu_ri (Sub, Register.Rsp, Int32.of_int frame));
        Instruction (Movabs (Select.range_offset, 0x1FFFFFFFFFFFFFL));
        Instruction (Movabs (Select.range_span, 0x3FFFFFFFFFFFFEL));
      ]
  in
  let program =
    Long_lists.concat_map Fun.id [ entry; allocation.items; selected.stubs; Runtime.routines; Runtime.texts; [ Assembly.Align 8 ]; selected.texts; Runtime.zeroed ]
  in
  Elf.executable (Elf.assembled program)

let compiled ~file text : outcome =
  match Kava_program.read ~file text with
  | Error (refusal : Refusal.t) -> Kava_refused (Printf.sprintf "%s (line %d, column %d)" refusal.why refusal.position.line refusal.position.column)
  | Ok read -> (
      let read = Comparators.lifted read in
      let facts = Program_facts.of_read ~exports:[] read in
      let statements = read.compilers_tree.statements in
      let calls = Call_graph.of_program facts read.compilers_tree in
      let arrays = Constant_arrays.of_program facts calls statements in
      let ranges = Range_facts.of_program facts ~arrays statements in
      let products = Small_products.of_statements ranges statements in
      let census =
        Trap_census.census_of_traps ~messages:(Trap_texts.messages ~file read.typed.ruled.owned.reader.tokens) ~products ~ranges read.program_traps
      in
      match Walk.program ~facts ~census statements with
      | graph -> Compiled (executable graph)
      | exception Refusals.Refused refusal -> Lowering_refused refusal)
