(* A read kava program to a static x86-64 executable (the x86 design's X1
   and X2): the one entry. The lowering's facts (Program_facts, and
   Proved_checks, every backend's one entry for the census and the ranges
   and products under it), then the
   program's top-level statements walked into the IR (Walk, the allow-list
   of what is compiled, every other form refused by name: "not compiled
   yet"), selected (Select), allocated (Allocate) and placed after
   the entry's (Elf.entry) with the runtime (Runtime). *)

type refusal = Refusals.refusal = { what : string; position : Lexer.source_position option }

(* A compiled program: its executable's bytes; its trap census's counts,
   each trap's outcome among them; and the stub count (the X2 design's
   F5): each branch to a stub in the placed code, by its trap; the traps a
   check of stands in code the entry doesn't reach (Select places none of
   it); and each check written (a stub, per copy and per function body:
   the x23 review's F5) with how many branches reach it, placed or in
   unreached code: exactly the branches the check writes (Ir.check_writes;
   an unplaced check's, as written, since none of it is emitted). *)
type check_write = { trap : Trap.t; branches : int; writes : int }

type executable = {
  bytes : string;
  census : Trap_census.counts;
  stub_branches : Trap.t list;
  unplaced_traps : Trap.t list;
  check_writes : check_write list;
}

type outcome = Compiled of executable | Kava_refused of string | Lowering_refused of refusal

let supported =
  "x86 compiles a program's top-level statements and functions: integers and booleans, their operators, divTrunc, divFloor, \
   wrapI32 and Math's integer methods, numbers (IEEE's arithmetic, comparisons, truth, steps and compound assignments, an i32 widened, toNumber), strings (their `+` of strings, integers, booleans and numbers, templates, length, comparisons and truth), arrays of i64s, numbers, strings, booleans and such arrays (literals, items read and stored, length, push, for-of, a string[]'s join), process.argv, toI32 and toI64 of Number(s), a string's slice, if, while, do, for, switch on an integer or a string, break, continue, return, calls of the program's functions, String(x), and console.log of integers, booleans, strings and numbers"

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
(* Each branch to one of [selected]'s stubs in [items]. *)
let stub_branches (selected : Select.selected) (items : Assembly.item list) : Ir.stub list =
  let by_label = Hashtbl.create 16 in
  List.iter (fun (label, stub) -> Hashtbl.replace by_label label stub) selected.stub_traps;
  List.filter_map (function Assembly.Instruction (X86_instr.Jcc (_, label)) -> Hashtbl.find_opt by_label label | _ -> None) items

(* Each of a part's checks (its stubs), with the branches that reach it:
   placed, or in a block the entry doesn't reach (its check's writes, as
   written), and the branches its check writes. *)
let check_writes (selected : Select.selected) (branches : Ir.stub list) : check_write list =
  let reaching = Hashtbl.create 16 in
  let met n (s : Ir.stub) = Hashtbl.replace reaching s.stub (n + Option.value ~default:0 (Hashtbl.find_opt reaching s.stub)) in
  List.iter (met 1) branches;
  List.iter (fun (s : Ir.stub) -> met s.writes s) selected.unplaced_stubs;
  Long_lists.map
    (fun (_, (s : Ir.stub)) -> { trap = s.trap; branches = Option.value ~default:0 (Hashtbl.find_opt reaching s.stub); writes = s.writes })
    selected.stub_traps

let function_code name (graph : Ir.graph) : Assembly.item list * Assembly.item list * Select.selected * Ir.stub list =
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
  (code, selected.texts, selected, stub_branches selected allocation.items)

(* The executable of [program]: the entry (Elf.entry) installs the
   runtime's guard (Runtime.guard: a SIGSEGV flushes the buffer first), makes its frame (rbp, the spill
   slots and stack arguments, rsp 16-aligned; it never returns, so it
   saves nothing) and pins the range test's constants (r14 = 2^53 - 1, r15
   = 2^54 - 2), then runs the top-level statements, its stubs after it;
   then each function, the runtime, the texts and the zeroed words (the
   runtime's and the top-level bindings' the functions name). *)
let executable ?heap_cap ?poison (program : Walk.program) ~(census : Trap_census.census) : executable =
  let open X86_instr in
  let selected = Select.selected ~part:Elf.entry program.entry in
  let allocation = Allocate.allocated selected in
  let frame = ((allocation.slots + selected.outgoing) * 8 + 15) / 16 * 16 in
  let entry =
    Assembly.
      [
        Function Elf.entry;
        Instruction (Store (Rip_label "rt.start_stack", Register.Rsp));
        Instruction (Call "rt.guard");
        Instruction (Call "rt.heap_init");
        Instruction (Mov_rr (Register.Rbp, Register.Rsp));
        Instruction (Alu_ri (Sub, Register.Rsp, Int32.of_int frame));
        Instruction (Movabs (Select.range_offset, 0x1FFFFFFFFFFFFFL));
        Instruction (Movabs (Select.range_span, 0x3FFFFFFFFFFFFEL));
      ]
  in
  (* rt.number_text (Number_text's graph) and its table, when a part calls it. *)
  let calls_number_text (g : Ir.graph) : bool =
    List.exists (fun (b : Ir.block) -> List.exists (function Ir.Call { callee; _ } -> callee = Number_text.name | _ -> false) b.instructions) g.blocks
    || List.exists (fun (s : Ir.stub) -> s.prints_number) g.stubs
  in
  let numbers_written : bool = calls_number_text program.entry || List.exists (fun (_, g) -> calls_number_text g) program.functions in
  let routine_graphs = if numbers_written then [ (Number_text.name, Number_text.graph ()) ] else [] in
  let functions = Long_lists.map (fun (name, graph) -> function_code name graph) (Long_lists.append program.functions routine_graphs) in
  let code (c, _, _, _) = c and texts (_, t, _, _) = t in
  let parts = ([], [], selected, stub_branches selected allocation.items) :: functions in
  let words = Long_lists.map (fun word -> Assembly.Bss (word, 8)) program.words in
  let items =
    Long_lists.concat_map Fun.id
      (Long_lists.concat_map Fun.id
         [
           [ entry; allocation.items; selected.stubs ];
           Long_lists.map code functions;
           [ Runtime.routines ?heap_cap ?poison (); Runtime.texts; [ Assembly.Align 8 ]; selected.texts; (if numbers_written then Number_text.table_data else []) ];
           Long_lists.map texts functions;
           [ Runtime.zeroed; words ];
         ])
  in
  {
    bytes = Elf.executable (Elf.assembled items);
    census = Trap_census.counted census;
    stub_branches = Long_lists.map (fun (s : Ir.stub) -> s.trap) (Long_lists.concat_map Fun.id (Long_lists.map (fun (_, _, _, b) -> b) parts));
    unplaced_traps = Long_lists.concat_map (fun (_, _, (s : Select.selected), _) -> Long_lists.map (fun (u : Ir.stub) -> u.trap) s.unplaced_stubs) parts;
    check_writes = Long_lists.concat_map (fun (_, _, s, b) -> check_writes s b) parts;
  }

(* x86's inliner limits: wasm's numbers to start (the X2 design), tuned
   in X5 by measurement. *)
let inlining_limits : Inlining.limits = { bound = 77; largest_hot = 160; growth = 2; largest_plan = 1600 }

(* x86's memory facts for the inliner: it frees nothing, lays out no flat
   record, and its entry keeps every top-level binding no function names
   as its own (a register: Walk). *)
let inlining_memory (facts : Program_facts.t) : Inlining.memory =
  {
    flat_receivers = (fun _ -> false);
    flat_literals = (fun _ -> false);
    owning_functions = [];
    proved_loops = (fun _ -> false);
    start_locals = (fun binding -> not (Global_uses.is_named facts.global_uses binding));
    replaced_bindings = (fun _ -> false);
  }

(* The inliner off: no callee small or hot enough to copy. The growth
   probe x86-uninlined measures the rest of the backend with it, below
   the depth the inliner fills by design (scripts/compiler_growth.shale). *)
let inliner_off : Inlining.limits = { bound = 0; largest_hot = 0; growth = 0; largest_plan = 0 }

(* The memory facts' string counts (lowering_facts' String_counts), by
   x86's answers: no value records (Escapes' backend_answers: None, false,
   false; no string method of its own past slice, which Escapes knows by
   name); no proved loop's pass and no replaced literal; a constant is a
   literal or a template with nothing in it (each a Text_constant in the
   read-only image); and no slots, so every new string is Owned and its
   count alone frees it. *)
let string_counts facts (read : Kava_program.read) : Lowering_facts.String_counts.t =
  let answers : Escapes.backend_answers =
    { record_kind = (fun _ -> None); boxed = (fun _ -> false); flat_literal = (fun _ -> false); fresh_string_method = (fun _ -> false) }
  in
  let escapes = Escapes.of_program read facts ~answers in
  let owned = Owned_frees.of_program read facts escapes in
  let is_constant_text (e : Ast.expression) : bool = match e with Text _ | Template (_, [], _) -> true | _ -> false in
  String_counts.of_program read facts ~escapes ~in_reset_pass:(fun _ -> false) ~scalar_replaced:(fun _ -> false) ~owned ~answers ~is_constant_text
    ~keeps_slots:false

(* The executable of a program kava has read, by [limits] (the growth
   probes count this part alone). *)
let limited ?heap_cap ?poison ~limits ~file (read : Kava_program.read) : outcome =
  let read = Comparators.lifted read in
  let facts = Program_facts.of_read ~exports:[] ~keep:[] read in
  let inlining = Inlining.decided facts read.compilers_tree ~limits ~memory:(inlining_memory facts) in
  (* The builtins x86 doesn't compile, refused by name; then the facts
     (total: a form they don't read is their refusal, Facts_refusal, never
     a crash); then the one walk, which refuses what else x86 doesn't
     compile. *)
  let facts_refused what = Lowering_refused { Refusals.what; position = None } in
  match Walk.unknown_builtins_refused read.compilers_tree.statements; string_counts facts read with
  | exception Refusals.Refused refusal -> Lowering_refused refusal
  | exception Facts_refusal.Refused what -> facts_refused what
  | counts -> (
      let checks = Proved_checks.of_program ~file ~calls:(Inlining.call_graph inlining) facts read in
      match Walk.program ~facts ~census:checks.census ~inlining ~counts read.compilers_tree.statements with
      | program -> Compiled (executable ?heap_cap ?poison program ~census:checks.census)
      | exception Refusals.Refused refusal -> Lowering_refused refusal
      | exception Facts_refusal.Refused what -> facts_refused what)

(* The executable of a program kava has read: x86's own inliner limits. *)
let of_read ?heap_cap ?poison ~file read = limited ?heap_cap ?poison ~limits:inlining_limits ~file read

(* [heap_cap]: the heap's bytes, Runtime's 4 GiB unless a test asks fewer
   (its out-of-memory stop). *)
let compiled ?heap_cap ?poison ~file text : outcome =
  match Kava_program.read ~file text with
  | Error (refusal : Refusal.t) -> Kava_refused (Printf.sprintf "%s (line %d, column %d)" refusal.why refusal.position.line refusal.position.column)
  | Ok read -> of_read ?heap_cap ?poison ~file read
