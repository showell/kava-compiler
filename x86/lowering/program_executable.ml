type refusal = Refusals.refusal = { what : string; position : Lexer.source_position option; layer : Refusals.layer }

type check_write = { trap : Trap.t; branches : int; writes : int }

type executable = {
  bytes : string;
  census : Trap_census.counts;
  stub_branches : Trap.t list;
  unplaced_traps : Trap.t list;
  check_writes : check_write list;
}

type outcome = Compiled of executable | Kava_refused of string | Lowering_refused of refusal

let refusal_text (r : refusal) =
  let place = match r.position with Some p -> Printf.sprintf " (line %d, column %d)" p.line p.column | None -> "" in
  Printf.sprintf "not compiled yet: %s%s" r.what place

let stub_branches (selected : Select.selected) (items : Assembly.item list) : Ir.stub list =
  let by_label = Hashtbl.create 16 in
  List.iter (fun (label, stub) -> Hashtbl.replace by_label label stub) selected.stub_traps;
  List.filter_map (function Assembly.Instruction (X86_instr.Jcc (_, label)) -> Hashtbl.find_opt by_label label | _ -> None) items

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

let inlining_limits : Inlining.limits = { bound = 77; largest_hot = 160; growth = 2; largest_plan = 1600 }

let inlining_memory (facts : Program_facts.t) : Inlining.memory =
  {
    flat_receivers = (fun _ -> false);
    flat_literals = (fun _ -> false);
    owning_functions = [];
    proved_loops = (fun _ -> false);
    start_locals = (fun binding -> not (Global_uses.is_named facts.global_uses binding));
    replaced_bindings = (fun _ -> false);
  }

let inliner_off : Inlining.limits = { bound = 0; largest_hot = 0; growth = 0; largest_plan = 0 }

let string_counts facts (read : Kava_program.read) : Lowering_facts.String_counts.t =
  let answers : Escapes.backend_answers =
    { record_kind = (fun _ -> None); boxed = (fun _ -> false); flat_literal = (fun _ -> false); fresh_string_method = (fun _ -> false) }
  in
  let escapes = Escapes.of_program read facts ~answers in
  let owned = Owned_frees.of_program read facts escapes in
  let is_constant_text (e : Ast.expression) : bool = match e with Text _ | Template (_, [], _) -> true | _ -> false in
  String_counts.of_program read facts ~escapes ~in_reset_pass:(fun _ -> false) ~scalar_replaced:(fun _ -> false) ~owned ~answers ~is_constant_text
    ~keeps_slots:false

type counted_tree = {
  lifted : Kava_program.read;
  facts : Program_facts.t;
  counts : String_counts.t;
  tree : (Counted_tree.program, Counted_tree.refusal) result;
}

let counted_tree ~file (read : Kava_program.read) : counted_tree =
  let lifted = Comparators.lifted read in
  let facts = Program_facts.of_read ~exports:[] ~keep:[] lifted in
  let counts = string_counts facts lifted in
  let checks = Proved_checks.of_program ~file ~calls:(Call_graph.of_program facts lifted.compilers_tree) facts lifted in
  { lifted; facts; counts; tree = Counted_tree.of_program lifted facts counts checks.census }

let limited ?heap_cap ?poison ~limits ~file (read : Kava_program.read) : outcome =
  let read = Comparators.lifted read in
  let facts = Program_facts.of_read ~exports:[] ~keep:[] read in
  let inlining = Inlining.decided facts read.compilers_tree ~limits ~memory:(inlining_memory facts) in
  match Walk.unknown_builtins_refused read.compilers_tree.statements; string_counts facts read with
  | exception Refusals.Refused refusal -> Lowering_refused refusal
  | exception Facts_refusal.Refused { what; position } -> Lowering_refused { what; position; layer = Band }
  | counts -> (
      let checks = Proved_checks.of_program ~file ~calls:(Inlining.call_graph inlining) facts read in
      match Counted_tree.of_program read facts counts checks.census with
      | exception Refusals.Refused refusal -> Lowering_refused refusal
      | exception Facts_refusal.Refused { what; position } -> Lowering_refused { what; position; layer = Band }
      | Error (r : Counted_tree.refusal) -> Lowering_refused { Refusals.what = r.what; position = r.position; layer = Band }
      | Ok tree -> (
          match Walk.callees facts tree with
          | exception Refusals.Refused refusal -> Lowering_refused refusal
          | functions ->
          match Walk.program ~facts ~census:checks.census ~inlining ~functions ~statements:read.compilers_tree.statements tree with
          | program -> Compiled (executable ?heap_cap ?poison program ~census:checks.census)
          | exception Refusals.Refused refusal -> Lowering_refused refusal
          | exception Facts_refusal.Refused { what; position } -> Lowering_refused { what; position; layer = Band }))

let of_read ?heap_cap ?poison ~file read = limited ?heap_cap ?poison ~limits:inlining_limits ~file read

let compiled ?heap_cap ?poison ~file text : outcome =
  match Kava_program.read ~file text with
  | Error (refusal : Refusal.t) -> Kava_refused (Printf.sprintf "%s (line %d, column %d)" refusal.why refusal.position.line refusal.position.column)
  | Ok read -> of_read ?heap_cap ?poison ~file read
