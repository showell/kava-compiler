(* The counted module: an exact dynamic count of the WebAssembly
   instructions a compiled program runs, the ruler both compilers are
   measured by. Ported exactly from roc-js-interpreter wasm/roc/Counter.roc
   (the wasm design's D9), so a module of ours and the Roc's module of the
   same program are counted by one rule and their counts compare.

   It takes a module and gives it one more global, a mutable i64 from 0
   exported as `counted`, and at the start of each block of each code the
   four instructions

       global.get g, i64.const n, i64.add, global.set g

   where n is the block's static count: the module's own instructions from
   that start to the next, the counter's four left out.

   Where a block starts: the body's first instruction; after a Loop (where
   a br to it lands); after an If (its arm on a nonzero test); after an
   Else (where a zero test lands); after an End (where a br to a block
   lands, and where an If with no Else goes on); after a Br_if (its fall
   through); after a Br, a Br_table, a Return and an Unreachable, which
   never fall through, so what follows is a block of its own. A Call
   returns to the instruction after it, so a block runs on through it; the
   callee's instructions are counted by its own counters, and an import's
   count nothing. A Block starts nothing. A start with no instruction
   before the next (the body's end, the encoder's) gets no counter. *)

open Wasm_module

(* Whether a block starts after [instruction]. *)
let ends_block (instruction : Wasm_instr.t) =
  match instruction with
  | Loop _ | If _ | Else | End | Br_if _ | Br _ | Br_table _ | Return | Unreachable -> true
  | _ -> false

(* The counter of a block of [count] instructions, into [global]. *)
let counter_instructions global count : Wasm_instr.t list =
  [ Global_get global; I64_const (Int64.of_int count); Numeric I64_add; Global_set global ]

(* A body cut at each block's start, in order, as (first, length) spans;
   no span is empty. *)
let block_spans (body : Wasm_instr.t array) =
  let spans = ref [] and first = ref 0 in
  Array.iteri
    (fun i instruction ->
      if ends_block instruction then begin
        spans := (!first, i + 1 - !first) :: !spans;
        first := i + 1
      end)
    body;
  if !first < Array.length body then spans := (!first, Array.length body - !first) :: !spans;
  List.rev !spans

(* A body with a counter at each block's start, counting into [global]. *)
let counted_body (body : Wasm_instr.t array) global =
  let out = ref [] in
  List.iter
    (fun (first, length) ->
      List.iter (fun instruction -> out := instruction :: !out) (counter_instructions global length);
      for i = first to first + length - 1 do
        out := body.(i) :: !out
      done)
    (block_spans body);
  Array.of_list (List.rev !out)

(* The module with every code's blocks counted into a new exported global,
   `counted`. *)
let counted_module (m : Wasm_module.t) =
  let global = Global_index.of_int (List.length m.globals) in
  { m with
    globals = List.rev ({ mutability = Mutable; initial_value = Initial_i64 0L } :: List.rev m.globals);
    exports = List.rev ({ export_name = "counted"; target = Global global } :: List.rev m.exports);
    codes = List.rev (List.rev_map (fun (code : code) -> { code with body = counted_body code.body global }) m.codes) }
