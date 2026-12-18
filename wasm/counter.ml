open Wasm_module

let ends_block (instruction : Wasm_instr.t) =
  match instruction with
  | Loop _ | If _ | Else | End | Br_if _ | Br _ | Br_table _ | Return | Unreachable -> true
  | _ -> false

let counter_instructions global count : Wasm_instr.t list =
  [ Global_get global; I64_const (Int64.of_int count); Numeric I64_add; Global_set global ]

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

let counted_module (m : Wasm_module.t) =
  let global = Global_index.of_int (List.length m.globals) in
  { m with
    globals = List.rev ({ mutability = Mutable; initial_value = Initial_i64 0L } :: List.rev m.globals);
    exports = List.rev ({ export_name = "counted"; target = Global global } :: List.rev m.exports);
    codes = List.rev (List.rev_map (fun (code : code) -> { code with body = counted_body code.body global }) m.codes) }
