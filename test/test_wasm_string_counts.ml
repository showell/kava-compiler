(* The string counts' invariants (lowering_facts/string_counts.ml,
   wasm/frees_runtime.ml): every routine that makes a string writes its
   count of bytes' word whole (an i64 store at offset 0), never its low i32
   alone, so the word's high half, the string's count of holders past its
   first, starts at 0 even in a recycled block; and a Holding local's and a
   global's `s += x` lower to append, which writes in place when the count
   says the place is the string's one holder (the code review's findings 2
   and 8). Its line: `WASM STRING COUNTS: N of N cases`. *)

open Wasm_backend
open Wasm_lowering

let failures = ref 0
let checks = ref 0

let check what (ok : bool) =
  incr checks;
  if not ok then begin
    incr failures;
    Printf.printf "FAIL %s\n" what
  end

let is_word_store ~(op : Memory_access.store_op) (i : Wasm_instr.t) : bool =
  match i with Store s -> s.store_op = op && s.offset = String_layout.bytes_offset | _ -> false

(* A maker's body: the count of bytes' word written whole, never as an i32. *)
let maker name (body : Wasm_instr.t list) =
  check (name ^ ": writes its count of bytes' word as an i64") (List.exists (is_word_store ~op:I64_store) body);
  check (name ^ ": never writes the word's low i32 alone") (not (List.exists (is_word_store ~op:I32_store) body))

let makers () =
  let strings =
    Strings_runtime.routines ~allocate:1 ~concat3:1 ~heap:0 ~table:0 ~write:1 ~number_text:1 ~space:0 ~newline:0 ~scratch:0 ~trap:1 ~cut:0
      ~area:0 ~out_of_memory:0 ~free_body:Listing
  in
  maker "concat" strings.concat.body;
  maker "concat3" strings.concat3.body;
  maker "slice" strings.slice.body;
  maker "number_joined" strings.number_joined.body;
  Array.iteri
    (fun i (r : Runtime_routine.t) ->
      (* split's array holds pieces its own routine makes: a maker too. *)
      maker String_methods.names.(i) r.body)
    (String_methods.routines ~allocate:1 ~trap:1 ~new_array:1 ~value_push:1);
  maker "string_character" (String_reads.routines ~allocate:1).(String_reads.character_routine).body;
  maker "join" (Arrays_runtime.joining_instructions 1);
  maker "append"
    (Frees_runtime.routines ~first:0 ~allocate:1 ~free:1 ~lists_reset:1 ~table:0 ~heap:0 ~heap_start:0 ~free_body:Listing).(Frees_runtime.append_routine).body

(* Whether the code named [caller] calls the code named [callee]. *)
let calls (m : Wasm_module.t) ~caller ~callee : bool =
  let imports = List.length m.function_imports in
  let index name =
    let rec from k = function [] -> None | (c : Wasm_module.code) :: rest -> if c.code_name = Some name then Some k else from (k + 1) rest in
    from 0 m.codes
  in
  match index caller, index callee with
  | Some c, Some a ->
      let body = (List.nth m.codes c).body in
      Array.exists (fun (i : Wasm_instr.t) -> i = Wasm_instr.Call (Func_index.of_int (imports + a))) body
  | _ -> false

let appends name text ~caller =
  match Program_module.compiled ~file:"plant.kava" ~exports:[] ~keep:[] ~free_body:Listing text with
  | Compiled c -> check (name ^ ": its s += x calls append") (calls c.wasm ~caller ~callee:"append")
  | Kava_refused why -> check (name ^ ": kava refused: " ^ why) false
  | Lowering_refused r -> check (name ^ ": refused: " ^ r.what) false

let () =
  makers ();
  (* s is Holding: given a call's answer. *)
  appends "a Holding local"
    "function label(n: i64): string {\n  return \"L\" + n;\n}\nfunction main(): void {\n  let s: string = label(3);\n  for (let i: i64 = 0; i < 10; i++) s += \"x\";\n  console.log(s);\n}\nmain();\n"
    ~caller:"main";
  appends "a Holding local, s = s + x"
    "function label(n: i64): string {\n  return \"L\" + n;\n}\nfunction main(): void {\n  let s: string = label(3);\n  for (let i: i64 = 0; i < 10; i++) s = s + \"x\";\n  console.log(s);\n}\nmain();\n"
    ~caller:"main";
  appends "a global"
    "let s: string = \"\";\nfunction grow(): void {\n  s += \"x\";\n}\nfor (let i: i64 = 0; i < 10; i++) grow();\nconsole.log(s);\n"
    ~caller:"grow";
  Printf.printf "WASM STRING COUNTS: %d of %d cases\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
