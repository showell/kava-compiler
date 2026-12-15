(* The counted module (wasm/counter.ml): every expect of roc-js-interpreter's
   wasm/roc/Counter.roc ported as a case, the same input and the same
   bytes; then the counter's own rules, each beside a near miss. Its line:
   `COUNTER: N of N cases`. *)

open Wasm_backend

let failures = ref 0
let checks = ref 0

let check what truth =
  incr checks;
  if not truth then begin
    incr failures;
    Printf.printf "FAIL %s\n" what
  end

let hex_text bytes =
  let out = Buffer.create (3 * String.length bytes) in
  String.iteri
    (fun i c ->
      if i > 0 then Buffer.add_char out ' ';
      Buffer.add_string out (Printf.sprintf "%02x" (Char.code c)))
    bytes;
  Buffer.contents out

let check_same what got expected =
  incr checks;
  if got <> expected then begin
    incr failures;
    Printf.printf "FAIL %s\n  got      %s\n  expected %s\n" what got expected
  end

let local = Local_index.of_int
let i32 value = Wasm_i32.of_int32 (Int32.of_int value)
let lengths body = List.map snd (Counter.block_spans (Array.of_list body))

(* The bytes of a module whose one code's body is [body]: an instruction
   is held by its bytes, as Counter.roc's expects hold it. *)
let body_bytes (body : Wasm_instr.t array) =
  let open Wasm_module in
  Encode.module_bytes
    { empty with
      types = [ { parameters = []; results = [] } ];
      codes = [ { code_type_index = Type_index.of_int 0; locals = []; body; code_name = None } ] }

let counter g n : Wasm_instr.t list = [ Global_get g; I64_const (Int64.of_int n); Numeric I64_add; Global_set g ]

(* Counter.roc's four expects. *)
let roc_expects () =
  (* A count down of local 0, its blocks by hand: 5 + 8N. *)
  let loop : Wasm_instr.t list =
    [ Block Empty; Loop Empty; Local_get (local 0); Numeric I32_eqz; Br_if 1; Local_get (local 0); I32_const (i32 1);
      Numeric I32_sub; Local_set (local 0); Br 0; End; End ]
  in
  check "the count-down loop's blocks are [2, 3, 5, 1, 1]" (lengths loop = [ 2; 3; 5; 1; 1 ]);
  let g = Global_index.of_int 4 in
  let body : Wasm_instr.t list = [ I32_const (i32 1); If Empty; Nop; Else; Nop; End; Nop ] in
  let wanted =
    List.concat
      [ counter g 2; [ I32_const (i32 1); If Empty ]; counter g 2; [ Nop; Else ]; counter g 2; [ Nop; End ]; counter g 1; [ Nop ] ]
  in
  check_same "the counted body: each block's counter before it, into global 4"
    (hex_text (body_bytes (Counter.counted_body (Array.of_list body) g)))
    (hex_text (body_bytes (Array.of_list wanted)));
  check "an empty body has no counter" (Counter.counted_body [||] (Global_index.of_int 0) = [||]);
  check "a body ending in a block's start has none after it" (lengths [ Nop; Return ] = [ 2 ]);
  let bytes = Encode.module_bytes (Counter.counted_module Wasm_module.empty) in
  check_same "the counted module has one global more, a mutable i64 from 0, exported as `counted`"
    (hex_text (String.sub bytes 8 (String.length bytes - 8)))
    "06 06 01 7e 01 42 00 0b 07 0b 01 07 63 6f 75 6e 74 65 64 03 00"

(* The counter's own rules, each beside a near miss. *)
let own_rules () =
  let call : Wasm_instr.t = Call (Func_index.of_int 0) in
  check "a call runs on: one block" (lengths [ call; Nop; call ] = [ 3 ]);
  check "near miss: a br_if ends one" (lengths [ call; Br_if 0; call ] = [ 2; 1 ]);
  check "a block starts nothing" (lengths [ Block Empty; Nop; End ] = [ 3 ]);
  check "near miss: a loop starts one" (lengths [ Loop Empty; Nop; End ] = [ 1; 2 ]);
  check "after a br_table and an unreachable, a block of its own"
    (lengths [ Br_table ([| 0 |], 0); Nop; Unreachable; Nop ] = [ 1; 2; 1 ]);
  (* The new global is past the module's own, and the exports keep theirs first. *)
  let open Wasm_module in
  let m =
    { empty with
      globals = [ { mutability = Mutable; initial_value = Initial_i32 (i32 0) } ];
      exports = [ { export_name = "memory"; target = Memory (Memory_index.of_int 0) } ] }
  in
  let counted = Counter.counted_module m in
  check "the counted global is the last, index 1"
    (List.length counted.globals = 2
    && List.map (fun e -> e.export_name) counted.exports = [ "memory"; "counted" ]
    && (match (List.nth counted.exports 1).target with Global g -> (g :> int) = 1 | _ -> false))

let () =
  roc_expects ();
  own_rules ();
  Printf.printf "COUNTER: %d of %d cases\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
