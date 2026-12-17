(* The wasm backend's encoder (wasm/): every expect of roc-js-interpreter's
   wasm/roc/Wasm.roc ported as a case, the same input and the same bytes
   (the specification's encodings: each opcode, LEB128 at its edges, small
   modules section by section), and Names.roc's two expects of the name
   section. Then the encoder's and Code's own rules, each beside a near
   miss. Its line: `ENCODE: N of N cases`. *)

open Wasm_backend

let failures = ref 0
let checks = ref 0

let check what truth =
  incr checks;
  if not truth then begin
    incr failures;
    Printf.printf "FAIL %s\n" what
  end

(* Bytes as hex, two lowercase digits a byte, a space between bytes. *)
let hex_text bytes =
  let out = Buffer.create (3 * String.length bytes) in
  String.iteri (fun i c ->
      if i > 0 then Buffer.add_char out ' ';
      Buffer.add_string out (Printf.sprintf "%02x" (Char.code c)))
    bytes;
  Buffer.contents out

let check_hex what got expected =
  incr checks;
  if got <> expected then begin
    incr failures;
    Printf.printf "FAIL %s\n  got      %s\n  expected %s\n" what got expected
  end

let written write value =
  let buffer = Buffer.create 16 in
  write buffer value;
  Buffer.contents buffer

let instruction_hex instruction = hex_text (written Encode.write_instruction instruction)

(* The module's bytes past the magic and the version. *)
let sections_hex wasm =
  let bytes = Encode.module_bytes wasm in
  hex_text (String.sub bytes 8 (String.length bytes - 8))

let func = Func_index.of_int
let type_index = Type_index.of_int
let local = Local_index.of_int
let i32 value = Wasm_i32.of_int32 (Int32.of_int value)

let code ?(locals = []) ?name body : Wasm_module.code =
  { code_type_index = type_index 0; locals; body = Array.of_list body; code_name = name }

(* Wasm.roc's expects of whole modules and of a code entry. *)
let modules () =
  let open Wasm_module in
  check_hex "a module with nothing in it is the magic and the version" (hex_text (Encode.module_bytes empty))
    "00 61 73 6d 01 00 00 00";
  check_hex "one function exported as f, doing nothing"
    (hex_text (Encode.module_bytes { empty with
                                     types = [ { parameters = []; results = [] } ];
                                     codes = [ code [] ];
                                     exports = [ { export_name = "f"; target = Function (func 0) } ] }))
    (String.concat " " [ "00 61 73 6d 01 00 00 00"; "01 04 01 60 00 00"; "03 02 01 00"; "07 05 01 01 66 00 00";
                         "0a 04 01 02 00 0b" ]);
  check_hex "an import, a memory exported, and a data segment"
    (sections_hex { empty with
                    types = [ { parameters = [ I32 ]; results = [ I64 ] } ];
                    function_imports = [ { module_name = "m"; name = "g"; type_index = type_index 0 } ];
                    memories = [ Limits.memory ~min_pages:2 ];
                    exports = [ { export_name = "mem"; target = Memory (Memory_index.of_int 0) } ];
                    data_segments = [ { data_offset = i32 16; bytes = "ok" } ] })
    (String.concat " " [ "01 06 01 60 01 7f 01 7e"; "02 07 01 01 6d 01 67 00 00"; "05 03 01 00 02";
                         "07 07 01 03 6d 65 6d 02 00"; "0b 08 01 00 41 10 0b 02 6f 6b" ]);
  check_hex "a call through a table: the table before the elements, the elements before the code"
    (sections_hex { empty with
                    types = [ { parameters = []; results = [ I32 ] } ];
                    codes = [ code [ I32_const (i32 7) ];
                              code [ I32_const (i32 0); Call_indirect (type_index 0, Table_index.of_int 0) ] ];
                    tables = [ Limits.table ~min_size:1 ];
                    element_segments = [ { element_offset = i32 0; functions = [ func 0 ] } ] })
    (String.concat " " [ "01 05 01 60 00 01 7f"; "03 03 02 00 00"; "04 04 01 70 00 01"; "09 07 01 00 41 00 0b 01 00";
                         "0a 0e 02 04 00 41 07 0b 07 00 41 00 11 00 00 0b" ]);
  check_hex "two globals: a mutable i64 of -1, a constant f64 of 1.5"
    (sections_hex { empty with
                    globals = [ { mutability = Mutable; initial_value = Initial_i64 (-1L) };
                                { mutability = Constant; initial_value = Initial_f64 1.5 } ] })
    (String.concat " " [ "06 12 02"; "7e 01 42 7f 0b"; "7c 00 44 00 00 00 00 00 00 f8 3f 0b" ]);
  (* Wasm.roc wrote one group a local, so its bytes were
     "28 02 01 7f 01 7f ...": 40 bytes, two groups of one i32. The encoder
     groups runs of one type, so the two i32s are one group, "01 02 7f",
     and the entry is 38 bytes. *)
  check_hex "a body with a block, a loop and an if, each closed by End (its i32s one group)"
    (hex_text (written Encode.write_code_entry
                 (code ~locals:[ I32; I32 ]
                    [ I32_const (i32 3); Local_set (local 0);
                      Block Empty; Loop Empty;
                      Local_get (local 0); Numeric I32_eqz; Br_if 1;
                      Local_get (local 0); I32_const (i32 1); Numeric I32_sub; Local_set (local 0);
                      Br 0; End; End;
                      Local_get (local 0); Numeric I32_eqz; If Empty;
                      I32_const (i32 1); Local_set (local 1); End ])))
    ("26 " ^ String.concat " " [ "01 02 7f"; "41 03 21 00"; "02 40 03 40 20 00 45 0d 01 20 00 41 01 6b 21 00 0c 00 0b 0b";
                                 "20 00 45 04 40 41 01 21 01 0b 0b" ]);
  check_hex "a code entry: its size, its locals one group each, its body and end"
    (hex_text (written Encode.write_code_entry (code ~locals:[ I32; F64 ] [ Local_get (local 0); Drop ])))
    "09 02 01 7f 01 7c 20 00 1a 0b";
  check_hex "a name is its UTF-8 bytes after their count, which is not its letters'"
    (hex_text (written Encode.write_name "\xc3\xa9")) "02 c3 a9"

(* Wasm.roc's expects of each instruction's bytes, the specification's
   5.4. *)
let instructions () =
  let cases : (Wasm_instr.t * string) list = [
    (* Control, 5.4.1. A type index as a block type is a signed 33-bit
       LEB128, so 64 takes two bytes. *)
    Unreachable, "00"; Nop, "01"; Block Empty, "02 40"; Loop (Value F64), "03 7c"; If (Value I32), "04 7f";
    Block (Type_index (type_index 3)), "02 03"; Block (Type_index (type_index 64)), "02 c0 00";
    Else, "05"; End, "0b"; Br 0, "0c 00"; Br_if 2, "0d 02";
    Br_table ([| 0; 2 |], 1), "0e 02 00 02 01"; Br_table ([||], 0), "0e 00 00";
    Return, "0f"; Call (func 300), "10 ac 02"; Call_indirect (type_index 5, Table_index.of_int 0), "11 05 00";
    (* Parametric, 5.4.2. *)
    Drop, "1a"; Select, "1b";
    (* Variables, 5.4.3. *)
    Local_get (local 1), "20 01"; Local_set (local 2), "21 02"; Local_tee (local 3), "22 03";
    Global_get (Global_index.of_int 0), "23 00"; Global_set (Global_index.of_int 129), "24 81 01";
    (* Memory, 5.4.6: the alignment's exponent, then the offset. *)
    Load (Memory_access.load I32_load ~align:2 ~offset:200), "28 02 c8 01";
    Load (Memory_access.load I64_load ~align:3 ~offset:8), "29 03 08";
    Load (Memory_access.load F64_load ~align:3 ~offset:0), "2b 03 00";
    Load (Memory_access.load I32_load8_u ~align:0 ~offset:1), "2d 00 01";
    Load (Memory_access.load I64_load32_u ~align:2 ~offset:0), "35 02 00";
    Store (Memory_access.store I32_store ~align:2 ~offset:4), "36 02 04";
    Store (Memory_access.store I64_store ~align:3 ~offset:16), "37 03 10";
    Store (Memory_access.store F64_store ~align:3 ~offset:24), "39 03 18";
    Store (Memory_access.store I32_store8 ~align:0 ~offset:0), "3a 00 00";
    Memory_size, "3f 00"; Memory_grow, "40 00";
    (* Constants, 5.4.7: integers in signed LEB128, a double's bits least
       significant byte first (0.1 is 0x3FB999999999999A). *)
    I32_const (i32 0), "41 00"; I32_const (i32 (-1)), "41 7f"; I32_const (i32 64), "41 c0 00";
    I32_const (Wasm_i32.of_int32 Int32.min_int), "41 80 80 80 80 78"; I64_const (-65L), "42 bf 7f";
    F64_const 1.0, "44 00 00 00 00 00 00 f0 3f"; F64_const 0.1, "44 9a 99 99 99 99 99 b9 3f";
    F64_const (-2.0), "44 00 00 00 00 00 00 00 c0";
    (* Numeric, 5.4.7: one opcode each, no immediate. *)
    Numeric I32_eqz, "45"; Numeric I32_eq, "46"; Numeric I32_ne, "47"; Numeric I32_lt_s, "48";
    Numeric I32_lt_u, "49"; Numeric I32_gt_s, "4a"; Numeric I32_gt_u, "4b"; Numeric I32_le_s, "4c";
    Numeric I32_le_u, "4d"; Numeric I32_ge_s, "4e"; Numeric I32_ge_u, "4f";
    Numeric I64_eqz, "50"; Numeric I64_eq, "51"; Numeric I64_ne, "52"; Numeric I64_lt_s, "53";
    Numeric I64_lt_u, "54"; Numeric I64_gt_s, "55"; Numeric I64_gt_u, "56"; Numeric I64_le_s, "57";
    Numeric I64_le_u, "58"; Numeric I64_ge_s, "59"; Numeric I64_ge_u, "5a";
    Numeric F64_eq, "61"; Numeric F64_ne, "62"; Numeric F64_lt, "63"; Numeric F64_gt, "64";
    Numeric F64_le, "65"; Numeric F64_ge, "66";
    Numeric I32_clz, "67"; Numeric I32_ctz, "68"; Numeric I32_popcnt, "69"; Numeric I32_add, "6a";
    Numeric I32_sub, "6b"; Numeric I32_mul, "6c"; Numeric I32_div_s, "6d"; Numeric I32_div_u, "6e";
    Numeric I32_rem_s, "6f"; Numeric I32_rem_u, "70"; Numeric I32_and, "71"; Numeric I32_or, "72";
    Numeric I32_xor, "73"; Numeric I32_shl, "74"; Numeric I32_shr_s, "75"; Numeric I32_shr_u, "76";
    Numeric I32_rotl, "77"; Numeric I32_rotr, "78";
    Numeric I64_clz, "79"; Numeric I64_ctz, "7a"; Numeric I64_popcnt, "7b"; Numeric I64_add, "7c";
    Numeric I64_sub, "7d"; Numeric I64_mul, "7e"; Numeric I64_div_s, "7f"; Numeric I64_div_u, "80";
    Numeric I64_rem_s, "81"; Numeric I64_rem_u, "82"; Numeric I64_and, "83"; Numeric I64_or, "84";
    Numeric I64_xor, "85"; Numeric I64_shl, "86"; Numeric I64_shr_s, "87"; Numeric I64_shr_u, "88";
    Numeric I64_rotl, "89"; Numeric I64_rotr, "8a";
    Numeric F64_abs, "99"; Numeric F64_neg, "9a"; Numeric F64_ceil, "9b"; Numeric F64_floor, "9c";
    Numeric F64_trunc, "9d"; Numeric F64_nearest, "9e"; Numeric F64_sqrt, "9f"; Numeric F64_add, "a0";
    Numeric F64_sub, "a1"; Numeric F64_mul, "a2"; Numeric F64_div, "a3"; Numeric F64_min, "a4";
    Numeric F64_max, "a5"; Numeric F64_copysign, "a6";
    Numeric I32_wrap_i64, "a7"; Numeric I32_trunc_f64_s, "aa"; Numeric I32_trunc_f64_u, "ab";
    Numeric I64_extend_i32_s, "ac"; Numeric I64_extend_i32_u, "ad"; Numeric I64_trunc_f64_s, "b0";
    Numeric I64_trunc_f64_u, "b1"; Numeric F64_convert_i32_s, "b7"; Numeric F64_convert_i32_u, "b8";
    Numeric F64_convert_i64_s, "b9"; Numeric F64_convert_i64_u, "ba"; Numeric I64_reinterpret_f64, "bd";
    Numeric F64_reinterpret_i64, "bf"; Numeric F32_demote_f64, "b6"; Numeric F64_promote_f32, "bb";
    (* The saturating truncations: the prefix 0xFC, then the operation's
       number as an unsigned LEB128. *)
    Numeric I32_trunc_sat_f64_s, "fc 02"; Numeric I32_trunc_sat_f64_u, "fc 03";
    Numeric I64_trunc_sat_f64_s, "fc 06"; Numeric I64_trunc_sat_f64_u, "fc 07";
    (* memory.copy is the prefix's operation 10, then the two memories'
       indices, both memory 0. *)
    Memory_copy, "fc 0a 00 00";
  ] in
  List.iter (fun (instruction, expected) ->
      check_hex ("instruction " ^ expected) (instruction_hex instruction) expected)
    cases

let bytes_hex list = hex_text (String.concat "" (List.rev (List.rev_map (fun b -> String.make 1 (Char.chr b)) list)))
let repeated count byte = String.concat " " (List.init count (fun _ -> Printf.sprintf "%02x" byte))

(* Wasm.roc's LEB128 expects: unsigned and signed at the edges of each
   byte count, either sign, the specification's example, and the 64-bit
   limits. *)
let leb128 () =
  let unsigned value = hex_text (written Leb.write_unsigned value) in
  let signed value = hex_text (written Leb.write_signed value) in
  check_hex "unsigned 0" (unsigned 0L) "00";
  check_hex "unsigned 127" (unsigned 127L) "7f";
  check_hex "unsigned 128" (unsigned 128L) (bytes_hex [ 0x80; 0x01 ]);
  check_hex "unsigned 16383" (unsigned 16383L) "ff 7f";
  check_hex "unsigned 16384" (unsigned 16384L) "80 80 01";
  check_hex "unsigned 624485, the specification's example" (unsigned 624485L) "e5 8e 26";
  check_hex "unsigned 2^64 - 1" (unsigned (-1L)) (repeated 9 0xFF ^ " 01");
  check_hex "unsigned appends: after 0xAA, 1"
    (hex_text (let buffer = Buffer.create 4 in Buffer.add_char buffer '\xAA'; Leb.write_unsigned buffer 1L; Buffer.contents buffer))
    "aa 01";
  check_hex "signed 0" (signed 0L) "00";
  check_hex "signed 63" (signed 63L) "3f";
  check_hex "signed 64" (signed 64L) "c0 00";
  check_hex "signed 127" (signed 127L) "ff 00";
  check_hex "signed 128" (signed 128L) "80 01";
  check_hex "signed -1" (signed (-1L)) "7f";
  check_hex "signed -64" (signed (-64L)) "40";
  check_hex "signed -65" (signed (-65L)) "bf 7f";
  check_hex "signed -128" (signed (-128L)) "80 7f";
  check_hex "signed -123456" (signed (-123456L)) "c0 bb 78";
  check_hex "signed 2^63 - 1" (signed Int64.max_int) (repeated 9 0xFF ^ " 00");
  check_hex "signed -2^63" (signed Int64.min_int) (repeated 9 0x80 ^ " 7f")

(* Names.roc's two expects: a program of one function f after two
   imports, f function 2 and the program's own code function 3, main; then
   a runtime routine after them, function 4, runtime.r. Here the codes
   carry their names, so the input is two imports and the named codes. *)
let name_section () =
  let open Wasm_module in
  let imports = [ { module_name = "m"; name = "a"; type_index = type_index 0 };
                  { module_name = "m"; name = "b"; type_index = type_index 0 } ] in
  let named codes =
    let bytes = Encode.module_bytes { empty with
                                      types = [ { parameters = []; results = [] } ];
                                      function_imports = imports;
                                      codes } in
    let unnamed = Encode.module_bytes { empty with
                                        types = [ { parameters = []; results = [] } ];
                                        function_imports = imports;
                                        codes = List.rev (List.rev_map (fun c -> { c with code_name = None }) codes) } in
    let past = String.length unnamed in
    hex_text (String.sub bytes past (String.length bytes - past))
  in
  check_hex "the name section of f and main after two imports"
    (named [ code ~name:"f" []; code ~name:"main" [] ])
    "00 11 04 6e 61 6d 65 01 0a 02 02 01 66 03 04 6d 61 69 6e";
  check_hex "a runtime routine after them is function 4, runtime.r"
    (named [ code ~name:"f" []; code ~name:"main" []; code ~name:"runtime.r" [] ])
    ("00 1c 04 6e 61 6d 65 01 15 03 02 01 66 03 04 6d 61 69 6e 04 09 " ^ hex_text "runtime.r")

let ported = ref 0

(* [f] raises Invalid_argument. *)
let is_refused f : bool = match f () with _ -> false | exception Invalid_argument _ -> true

(* The encoder's and Code's own rules, each beside its near miss. *)
let own_rules () =
  check "a name that isn't UTF-8 is refused" (is_refused (fun () -> written Encode.write_name "\xff"));
  check "a body with a block left open is refused"
    (is_refused (fun () -> written Encode.write_code_entry (code [ Block Empty ])));
  check "an end with no block open is refused (the body's end is the encoder's)"
    (is_refused (fun () -> written Encode.write_code_entry (code [ End ])));
  check "an else outside an if is refused"
    (is_refused (fun () -> written Encode.write_code_entry (code [ Block Empty; Else; End ])));
  check "a branch past the body is refused" (is_refused (fun () -> written Encode.write_code_entry (code [ Br 1 ])));
  check "near miss: a branch to the body itself (depth 0, nothing open) is written"
    (hex_text (written Encode.write_code_entry (code [ Br 0 ])) = "04 00 0c 00 0b");
  (* Locals: each run of one type is a group. *)
  check_hex "locals i32 i32 f64 i32 are three groups: 2 i32, 1 f64, 1 i32"
    (hex_text (written Encode.write_code_entry (code ~locals:[ I32; I32; F64; I32 ] [])))
    "08 03 02 7f 01 7c 01 7f 0b";
  check_hex "near miss: no locals is zero groups" (hex_text (written Encode.write_code_entry (code []))) "02 00 0b";
  check_hex "a run of 200 i64s is one group, its length a two-byte LEB128"
    (hex_text (written Encode.write_code_entry (code ~locals:(List.init 200 (fun _ -> Value_type.I64)) [])))
    "05 01 c8 01 7e 0b";
  (* Indices are u32s. *)
  check "a negative index is refused" (is_refused (fun () -> Func_index.of_int (-1)));
  check "an index past 2^32 - 1 is refused" (is_refused (fun () -> Func_index.of_int (1 lsl 32)));
  check "near miss: the index 2^32 - 1 is made" (not (is_refused (fun () -> Type_index.of_int 0xFFFF_FFFF)));
  (* A load's or store's alignment is at most its operation's natural one. *)
  check "an i32.load aligned to 8 bytes (3) is refused"
    (is_refused (fun () -> Memory_access.load I32_load ~align:3 ~offset:0));
  check "near miss: an i32.load at its natural 2 is made" (not (is_refused (fun () -> Memory_access.load I32_load ~align:2 ~offset:0)));
  check "an alignment of 64, multi-memory's flag bit, is refused"
    (is_refused (fun () -> Memory_access.load I64_load ~align:64 ~offset:0));
  check "an i32.store8 aligned past a byte is refused" (is_refused (fun () -> Memory_access.store I32_store8 ~align:1 ~offset:0));
  check "near miss: an f64.store at its natural 3 is made" (not (is_refused (fun () -> Memory_access.store F64_store ~align:3 ~offset:0)));
  check "a negative alignment is refused" (is_refused (fun () -> Memory_access.load I32_load8_u ~align:(-1) ~offset:0));
  check "a memory offset past a u32 is refused" (is_refused (fun () -> Memory_access.load I32_load ~align:0 ~offset:0x1_0000_0000));
  check "near miss: the largest u32 offset is made" (not (is_refused (fun () -> Memory_access.load I32_load ~align:0 ~offset:0xFFFF_FFFF)));
  (* Limits: a table's entries a u32, a memory's pages at most 65536. *)
  check "a table of 2^33 entries is refused" (is_refused (fun () -> Limits.table ~min_size:(1 lsl 33)));
  check "near miss: a table of 2^32 - 1 entries is made" (not (is_refused (fun () -> Limits.table ~min_size:0xFFFF_FFFF)));
  check "a memory of 65537 pages is refused" (is_refused (fun () -> Limits.memory ~min_pages:65537));
  check "near miss: a memory of 65536 pages is made" (not (is_refused (fun () -> Limits.memory ~min_pages:65536)));
  check "a memory of -1 pages is refused" (is_refused (fun () -> Limits.memory ~min_pages:(-1)));
  (* The u32 writer: five bytes at most. *)
  check_hex "Leb.write_u32 at 2^32 - 1 is five bytes, as write_unsigned's"
    (hex_text (written Leb.write_u32 0xFFFF_FFFF)) (hex_text (written Leb.write_unsigned 0xFFFF_FFFFL));
  check_hex "near miss: Leb.write_u32 at 2^32 - 1 is ff ff ff ff 0f" (hex_text (written Leb.write_u32 0xFFFF_FFFF)) "ff ff ff ff 0f";
  check "Leb.write_u32 past 2^32 - 1 is refused" (is_refused (fun () -> written Leb.write_u32 (1 lsl 32)));
  check "Leb.write_u32 of a negative is refused" (is_refused (fun () -> written Leb.write_u32 (-1)));
  (* Code: depths from labels. The Wasm.roc body above, built by label. *)
  let built = Code.create () in
  Code.add built (I32_const (i32 3));
  Code.add built (Local_set (local 0));
  let exit = Code.block built Empty in
  let again = Code.loop built Empty in
  Code.add built (Local_get (local 0));
  Code.add built (Numeric I32_eqz);
  Code.br_if built exit;
  Code.add built (Local_get (local 0));
  Code.add built (I32_const (i32 1));
  Code.add built (Numeric I32_sub);
  Code.add built (Local_set (local 0));
  Code.br built again;
  Code.end_ built again;
  Code.end_ built exit;
  Code.add built (Local_get (local 0));
  Code.add built (Numeric I32_eqz);
  let reached = Code.if_ built Empty in
  Code.add built (I32_const (i32 1));
  Code.add built (Local_set (local 1));
  Code.end_ built reached;
  check_hex "Code by labels writes the same body as Wasm.roc's by depths"
    (hex_text (written Encode.write_code_entry
                 { (code ~locals:[ I32; I32 ] []) with body = Code.instructions built }))
    ("26 01 02 7f 41 03 21 00 02 40 03 40 20 00 45 0d 01 20 00 41 01 6b 21 00 0c 00 0b 0b "
     ^ "20 00 45 04 40 41 01 21 01 0b 0b");
  let closed = Code.create () in
  let gone = Code.block closed Empty in
  Code.end_ closed gone;
  check "a branch to a closed label is refused" (is_refused (fun () -> Code.br closed gone));
  let reopened = Code.block closed Empty in
  check "near miss: a new block at the old level is a new label" (is_refused (fun () -> Code.br closed gone));
  Code.br closed reopened;
  let inner = Code.loop closed Empty in
  check "closing a label that isn't the innermost is refused" (is_refused (fun () -> Code.end_ closed reopened));
  check "an else of a loop is refused" (is_refused (fun () -> Code.else_ closed inner));
  check "a body taken with a block open is refused" (is_refused (fun () -> Code.instructions closed));
  check "a branch through add is refused" (is_refused (fun () -> Code.add closed (Br 0)));
  Code.br_table closed [| inner; reopened |] reopened;
  Code.end_ closed inner;
  Code.end_ closed reopened;
  check_hex "br_table's depths from labels, inner 0 and outer 1"
    (hex_text (String.concat "" (Array.to_list (Array.map (fun i -> written Encode.write_instruction i) (Code.instructions closed)))))
    "02 40 0b 02 40 0c 00 03 40 0e 02 00 01 01 0b 0b";
  (* A label is good only in the builder that made it: two fresh builders
     give their first labels the same serial and level. *)
  let first = Code.create () in
  let second = Code.create () in
  let first_label = Code.block first Empty in
  let second_label = Code.block second Empty in
  check "a label from another builder is refused" (is_refused (fun () -> Code.br second first_label));
  check "near miss: the builder's own label at the same serial and level is taken"
    (not (is_refused (fun () -> Code.br second second_label)));
  check "closing another builder's label is refused" (is_refused (fun () -> Code.end_ second first_label));
  Code.end_ first first_label;
  Code.end_ second second_label;
  let branching = Code.create () in
  let test = Code.if_ branching Empty in
  Code.else_ branching test;
  check "a second else is refused" (is_refused (fun () -> Code.else_ branching test));
  Code.end_ branching test

let () =
  modules ();
  instructions ();
  leb128 ();
  name_section ();
  ported := !checks;
  own_rules ();
  Printf.printf "ENCODE: %d of %d cases (%d ported expects, %d own rules)\n" (!checks - !failures) !checks !ported
    (!checks - !ported);
  if !failures > 0 then exit 1
