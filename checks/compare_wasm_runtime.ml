(* The runtime's compare (the wasm design's tier R): holds wasm/runtime.ml
   and its routines to oracles/wasm/runtime/oracle/runtime.txt, the
   `wasm-runtime 2` oracle (its lines are read below, kind by kind), and
   writes the modules node validates and runs
   (scripts/wasm_runtime_compare.shale):

     compare_wasm_runtime <runtime.txt> <folder>

   Every oracle line is accounted for:
   - `area-bytes`: held to Memory_layout's bytes; its `numbers=1` is a
     module that keeps NumberText, so the area holds the table
     (Runtime's number_text_kept);
   - `body`: held to the routine at its offset, at its point (`first`,
     `area`) and variant, as Runtime.block gives it: a body or a stub, by
     Runtime.wanted; its `numbers=1` is a module that makes every deciding
     call (so number_text_kept), `numbers=0` one that calls only the
     remainder and boolean_print;
   - `kept`: Runtime.block's choice of body or stub for its calls, and the
     area's length;
   - `arguments` and `reads`: their routines, a body or a stub as
     Arguments' uses choose (Runtime_routine.chosen);
   - `constant`: Arguments' text, and the address its routines read.
   Every line the printer writes is expected (expected_keys, from its
   points, variants, calls, uses and offsets): one missing fails by name.
   It prints each difference and each missing line, then

     RUNTIME: b of B bodies and s of S stubs byte-identical; kept m of M; areas a of A; constants c of C

   and exits 1 on any. Into the folder it writes the modules node runs,
   each the four WASI imports, the 42 routines, its memory, the heap's and
   process.argv's globals and the area, each body exported by its name: the
   four body variants at the first point (Strings' reads after the block);
   the allocator's sequence's; the use-after-free plant's two (one
   listing its frees, one poisoning them); a heap module that frees and one that keeps
   (the arrays' and objects' scenarios); and an arguments module
   (Arguments' routines after the block, Number's text a constant). And
   manifest.txt for checks/wasm_runtime.mjs, whose header lists its kinds. *)

open Wasm_backend
open Wasm_module

let fail_usage () =
  prerr_endline "usage: compare_wasm_runtime <runtime.txt> <folder>";
  exit 2

let read_file path =
  let ic = open_in_bin path in
  let n = in_channel_length ic in
  let s = really_input_string ic n in
  close_in ic;
  s

let write_file path text =
  let oc = open_out_bin path in
  output_string oc text;
  close_out oc

(* Bytes as the oracle writes them: two lowercase hex digits a byte, `-`
   for none. *)
let oracle_hex s =
  if s = "" then "-"
  else begin
    let b = Buffer.create (2 * String.length s) in
    String.iter (fun c -> Buffer.add_string b (Printf.sprintf "%02x" (Char.code c))) s;
    Buffer.contents b
  end

let type_text : Value_type.t -> string = function
  | I32 -> "i32" | I64 -> "i64" | F32 -> "f32" | F64 -> "f64"

let types_text types = String.concat "," (Long_lists.map type_text types)

(* A routine as the oracle writes it: signature, locals, the body's hex. *)
let routine_text (routine : Runtime_routine.t) =
  let b = Buffer.create 256 in
  List.iter (Encode.write_instruction b) routine.body;
  Printf.sprintf "(%s)->(%s)\t%s\t%s"
    (types_text routine.signature.parameters)
    (types_text routine.signature.results)
    (if routine.locals = [] then "-" else types_text routine.locals)
    (oracle_hex (Buffer.contents b))

let bit = function
  | "1" -> true | "0" -> false
  | text -> failwith ("compare_wasm_runtime: a bit `" ^ text ^ "`")

(* `name=value` to value. *)
let field name text =
  let prefix = name ^ "=" in
  let n = String.length prefix in
  if String.length text >= n && String.sub text 0 n = prefix then
    String.sub text n (String.length text - n)
  else failwith ("compare_wasm_runtime: `" ^ name ^ "=` expected, read `" ^ text ^ "`")

let int_field name text = int_of_string (field name text)

(* An arguments line's `uses=<argv><number>`, two bits. *)
let read_uses text : Arguments_runtime.uses =
  if String.length text = 2 then { arguments = bit (String.sub text 0 1); numbers = bit (String.sub text 1 1) }
  else failwith ("compare_wasm_runtime: `uses=` is two bits, read `" ^ text ^ "`")

(* The places the printer prints at (WasmRuntime.roc's points), the first
   the one its kept lines use. *)
let printer_points = [ (4, 128); (7, 4096) ]

let body_key ~first ~area ~every_call ~frees offset =
  Printf.sprintf "body first=%d area=%d numbers=%b frees=%b %d" first area every_call frees offset

(* Every line the printer writes, by the key the compare marks it seen
   with: so an entry missing from the oracle fails by name. *)
let expected_keys =
  let keys = ref [] in
  let add key = keys := key :: !keys in
  add "constant";
  List.iter (fun heap -> List.iter (fun t -> add (Printf.sprintf "area-bytes heap=%b numbers=%b" heap t)) [ false; true ])
    [ false; true ];
  List.iter
    (fun (first, area) ->
      List.iter
        (fun every_call ->
          List.iter
            (fun frees -> for offset = 0 to Runtime.count - 1 do add (body_key ~first ~area ~every_call ~frees offset) done)
            [ false; true ])
        [ false; true ];
      List.iter
        (fun uses -> for index = 0 to Array.length Arguments_runtime.names - 1 do
                       add (Printf.sprintf "arguments first=%d area=%d uses=%s %d" first area uses index) done)
        [ "10"; "01"; "11" ];
      for index = 0 to Array.length String_reads.names - 1 do
        add (Printf.sprintf "reads first=%d area=%d %d" first area index)
      done)
    printer_points;
  let first = fst (List.hd printer_points) in
  List.iter
    (fun heap ->
      List.iter
        (fun frees ->
          for mask = 0 to 255 do
            let calls = String.init 8 (fun k -> if (mask lsr k) land 1 = 1 then '1' else '0') in
            add (Printf.sprintf "kept first=%d heap=%b frees=%b calls=%s" first heap frees calls)
          done)
        [ false; true ])
    [ false; true ];
  List.rev !keys

type counts = {
  mutable bodies : int; mutable same_bodies : int;
  mutable stubs : int; mutable same_stubs : int;
  mutable kept : int; mutable same_kept : int;
  mutable areas : int; mutable same_areas : int; mutable constants : int; mutable same_constants : int;
  mutable differences : int;
}

let differ counts what =
  counts.differences <- counts.differences + 1;
  if counts.differences <= 20 then print_endline ("DIFFER " ^ what)

(* The deciding calls, in the kept lines' bit order (WasmRuntime.roc's
   deciding_calls). *)
let deciding_calls ~first =
  let own = first + Runtime.own_offset in
  [ own + Runtime.print_number_routine; own + Runtime.write_number_routine;
    first + Runtime.number_joined_routine; own + Runtime.remainder_routine;
    own + Runtime.print_boolean_routine; own + Runtime.write_boolean_routine;
    own + Runtime.trap_routine; first + Runtime.slice_routine ]

let chosen_calls ~first mask_text =
  List.filteri (fun k _ -> mask_text.[k] = '1') (deciding_calls ~first)

(* The calls a body variant is built under: every deciding call, or the
   remainder and boolean_print alone (WasmRuntime.roc's body lines). *)
let variant_calls ~first ~every_call =
  if every_call then deciding_calls ~first
  else
    let own = first + Runtime.own_offset in
    [ own + Runtime.remainder_routine; own + Runtime.print_boolean_routine ]

(* The module node validates for one body variant: the oracle's signature
   for each offset, this port's routine where it has one; then [after],
   named, each exported (Strings' reads by default, where Arguments'
   routines would be in a module that has none), and [constants]' data. *)
(* A Map's hashes (Maps_runtime's hash_text and hash_whole) held to Roc's
   own: each answer is what Roc's src/builtins/hash.zig at the pin
   (15177e9) gives, hasher_finish of hasher_write_bytes (domain 0x10) of a
   text or of hasher_write_u64 (domain 0x0a, 8 bytes) of an integer, from
   the seed Maps_runtime.seed, run once by Zig 0.17 over a copy of that
   file. The texts are checks/wasm_runtime.mjs's TEXTS from 25 on: 0 to 40
   bytes (a zero byte among them from 4 bytes on, every length through the
   rounds and every case of wyhash's final), then past ASCII, two keys city
   makes, and 100 bytes (three rounds). *)
let map_hash_texts_first = 25
let map_hash_text_answers = [ "1851953479792705235"; "-856263486281859080"; "361272922866898106"; "-4998680791510180000"; "2020262028519599928"; "2540710255731506290"; "-804779167581732848"; "292259147152677785"; "-3427336360426162928"; "-6635811915828611712"; "-1451335732915884792"; "8413496010710457988"; "8897100540567464510"; "2957932567248111574"; "298207157307686434"; "2193477230753263832"; "9040605587010589459"; "2306076491195330902"; "-3175720972299766975"; "-673285858144699503"; "5689379226144695908"; "6640165694617685128"; "2555821460030321187"; "-2416239969591496946"; "-7767977383517610056"; "-4469596397108008908"; "1681025336139983611"; "2905752304674859888"; "752468194947154917"; "8277603772586252041"; "3586700044020967711"; "7643971679930262415"; "-4092420581280033816"; "9203373497139695289"; "7927135238347528551"; "-4184005887121688314"; "3179055505106072281"; "5896016571707967794"; "8379931792756359662"; "8143985728973314607"; "-5002720548877504121"; "-1434019152937042041"; "4982208441650136222"; "3705458412099875099"; "-5169065443155300305"; "-2271693721862648391" ]
let map_hash_whole_answers = [ ("0", "-1822419192767409710"); ("1", "-2205552015755518868"); ("-1", "-6564700826885854872"); ("1000003", "8445744773255351300"); ("-5000015", "3626848977893459144"); ("9007199254740991", "3827696392801442696"); ("-9007199254740991", "-6200397825941988575"); ("-9223372036854775808", "-3923564463554893661") ]

let map_hash_cases ~file =
  if Maps_runtime.seed <> 0x8000000000000001L then failwith "compare_wasm_runtime: Roc's hashes here were taken from the seed 0x8000000000000001";
  Long_lists.append
    (Long_lists.mapi (fun k answer -> Printf.sprintf "call\t%s\tmap_hash_text\ts%d\t\t\t0\t%s" file (map_hash_texts_first + k) answer) map_hash_text_answers)
    (Long_lists.map (fun (v, answer) -> Printf.sprintf "call\t%s\tmap_hash_whole\ti%s\t\t\t0\t%s" file v answer) map_hash_whole_answers)

let variant_module ?after ?(constants = []) ~first ~area ~(block : Runtime.t) () =
  let types = ref [] in
  let type_index signature =
    let rec find i = function
      | [] -> types := Long_lists.append !types [ signature ]; i
      | s :: rest -> if s = signature then i else find (i + 1) rest
    in
    Type_index.of_int (find 0 !types)
  in
  let fd_write = type_index { parameters = [ I32; I32; I32; I32 ]; results = [ I32 ] } in
  let exit_type = type_index { parameters = [ I32 ]; results = [] } in
  let args_type = type_index { parameters = [ I32; I32 ]; results = [ I32 ] } in
  let import name type_index = { module_name = "wasi_snapshot_preview1"; name; type_index } in
  let imports =
    [ import "fd_write" fd_write; import "proc_exit" exit_type;
      import "args_sizes_get" args_type; import "args_get" args_type ]
  in
  let routine_at offset = Runtime_routine.module_routine block.routines.(offset) in
  let codes =
    List.init Runtime.count (fun offset ->
        let routine = routine_at offset in
        { code_type_index = type_index routine.signature; locals = routine.locals;
          body = Array.of_list routine.body; code_name = Some Runtime.routine_names.(offset) })
  in
  let after =
    match after with
    | Some named -> Array.of_list named
    | None -> Array.mapi (fun index routine -> (String_reads.names.(index), routine)) (Runtime.reads ~first)
  in
  let read_codes =
    List.init (Array.length after) (fun index ->
        let name, (routine : Runtime_routine.t) = after.(index) in
        { code_type_index = type_index routine.signature; locals = routine.locals;
          body = Array.of_list routine.body; code_name = Some name })
  in
  let read_exports =
    List.init (Array.length after) (fun index ->
        { export_name = fst after.(index);
          target = Function (Func_index.of_int (first + Runtime.count + index)) })
  in
  let exports =
    Long_lists.concat_map Fun.id
      (List.init Runtime.count (fun offset ->
           match block.routines.(offset) with
           | Runtime_routine.Body _ ->
               [ { export_name = Runtime.routine_names.(offset);
                   target = Function (Func_index.of_int (first + offset)) } ]
           | Runtime_routine.Stub _ -> []))
  in
  { empty with
    types = !types;
    function_imports = imports;
    codes = Long_lists.append codes read_codes;
    memories = [ Limits.memory ~min_pages:1 ];
    (* The heap starts past the area, as a module's does. *)
    globals = [ { mutability = Mutable;
                  initial_value = Initial_i32 (Wasm_i32.of_int32 (Int32.of_int (area + block.area_length))) };
                { mutability = Mutable; initial_value = Initial_i64 0L } ];
    exports =
      { export_name = "memory"; target = Memory (Memory_index.of_int 0) }
      :: Long_lists.append exports read_exports;
    (* The area as a module with a heap has it. *)
    data_segments =
      Long_lists.append
        (Long_lists.map (fun (at, bytes) -> { data_offset = Wasm_i32.of_int32 (Int32.of_int at); bytes }) constants)
        [ { data_offset = Wasm_i32.of_int32 (Int32.of_int area);
            bytes = Runtime.area_bytes ~heap:true ~table_kept:block.flags.number_text_kept } ];
  }

(* The numbers the hand-picked edges name: the zeros, NaN, the infinities,
   the least and the largest doubles, the exponent form's edges (1e21,
   1e-7) and their neighbours, 0.1 + 0.2, the integers around 2^53, and
   numbers of 17 digits. *)
let number_edges = [
  "0"; "-0"; "NaN"; "Infinity"; "-Infinity"; "5e-324"; "-5e-324"; "1e-323";
  "2.225073858507201e-308"; "2.2250738585072014e-308"; "1.7976931348623157e308";
  "-1.7976931348623157e308"; "1e21"; "999999999999999900000"; "1e22"; "1e23"; "9.999999999999999e22";
  "1e-7"; "1e-6"; "1.5e-7"; "-1e-7"; "5e-7"; "0.000001"; "0.0000012345";
  "0.30000000000000004"; "0.1"; "0.2"; "0.3333333333333333"; "0.6666666666666666";
  "1.0000000000000002"; "0.9999999999999999"; "4.35"; "123.456"; "1e16"; "1e17"; "1e20";
  "1.2345678901234568e20"; "9007199254740991"; "9007199254740992"; "9007199254740993";
  "9007199254740994"; "9007199254740996"; "18014398509481984"; "4294967295.5"; "4294967296";
  "100"; "1"; "-1"; "0.5"; "-1.5"; "1e300"; "1e-300"; "2.5e-310"; "1e15"; "123456789012345680";
]

(* Every double the vm numbers oracle's groups name, as f<bits>, once each:
   their inputs and their answers. *)
let oracle_numbers folder =
  let seen = Hashtbl.create 4096 in
  let out = ref [] in
  List.iter
    (fun group ->
      let text = read_file (Filename.concat folder (group ^ ".txt")) in
      let n = String.length text in
      for i = 0 to n - 19 do
        if (text.[i] = 'f' || text.[i] = 'n') && text.[i + 1] = ':' && (i = 0 || text.[i - 1] = '\t') then begin
          let bits = String.sub text (i + 2) 16 in
          if not (Hashtbl.mem seen bits) then begin
            Hashtbl.add seen bits ();
            out := ("f" ^ bits) :: !out
          end
        end
      done)
    [ "values"; "math"; "arithmetic"; "turtle" ];
  List.rev !out

(* The unit cases node runs (checks/wasm_runtime.mjs): the remainder held
   to node's own %, over small cases and the edges (zeros of both signs,
   infinities, NaN, subnormals, the largest double, cancellation); the
   writing routines held to what they write (fd_write writes at most 3
   bytes a call there, so write_all's loop over a short write runs) and
   how they end; the strings', the numbers' and the allocator's cases; and
   the number sweep node generates itself. *)
let unit_cases ~area ~file ~every_call_file ~sequence_file ~numbers =
  let remainders = [
    "5.5,2"; "-5.5,2"; "5.5,-2"; "7,7"; "-7,7"; "1,3"; "0,3"; "-0,3"; "3,0"; "3,-0";
    "0,0"; "-0,0"; "0,-0"; "-0,-0";
    "Infinity,2"; "-Infinity,2"; "5,Infinity"; "5,-Infinity"; "Infinity,Infinity";
    "NaN,2"; "2,NaN"; "NaN,NaN";
    "5e-324,3e-324"; "-5e-324,5e-324"; "1e-310,3e-320"; "5e-324,1"; "1,5e-324";
    "2.2250738585072014e-308,1e-310"; "1e-310,2.2250738585072014e-308";
    "1.7976931348623157e308,3"; "1.7976931348623157e308,5e-324"; "1e300,1e-300";
    "1e308,1e-308"; "1e16,0.1"; "0.30000000000000004,0.1";
    "123456789.125,0.001"; "9007199254740993,10"; "-1e-7,1e-8"; "2.2250738585072014e-308,1e-308";
  ] in
  let texts = area + Memory_layout.booleans_offset in
  let call f name args out err exit = Printf.sprintf "call\t%s\t%s\t%s\t%s\t%s\t%d" f name args out err exit in
  (* A case node holds to JavaScript's own answer on the same texts
     (checks/wasm_runtime.mjs computes it from the export's operation): sK
     is that file's text K boxed, iN an i64. *)
  let js f name args = Printf.sprintf "js\t%s\t%s\t%s" f name args in
  (* A call held to an answer written here: the allocator's addresses, a
     runtime fact JavaScript has no counterpart of. *)
  let answer f name args result = Printf.sprintf "call\t%s\t%s\t%s\t\t\t0\t%s" f name args result in
  let each name args_list = Long_lists.map (fun args -> js file name args) args_list in
  let sliced args_list = Long_lists.map (fun args -> js every_call_file "string_slice" args) args_list in
  let strings = Long_lists.concat_map Fun.id [
    each "string_length" [ "s0"; "s2"; "s10" ];
    each "string_equal" [ "s1,s1"; "s1,s3"; "s0,s0"; "s1,s6"; "s2,s2" ];
    each "string_compare" [ "s1,s3"; "s3,s1"; "s5,s4"; "s4,s5"; "s6,s1"; "s0,s1"; "s1,s1"; "s2,s5" ];
    each "string_concat" [ "s1,s2"; "s0,s0"; "s10,s10"; "s2,s0" ];
    each "string_concat3" [ "s1,i0,s8"; "s2,s5,s1"; "i0,i0,i0" ];
    sliced [ "s1,-2,Infinity"; "s1,NaN,1"; "s1,2,1"; "s2,1,3"; "s2,0,10"; "s2,2,2";
             "s1,-0,2"; "s1,-0.5,2"; "s1,NaN,NaN"; "s7,1.7,2.2"; "s7,-10,-1";
             "s7,-Infinity,Infinity"; "s7,Infinity,-Infinity"; "s7,0,-Infinity"; "s2,-1,Infinity" ];
    [ call every_call_file "string_slice" "s2,2,3" "" (Memory_layout.cut_text ^ "\\n") 1 ];
    each "string_print" [ "s2"; "s0" ];
    each "string_write" [ "s1" ];
    each "string_char_code_at" [ "s1,1"; "s2,1"; "s2,2"; "s2,3"; "s2,4"; "s2,-1"; "s2,NaN"; "s1,1.9";
                                 "s0,0"; "s1,-0"; "s1,-0.5"; "s1,Infinity"; "s1,-Infinity";
                                 "s1,2.999"; "s1,4294967296"; "s2,2.999" ];
    each "string_index_of" [ "s2,s8,0"; "s1,s0,5"; "s1,s11,0"; "s7,s9,3"; "s2,s8,2"; "s2,s5,0";
                             "s0,s0,0"; "s1,s7,0"; "s7,s9,-5"; "s7,s9,NaN"; "s7,s9,-0";
                             "s7,s9,Infinity"; "s7,s9,-Infinity"; "s2,s0,99"; "s2,s8,-Infinity" ];
    each "string_character" [ "s2,0"; "s2,2"; "s2,6" ];
  ] in
  (* Numbers written, each held to JavaScript's String(x) (console.log's
     -0 aside): the edges by hand, and every double the vm numbers oracle's
     groups name (numbers), as f<bits>. *)
  let printed = Long_lists.concat_map Fun.id [
    Long_lists.map (fun x -> js every_call_file "number_print" x) number_edges;
    Long_lists.map (fun x -> js every_call_file "number_write" x) [ "-0"; "1e21"; "0.1" ];
    Long_lists.map (fun x -> js every_call_file "string_number_joined" (x ^ ",s1,s2"))
      [ "-0"; "NaN"; "-Infinity"; "5e-324"; "1.7976931348623157e308"; "0.30000000000000004" ];
    Long_lists.map (fun x -> js every_call_file "number_text" x)
      (Long_lists.append number_edges numbers);
  ] in
  (* The allocator in order, on its own module, so each address is known:
     the heap starts past the area (at 632 with the out-of-memory text, 552
     in the seed's layout without it), each address counted from there. *)
  let heap_start = area + Memory_layout.area_length ~heap:true ~table_kept:false in
  let at k = string_of_int (heap_start + k) in
  let sequence = [
    answer sequence_file "allocate" "16" (at 0);
    answer sequence_file "allocate" "16" (at 16);
    answer sequence_file "free" (at 0 ^ ",16") "undefined";
    answer sequence_file "allocate" "16" (at 0);
    answer sequence_file "free" (at 16 ^ ",32") "undefined";
    answer sequence_file "allocate" "17" (at 16);
    answer sequence_file "allocate" "16" (at 32);
    answer sequence_file "floor" "1000" "undefined";
    answer sequence_file "free" (at 32 ^ ",16") "undefined";
    answer sequence_file "allocate" "16" (at 48);
    answer sequence_file "lists_reset" "1000" "undefined";
    answer sequence_file "allocate" "200000" (at 64);
    Printf.sprintf "pages\t%s\t4" sequence_file;
    js sequence_file "string_concat" "s1,s2";
    js sequence_file "string_concat" "s10,s10";
  ] in
  Long_lists.concat_map Fun.id [
    Long_lists.map (fun xy -> Printf.sprintf "remainder\t%s\tremainder\t%s" file xy) remainders;
    [
    call file "boolean_print" "0" "false\\n" "" 0;
    call file "boolean_print" "1" "true\\n" "" 0;
    call file "boolean_write" "1" "true " "" 0;
    call file "write_all" (Printf.sprintf "%d,9" texts) "falsetrue" "" 0;
    call file "write_all" (Printf.sprintf "%d,1" texts) "f" "" 0;
    call every_call_file "number_print" "-0" "-0\\n" "" 0;
    call every_call_file "number_write" "-0" "-0 " "" 0;
    ];
    strings;
    printed;
    [ Printf.sprintf "sweep\t%s" every_call_file ];
    sequence;
    [
    call every_call_file "trap" (Printf.sprintf "%d,5,0,0,0,0" texts) "" "false\\n" 1;
    call every_call_file "trap" (Printf.sprintf "%d,4,0,0,%d,5" (texts + 5) texts) "" "true\\n" 1;
    ];
  ]

(* The use after a free that the poisoned free catches (the wasm design's
   F7), a plant on a fresh module of each free body: "abcabc" made at the
   heap's start (its 22 bytes a 32-byte block), freed, then read. Listing's
   free writes only its list's link into the block's first word, so the
   read of the units word still answers 6, the silent stale read; the
   poisoned free filled the block with 0xFF, so the read answers 2^64 - 1
   units. The next 32-byte allocation takes the listed block again, and
   under poison never does. Then the block is freed a second time: Listing
   takes it back (the allocation just handed it out again), and the
   poisoned free, finding its first 8 bytes already 0xFF, traps, so the
   poisoned compare catches a double free. *)
let use_after_free_cases ~area ~file ~(free_body : Strings_runtime.free_body) =
  let heap_start = area + Memory_layout.area_length ~heap:true ~table_kept:false in
  let answer name args result = Printf.sprintf "call\t%s\t%s\t%s\t\t\t0\t%s" file name args result in
  let boxed = Int64.to_string (String_layout.boxed_bits heap_start) in
  [ answer "string_concat" "s1,s1" "\"abcabc\"/6";
    answer "free" (Printf.sprintf "%d,32" heap_start) "undefined";
    answer "string_length" ("i" ^ boxed) (match free_body with Listing -> "6" | Poisoning -> "18446744073709552000");
    answer "allocate" "32" (string_of_int (match free_body with Listing -> heap_start | Poisoning -> heap_start + 32));
    (match free_body with
     | Listing -> answer "free" (Printf.sprintf "%d,32" heap_start) "undefined"
     | Poisoning -> Printf.sprintf "call\t%s\tfree\t%d,32\t\t\ttrap" file heap_start) ]

let () =
  if Array.length Sys.argv <> 3 then fail_usage ();
  let lines = String.split_on_char '\n' (read_file Sys.argv.(1)) in
  let folder = Sys.argv.(2) in
  let counts = { bodies = 0; same_bodies = 0; stubs = 0; same_stubs = 0;
                 kept = 0; same_kept = 0; areas = 0; same_areas = 0; constants = 0; same_constants = 0;
                 differences = 0 } in
  (* The oracle as the port prints it: each line with the port's fields in
     place of the oracle's, written to the folder as runtime.ocaml.txt, so a
     deliberate change to the runtime is taken into the oracle by hand. *)
  let ported = Buffer.create 65536 in
  let port_line fields = Buffer.add_string ported (String.concat "\t" fields); Buffer.add_char ported '\n' in
  let points = ref [] in
  (* Number's text's address, from the constant line, which comes before
     the arguments lines. *)
  let number_text_at = ref None in
  let constant_address () =
    match !number_text_at with
    | Some at -> at
    | None -> failwith "compare_wasm_runtime: no `constant` line before the arguments lines"
  in
  let seen = Hashtbl.create 4096 in
  let saw key =
    if Hashtbl.mem seen key then differ counts ("a line twice: " ^ key) else Hashtbl.add seen key ()
  in
  let routine_line ~what ~expected (entry : Runtime_routine.chosen) =
    let held same = if same then () else differ counts what in
    let text routine = routine_text routine in
    Buffer.add_string ported (text (Runtime_routine.module_routine entry));
    Buffer.add_char ported '\n';
    match entry with
    | Runtime_routine.Body routine ->
        counts.bodies <- counts.bodies + 1;
        let got = text routine in
        held (got = expected);
        if got = expected then counts.same_bodies <- counts.same_bodies + 1
        else print_endline (Printf.sprintf "  oracle %s\n  ocaml  %s" expected got)
    | Runtime_routine.Stub routine ->
        counts.stubs <- counts.stubs + 1;
        let got = text routine in
        held (got = expected);
        if got = expected then counts.same_stubs <- counts.same_stubs + 1
        else print_endline (Printf.sprintf "  oracle %s\n  ocaml  %s" expected got)
  in
  List.iter
    (fun line ->
      match String.split_on_char '\t' line with
      | [ "" ] -> ()
      | [ "wasm-runtime 2" ] -> port_line [ "wasm-runtime 2" ]
      | [ "constant"; text; at ] ->
          port_line [ "constant"; text; at ];
          counts.constants <- counts.constants + 1;
          saw "constant";
          number_text_at := Some (int_of_string at);
          if text = Arguments_runtime.number_text then counts.same_constants <- counts.same_constants + 1
          else differ counts (Printf.sprintf "constant: oracle %S, ocaml %S" text Arguments_runtime.number_text)
      | [ "area-bytes"; heap; numbers; hex ] ->
          counts.areas <- counts.areas + 1;
          let heap = bit (field "heap" heap) and table_kept = bit (field "numbers" numbers) in
          saw (Printf.sprintf "area-bytes heap=%b numbers=%b" heap table_kept);
          port_line [ "area-bytes"; List.nth (String.split_on_char '\t' line) 1; List.nth (String.split_on_char '\t' line) 2;
                      oracle_hex (Runtime.area_bytes ~heap ~table_kept) ];
          if oracle_hex (Runtime.area_bytes ~heap ~table_kept) = hex then
            counts.same_areas <- counts.same_areas + 1
          else differ counts (Printf.sprintf "area heap=%b table_kept=%b" heap table_kept)
      | [ "body"; first; area; numbers; frees; offset; name; signature; locals; hex ] ->
          let first = int_field "first" first and area = int_field "area" area in
          if not (List.mem (first, area) !points) then points := Long_lists.append !points [ (first, area) ];
          let every_call = bit (field "numbers" numbers) and frees = bit (field "frees" frees) in
          let offset = int_of_string offset in
          saw (body_key ~first ~area ~every_call ~frees offset);
          if Runtime.routine_names.(offset) <> name then
            differ counts (Printf.sprintf "routine %d is %s here, %s in the oracle" offset Runtime.routine_names.(offset) name);
          let block = Runtime.block ~first ~area ~heap:true ~frees ~free_body:Strings_runtime.Listing
              ~calls:(variant_calls ~first ~every_call) in
          Buffer.add_string ported (String.concat "\t" (List.filteri (fun i _ -> i < 7) (String.split_on_char '\t' line)) ^ "\t");
          routine_line
            ~what:(Printf.sprintf "body first=%d area=%d numbers=%b frees=%b %d %s" first area every_call frees offset name)
            ~expected:(String.concat "\t" [ signature; locals; hex ]) block.routines.(offset)
      | [ "kept"; first; heap; frees; calls; kinds; length ] ->
          counts.kept <- counts.kept + 1;
          let first = int_field "first" first in
          let heap = bit (field "heap" heap) and frees = bit (field "frees" frees) in
          let calls = field "calls" calls in
          saw (Printf.sprintf "kept first=%d heap=%b frees=%b calls=%s" first heap frees calls);
          let block = Runtime.block ~first ~area:0 ~heap ~frees ~free_body:Strings_runtime.Listing ~calls:(chosen_calls ~first calls) in
          let got =
            String.init Runtime.count (fun offset ->
                match block.routines.(offset) with
                | Runtime_routine.Body _ -> 'b'
                | Runtime_routine.Stub _ -> 's')
          in
          (match String.split_on_char '\t' line with
           | prefix0 :: prefix1 :: prefix2 :: prefix3 :: prefix4 :: _ ->
               port_line [ prefix0; prefix1; prefix2; prefix3; prefix4; got; string_of_int block.area_length ]
           | _ -> ());
          if got = kinds && string_of_int block.area_length = length then
            counts.same_kept <- counts.same_kept + 1
          else
            differ counts (Printf.sprintf "kept heap=%b frees=%b calls=%s: oracle %s %s, ocaml %s %d"
                             heap frees calls kinds length got block.area_length)
      | [ "reads"; first; area; index; name; signature; locals; hex ] ->
          let first = int_field "first" first in
          let area = int_field "area" area in
          let index = int_of_string index in
          saw (Printf.sprintf "reads first=%d area=%d %d" first area index);
          Buffer.add_string ported (String.concat "\t" (List.filteri (fun i _ -> i < 5) (String.split_on_char '\t' line)) ^ "\t");
          if String_reads.names.(index) <> name then
            differ counts (Printf.sprintf "read %d is %s here, %s in the oracle" index String_reads.names.(index) name);
          routine_line ~what:(Printf.sprintf "reads first=%d %d %s" first index name)
            ~expected:(String.concat "\t" [ signature; locals; hex ])
            (Runtime_routine.Body (Runtime.reads ~first).(index))
      | [ "arguments"; first; area; uses; index; name; signature; locals; hex ] ->
          let first = int_field "first" first in
          let area = int_field "area" area in
          let uses_text = field "uses" uses in
          let uses = read_uses uses_text in
          let index = int_of_string index in
          saw (Printf.sprintf "arguments first=%d area=%d uses=%s %d" first area uses_text index);
          Buffer.add_string ported (String.concat "\t" (List.filteri (fun i _ -> i < 6) (String.split_on_char '\t' line)) ^ "\t");
          if Arguments_runtime.names.(index) <> name then
            differ counts (Printf.sprintf "argument routine %d is %s here, %s in the oracle" index Arguments_runtime.names.(index) name);
          (* The places the printer gives (WasmRuntime.roc): the WASI imports 2
             and 3, process.argv's global 1. *)
          let routines =
            Array.of_list (Runtime.arguments ~first ~uses ~sizes_import:2 ~values_import:3 ~global:1
                             ~number_text_at:(constant_address ()))
          in
          routine_line ~what:(Printf.sprintf "arguments first=%d %d %s" first index name)
            ~expected:(String.concat "\t" [ signature; locals; hex ]) routines.(index)
      | _ -> failwith ("compare_wasm_runtime: a line the format doesn't have: " ^ line))
    lines;
  List.iter
    (fun key ->
      if not (Hashtbl.mem seen key) then begin
        counts.differences <- counts.differences + 1;
        print_endline ("MISSING " ^ key)
      end)
    expected_keys;
  write_file (Filename.concat folder "runtime.ocaml.txt") (Buffer.contents ported);
  let first, area = match !points with p :: _ -> p | [] -> failwith "compare_wasm_runtime: no body line" in
  let variant_file every_call frees =
    Printf.sprintf "runtime-numbers%d-frees%d.wasm" (Bool.to_int every_call) (Bool.to_int frees)
  in
  let manifest = Buffer.create 4096 in
  List.iter
    (fun (every_call, frees) ->
      let block = Runtime.block ~first ~area ~heap:true ~frees ~free_body:Strings_runtime.Listing ~calls:(variant_calls ~first ~every_call) in
      let file = variant_file every_call frees in
      write_file (Filename.concat folder file)
        (Encode.module_bytes (variant_module ~first ~area ~block ()));
      Buffer.add_string manifest ("module\t" ^ file ^ "\n"))
    [ (false, false); (false, true); (true, false); (true, true) ];
  (* The allocator's sequence runs on a module of its own, its heap fresh. *)
  let sequence_file = "runtime-sequence.wasm" in
  let sequence_block =
    Runtime.block ~first ~area ~heap:true ~frees:true ~free_body:Strings_runtime.Listing ~calls:(variant_calls ~first ~every_call:false) in
  write_file (Filename.concat folder sequence_file)
    (Encode.module_bytes (variant_module ~first ~area ~block:sequence_block ()));
  Buffer.add_string manifest ("module\t" ^ sequence_file ^ "\n");
  (* The use-after-free plant's two modules, each fresh: the free a module
     ships with, and the poisoned one. *)
  List.iter
    (fun (free_body : Strings_runtime.free_body) ->
      let file = match free_body with Listing -> "runtime-freed-listing.wasm" | Poisoning -> "runtime-freed-poisoning.wasm" in
      let block =
        Runtime.block ~first ~area ~heap:true ~frees:true ~free_body ~calls:(variant_calls ~first ~every_call:false) in
      write_file (Filename.concat folder file) (Encode.module_bytes (variant_module ~first ~area ~block ()));
      Buffer.add_string manifest ("module\t" ^ file ^ "\n");
      List.iter (fun l -> Buffer.add_string manifest (l ^ "\n")) (use_after_free_cases ~area ~file ~free_body))
    [ Listing; Poisoning ];
  (* The pass reset's plant (Frees_runtime's pass routines after the
     block), a fresh module of each free body: a mark, a 32-byte block made
     in the pass, the pass ended. Listing hands the span back, so the next
     block lands on it again and its free is a plain one; poisoning fills
     the span and never hands it out, so the next block is past it, and a
     free of the block made in the pass traps (the double-free check). *)
  List.iter
    (fun (free_body : Strings_runtime.free_body) ->
      let file = match free_body with Listing -> "runtime-pass-listing.wasm" | Poisoning -> "runtime-pass-poisoning.wasm" in
      let block =
        Runtime.block ~first ~area ~heap:true ~frees:true ~free_body ~calls:(variant_calls ~first ~every_call:false) in
      let heap_start = area + Memory_layout.area_length ~heap:true ~table_kept:false in
      (* The group just past the block (variant_module's [after]). *)
      let routines =
        Frees_runtime.routines ~first:(first + Runtime.count) ~allocate:(first + Runtime.allocate_routine) ~free:(first + Runtime.free_routine)
          ~lists_reset:(first + Runtime.lists_reset_routine)
          ~table:(area + Memory_layout.free_lists_offset ~table_kept:block.flags.number_text_kept)
          ~heap:Runtime.heap_global ~heap_start ~free_body
      in
      let after = Array.to_list (Array.mapi (fun index routine -> (Frees_runtime.names.(index), routine)) routines) in
      write_file (Filename.concat folder file) (Encode.module_bytes (variant_module ~after ~first ~area ~block ()));
      Buffer.add_string manifest ("module\t" ^ file ^ "\n");
      let answer name args result = Printf.sprintf "call\t%s\t%s\t%s\t\t\t0\t%s" file name args result in
      List.iter (fun l -> Buffer.add_string manifest (l ^ "\n"))
        [ Printf.sprintf "call\t%s\tpass_mark\t\t\t\t0" file;
          answer "allocate" "32" (string_of_int heap_start);
          Printf.sprintf "call\t%s\tpass_end\ti%d\t\t\t0" file heap_start;
          answer "allocate" "32" (string_of_int (match free_body with Listing -> heap_start | Poisoning -> heap_start + 32));
          (match free_body with
           | Listing -> answer "free" (Printf.sprintf "%d,32" heap_start) "undefined"
           | Poisoning -> Printf.sprintf "call\t%s\tfree\t%d,32\t\t\ttrap" file heap_start);
          Printf.sprintf "call\t%s\tpass_exit\ti%d\t\t\t0" file heap_start ])
    [ Listing; Poisoning ];
  (* The string counts' scenario (Frees_runtime's text_shared, text_dropped,
     texts_shared and append's count test), on a fresh module of each free
     body, the frees' group after the block (checks/wasm_runtime.mjs's
     countsScenario). *)
  List.iter
    (fun (free_body : Strings_runtime.free_body) ->
      let file = match free_body with Listing -> "runtime-counts-listing.wasm" | Poisoning -> "runtime-counts-poisoning.wasm" in
      let block = Runtime.block ~first ~area ~heap:true ~frees:true ~free_body ~calls:(variant_calls ~first ~every_call:false) in
      let heap_start = area + Memory_layout.area_length ~heap:true ~table_kept:false in
      let routines =
        Frees_runtime.routines ~first:(first + Runtime.count) ~allocate:(first + Runtime.allocate_routine) ~free:(first + Runtime.free_routine)
          ~lists_reset:(first + Runtime.lists_reset_routine)
          ~table:(area + Memory_layout.free_lists_offset ~table_kept:block.flags.number_text_kept)
          ~heap:Runtime.heap_global ~heap_start ~free_body
      in
      let after = Array.to_list (Array.mapi (fun index routine -> (Frees_runtime.names.(index), routine)) routines) in
      write_file (Filename.concat folder file) (Encode.module_bytes (variant_module ~after ~first ~area ~block ()));
      Buffer.add_string manifest
        (Printf.sprintf "module\t%s\ncounts\t%s\t%d,%d,%d\n" file file (match free_body with Listing -> 0 | Poisoning -> 1) heap_start
           (area + Memory_layout.scratch_offset ~table_kept:block.flags.number_text_kept)))
    [ Listing; Poisoning ];
  (* The arrays' and objects' scenarios, on modules that free and that
     keep, each fresh, so a freed block's reuse is known. *)
  List.iter
    (fun frees ->
      let file = Printf.sprintf "runtime-heap-frees%d.wasm" (Bool.to_int frees) in
      let block =
        Runtime.block ~first ~area ~heap:true ~frees ~free_body:Strings_runtime.Listing ~calls:(variant_calls ~first ~every_call:false) in
      write_file (Filename.concat folder file)
        (Encode.module_bytes (variant_module ~first ~area ~block ()));
      Buffer.add_string manifest (Printf.sprintf "module\t%s\nheap\t%s\t%d\n" file file (Bool.to_int frees)))
    [ false; true ];
  (* Arguments' routines after the block, as a module whose program reads
     process.argv and calls Number has them: the WASI imports 2 and 3, the
     array's global 1, Number's text a constant at data_start. *)
  let arguments_file = "runtime-arguments.wasm" in
  let number_text_at = Memory_layout.data_start in
  let arguments_block =
    Runtime.block ~first ~area ~heap:true ~frees:true ~free_body:Strings_runtime.Listing ~calls:(variant_calls ~first ~every_call:true) in
  let arguments =
    Runtime.arguments ~first ~uses:{ arguments = true; numbers = true } ~sizes_import:2 ~values_import:3
      ~global:1 ~number_text_at
  in
  let constant = String_layout.laid_out Arguments_runtime.number_text in
  write_file (Filename.concat folder arguments_file)
    (Encode.module_bytes
       (variant_module ~first ~area ~block:arguments_block
          ~after:(Long_lists.mapi (fun index routine -> (Arguments_runtime.names.(index), Runtime_routine.module_routine routine)) arguments)
          ~constants:[ (number_text_at, constant) ] ()));
  Buffer.add_string manifest (Printf.sprintf "module\t%s\narguments\t%s\n" arguments_file arguments_file);
  (* The Maps group after the block (Maps_runtime), its hashes held to
     Roc's: map_hash_cases. *)
  let maps_file = "runtime-maps.wasm" in
  let maps_block =
    Runtime.block ~first ~area ~heap:true ~frees:true ~free_body:Strings_runtime.Listing ~calls:(variant_calls ~first ~every_call:true) in
  let maps =
    Maps_runtime.routines
      { first = first + Runtime.count; allocate = first + Runtime.allocate_routine; free = Arrays_runtime.Freeing (first + Runtime.free_routine);
        equal = first + Runtime.equal_routine; high_product = first + Runtime.own_offset + Runtime.high_product_routine;
        (* No string here is counted (no Map's texts word is set), so its
           release never calls it: an index of its signature, i32 to nothing. *)
        text_dropped = first + Runtime.floor_routine }
  in
  write_file (Filename.concat folder maps_file)
    (Encode.module_bytes
       (variant_module ~first ~area ~block:maps_block ~after:(Array.to_list (Array.mapi (fun index routine -> (Maps_runtime.names.(index), routine)) maps)) ()));
  Buffer.add_string manifest (Printf.sprintf "module\t%s\n" maps_file);
  List.iter (fun l -> Buffer.add_string manifest (l ^ "\n")) (map_hash_cases ~file:maps_file);
  List.iter (fun l -> Buffer.add_string manifest (l ^ "\n"))
    (unit_cases ~area ~file:(variant_file false true) ~every_call_file:(variant_file true true)
       ~sequence_file ~numbers:(oracle_numbers "oracles/vm/numbers"));
  write_file (Filename.concat folder "manifest.txt") (Buffer.contents manifest);
  (* kava's stop texts for checks/wasm_runtime.mjs to hold the runs to,
     from their one home (Stop_texts), never a copy of its own. *)
  write_file (Filename.concat folder "out_of_memory.txt") Stop_texts.out_of_memory;
  write_file (Filename.concat folder "number_of_text.txt") Stop_texts.number_of_text;
  Printf.printf
    "RUNTIME: %d of %d bodies and %d of %d stubs byte-identical; kept %d of %d; areas %d of %d; constants %d of %d\n"
    counts.same_bodies counts.bodies counts.same_stubs counts.stubs
    counts.same_kept counts.kept counts.same_areas counts.areas counts.same_constants counts.constants;
  if counts.differences > 0 then exit 1
