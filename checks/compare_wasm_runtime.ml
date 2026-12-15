(* The runtime's compare (the wasm design's tier R): holds wasm/runtime.ml
   and its routines to oracles/wasm/runtime/oracle/runtime.txt, the
   `wasm-runtime 2` oracle (oracles/roc/WasmRuntime.roc's header says the
   format), and writes the modules node validates and runs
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
   - `arguments`, `reads` and `constant` (Arguments' text): their
     routines.
   A line whose routine, or whose area's table, this port doesn't have yet
   is counted not ported, never as a difference. It prints each
   difference, then

     RUNTIME: b of B bodies and s of S stubs byte-identical; p not ported yet; kept m of M; areas a of A (q not ported yet)

   and exits 1 on any difference. Into the folder it writes, for each of
   the four body variants at the first point, a module of the whole block
   (the four WASI imports, then the 42 routines, a stub with the oracle's
   signature where this port has no routine yet; memory 0 and its small
   area; the heap's and process.argv's globals), each ported body exported
   by its name, and manifest.txt for checks/wasm_runtime.mjs: a `module`
   line each, and the unit cases (`remainder` held to node's own %, `call`
   held to what it writes and how it exits). *)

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

let read_type = function
  | "i32" -> Value_type.I32 | "i64" -> I64 | "f32" -> F32 | "f64" -> F64
  | other -> failwith ("compare_wasm_runtime: a type `" ^ other ^ "`")

let types_text types = String.concat "," (Long_lists.map type_text types)

let read_types = function
  | "" | "-" -> []
  | text -> Long_lists.map read_type (String.split_on_char ',' text)

(* `(<types>)->(<types>)` read back as a function type. *)
let read_signature text =
  match String.index_opt text '>' with
  | Some arrow when arrow > 0 && text.[arrow - 1] = '-' ->
      let inner s = String.sub s 1 (String.length s - 2) in
      let parameters = inner (String.sub text 0 (arrow - 1)) in
      let results = inner (String.sub text (arrow + 1) (String.length text - arrow - 1)) in
      ({ parameters = read_types parameters; results = read_types results } : function_type)
  | _ -> failwith ("compare_wasm_runtime: a signature `" ^ text ^ "`")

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

type counts = {
  mutable bodies : int; mutable same_bodies : int;
  mutable stubs : int; mutable same_stubs : int;
  mutable not_ported : int;
  mutable kept : int; mutable same_kept : int;
  mutable areas : int; mutable same_areas : int; mutable areas_not_ported : int;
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
   for each offset, this port's routine where it has one. *)
let variant_module ~first ~area ~(block : Runtime.t) ~(signatures : function_type array) =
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
  let routine_at offset : Runtime_routine.t =
    match block.routines.(offset) with
    | Runtime.Body routine | Runtime.Stub routine -> routine
    | Runtime.Body_not_ported | Runtime.Stub_not_ported ->
        { signature = signatures.(offset); locals = []; body = [ Wasm_instr.Unreachable ] }
  in
  let codes =
    List.init Runtime.count (fun offset ->
        let routine = routine_at offset in
        { code_type_index = type_index routine.signature; locals = routine.locals;
          body = Array.of_list routine.body; code_name = Some Runtime.routine_names.(offset) })
  in
  (* Strings' reads after the block, where Arguments' routines would be in
     a module that has none. *)
  let reads = Runtime.reads ~first in
  let read_codes =
    List.init (Array.length reads) (fun index ->
        let routine = reads.(index) in
        { code_type_index = type_index routine.signature; locals = routine.locals;
          body = Array.of_list routine.body; code_name = Some String_reads.names.(index) })
  in
  let read_exports =
    List.init (Array.length reads) (fun index ->
        { export_name = String_reads.names.(index);
          target = Function (Func_index.of_int (first + Runtime.count + index)) })
  in
  let exports =
    Long_lists.concat_map Fun.id
      (List.init Runtime.count (fun offset ->
           match block.routines.(offset) with
           | Runtime.Body _ ->
               [ { export_name = Runtime.routine_names.(offset);
                   target = Function (Func_index.of_int (first + offset)) } ]
           | Runtime.Stub _ | Runtime.Body_not_ported | Runtime.Stub_not_ported -> []))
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
    (* The area as a module with a heap has it, its table zeros until
       NumberTable is ported (W2c): no case here prints a number. *)
    data_segments = [ { data_offset = Wasm_i32.of_int32 (Int32.of_int area);
                        bytes = Option.get (Memory_layout.area_bytes ~heap:true
                                              ~table_kept:block.flags.number_text_kept
                                              ~table:(Some (String.make Memory_layout.table_bytes_count '\000'))) } ];
  }

(* The unit cases node runs (checks/wasm_runtime.mjs): the remainder held
   to node's own %, over small cases and the edges (zeros of both signs,
   infinities, NaN, subnormals, the largest double, cancellation); the
   writing routines held to what they write (fd_write writes at most 3
   bytes a call there, so write_all's loop over a short write runs) and
   how they end. *)
let unit_cases ~area ~file ~every_call_file =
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
  (* A call held to its answer too; sK is checks/wasm_runtime.mjs's text K
     boxed, a string answer is written "<text>"/<units>. *)
  let answer f name args result = Printf.sprintf "call\t%s\t%s\t%s\t\t\t0\t%s" f name args result in
  let long = String.make 1000 'x' in
  let strings = [
    answer file "string_length" "s0" "0"; answer file "string_length" "s2" "4";
    answer file "string_length" "s10" "1000";
    answer file "string_equal" "s1,s1" "1"; answer file "string_equal" "s1,s3" "0";
    answer file "string_equal" "s0,s0" "1"; answer file "string_equal" "s1,s6" "0";
    answer file "string_compare" "s1,s3" "-1"; answer file "string_compare" "s3,s1" "1";
    answer file "string_compare" "s5,s4" "-1"; answer file "string_compare" "s4,s5" "1";
    answer file "string_compare" "s6,s1" "-1"; answer file "string_compare" "s0,s1" "-1";
    answer file "string_compare" "s1,s1" "0";
    answer file "string_concat" "s1,s2" "\"abcé😀b\"/7"; answer file "string_concat" "s0,s0" "\"\"/0";
    answer file "string_concat" "s10,s10" (Printf.sprintf "\"%s%s\"/2000" long long);
    answer file "string_concat3" "s1,i0,s8" "\"abcb\"/4";
    answer every_call_file "string_slice" "s1,-2,Infinity" "\"bc\"/2";
    answer every_call_file "string_slice" "s1,NaN,1" "\"a\"/1";
    answer every_call_file "string_slice" "s1,2,1" "\"\"/0";
    answer every_call_file "string_slice" "s2,1,3" "\"😀\"/2";
    answer every_call_file "string_slice" "s2,0,10" "\"é😀b\"/4";
    answer every_call_file "string_slice" "s2,2,2" "\"\"/0";
    call every_call_file "string_slice" "s2,2,3" "" (Memory_layout.cut_text ^ "\\n") 1;
    call file "string_print" "s2" "é😀b\\n" "" 0;
    call file "string_write" "s1" "abc " "" 0;
    answer file "string_char_code_at" "s1,1" "98"; answer file "string_char_code_at" "s2,1" "55357";
    answer file "string_char_code_at" "s2,2" "56832"; answer file "string_char_code_at" "s2,3" "98";
    answer file "string_char_code_at" "s2,4" "NaN"; answer file "string_char_code_at" "s2,-1" "NaN";
    answer file "string_char_code_at" "s2,NaN" "233"; answer file "string_char_code_at" "s1,1.9" "98";
    answer file "string_char_code_at" "s0,0" "NaN";
    answer file "string_index_of" "s2,s8,0" "3"; answer file "string_index_of" "s1,s0,5" "3";
    answer file "string_index_of" "s1,s11,0" "-1"; answer file "string_index_of" "s7,s9,3" "5";
    answer file "string_index_of" "s2,s8,2" "3"; answer file "string_index_of" "s2,s5,0" "1";
    answer file "string_index_of" "s0,s0,0" "0"; answer file "string_index_of" "s1,s7,0" "-1";
    answer file "string_character" "s2,0" "\"é\"/1"; answer file "string_character" "s2,2" "\"😀\"/2";
    answer file "string_character" "s2,6" "\"b\"/1";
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
    [
    call every_call_file "trap" (Printf.sprintf "%d,5,0,0,0,0" texts) "" "false\\n" 1;
    call every_call_file "trap" (Printf.sprintf "%d,4,0,0,%d,5" (texts + 5) texts) "" "true\\n" 1;
    ];
  ]

let () =
  if Array.length Sys.argv <> 3 then fail_usage ();
  let lines = String.split_on_char '\n' (read_file Sys.argv.(1)) in
  let folder = Sys.argv.(2) in
  let counts = { bodies = 0; same_bodies = 0; stubs = 0; same_stubs = 0; not_ported = 0;
                 kept = 0; same_kept = 0; areas = 0; same_areas = 0; areas_not_ported = 0;
                 differences = 0 } in
  let points = ref [] in
  let signatures = Array.make Runtime.count ({ parameters = []; results = [] } : function_type) in
  let routine_line ~what ~expected (entry : Runtime.entry) =
    let held same = if same then () else differ counts what in
    let text routine = routine_text routine in
    match entry with
    | Runtime.Body routine ->
        counts.bodies <- counts.bodies + 1;
        let got = text routine in
        held (got = expected);
        if got = expected then counts.same_bodies <- counts.same_bodies + 1
        else print_endline (Printf.sprintf "  oracle %s\n  ocaml  %s" expected got)
    | Runtime.Stub routine ->
        counts.stubs <- counts.stubs + 1;
        let got = text routine in
        held (got = expected);
        if got = expected then counts.same_stubs <- counts.same_stubs + 1
        else print_endline (Printf.sprintf "  oracle %s\n  ocaml  %s" expected got)
    | Runtime.Body_not_ported | Runtime.Stub_not_ported -> counts.not_ported <- counts.not_ported + 1
  in
  List.iter
    (fun line ->
      match String.split_on_char '\t' line with
      | [ "" ] | [ "wasm-runtime 2" ] -> ()
      | [ "constant"; _; _ ] -> counts.not_ported <- counts.not_ported + 1
      | [ "area-bytes"; heap; numbers; hex ] ->
          counts.areas <- counts.areas + 1;
          let heap = bit (field "heap" heap) and table_kept = bit (field "numbers" numbers) in
          (match Memory_layout.area_bytes ~heap ~table_kept ~table:None with
           | None -> counts.areas_not_ported <- counts.areas_not_ported + 1
           | Some bytes ->
               if oracle_hex bytes = hex then counts.same_areas <- counts.same_areas + 1
               else differ counts (Printf.sprintf "area heap=%b table_kept=%b" heap table_kept))
      | [ "body"; first; area; numbers; frees; offset; name; signature; locals; hex ] ->
          let first = int_field "first" first and area = int_field "area" area in
          if not (List.mem (first, area) !points) then points := Long_lists.append !points [ (first, area) ];
          let every_call = bit (field "numbers" numbers) and frees = bit (field "frees" frees) in
          let offset = int_of_string offset in
          signatures.(offset) <- read_signature signature;
          if Runtime.routine_names.(offset) <> name then
            differ counts (Printf.sprintf "routine %d is %s here, %s in the oracle" offset Runtime.routine_names.(offset) name);
          let block = Runtime.block ~first ~area ~heap:true ~frees
              ~calls:(variant_calls ~first ~every_call) in
          routine_line
            ~what:(Printf.sprintf "body first=%d area=%d numbers=%b frees=%b %d %s" first area every_call frees offset name)
            ~expected:(String.concat "\t" [ signature; locals; hex ]) block.routines.(offset)
      | [ "kept"; first; heap; frees; calls; kinds; length ] ->
          counts.kept <- counts.kept + 1;
          let first = int_field "first" first in
          let heap = bit (field "heap" heap) and frees = bit (field "frees" frees) in
          let calls = field "calls" calls in
          let block = Runtime.block ~first ~area:0 ~heap ~frees ~calls:(chosen_calls ~first calls) in
          let got =
            String.init Runtime.count (fun offset ->
                match block.routines.(offset) with
                | Runtime.Body _ | Runtime.Body_not_ported -> 'b'
                | Runtime.Stub _ | Runtime.Stub_not_ported -> 's')
          in
          if got = kinds && string_of_int block.area_length = length then
            counts.same_kept <- counts.same_kept + 1
          else
            differ counts (Printf.sprintf "kept heap=%b frees=%b calls=%s: oracle %s %s, ocaml %s %d"
                             heap frees calls kinds length got block.area_length)
      | [ "reads"; first; area; index; name; signature; locals; hex ] ->
          let first = int_field "first" first in
          ignore (int_field "area" area);
          let index = int_of_string index in
          if String_reads.names.(index) <> name then
            differ counts (Printf.sprintf "read %d is %s here, %s in the oracle" index String_reads.names.(index) name);
          routine_line ~what:(Printf.sprintf "reads first=%d %d %s" first index name)
            ~expected:(String.concat "\t" [ signature; locals; hex ])
            (Runtime.Body (Runtime.reads ~first).(index))
      | "arguments" :: _ :: _ :: _ :: _ :: _ :: _ :: _ :: _ :: [] ->
          counts.not_ported <- counts.not_ported + 1
      | _ -> failwith ("compare_wasm_runtime: a line the format doesn't have: " ^ line))
    lines;
  let first, area = match !points with p :: _ -> p | [] -> failwith "compare_wasm_runtime: no body line" in
  let variant_file every_call frees =
    Printf.sprintf "runtime-numbers%d-frees%d.wasm" (Bool.to_int every_call) (Bool.to_int frees)
  in
  let manifest = Buffer.create 4096 in
  List.iter
    (fun (every_call, frees) ->
      let block = Runtime.block ~first ~area ~heap:true ~frees ~calls:(variant_calls ~first ~every_call) in
      let file = variant_file every_call frees in
      write_file (Filename.concat folder file)
        (Encode.module_bytes (variant_module ~first ~area ~block ~signatures));
      Buffer.add_string manifest ("module\t" ^ file ^ "\n"))
    [ (false, false); (false, true); (true, false); (true, true) ];
  List.iter (fun l -> Buffer.add_string manifest (l ^ "\n"))
    (unit_cases ~area ~file:(variant_file false true) ~every_call_file:(variant_file true true));
  write_file (Filename.concat folder "manifest.txt") (Buffer.contents manifest);
  Printf.printf
    "RUNTIME: %d of %d bodies and %d of %d stubs byte-identical; %d not ported yet; kept %d of %d; areas %d of %d (%d not ported yet)\n"
    counts.same_bodies counts.bodies counts.same_stubs counts.stubs counts.not_ported
    counts.same_kept counts.kept counts.same_areas counts.areas counts.areas_not_ported;
  if counts.differences > 0 then exit 1
