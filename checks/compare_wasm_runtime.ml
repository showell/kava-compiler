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

     RUNTIME: b of B bodies and s of S stubs byte-identical; p not ported yet; kept m of M; areas a of A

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
let variant_module ?after ?(constants = []) ~first ~area ~(block : Runtime.t) ~(signatures : function_type array) () =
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
     the heap starts at 552, past the area. *)
  let sequence = [
    answer sequence_file "allocate" "16" "552";
    answer sequence_file "allocate" "16" "568";
    answer sequence_file "free" "552,16" "undefined";
    answer sequence_file "allocate" "16" "552";
    answer sequence_file "free" "568,32" "undefined";
    answer sequence_file "allocate" "17" "568";
    answer sequence_file "allocate" "16" "584";
    answer sequence_file "floor" "1000" "undefined";
    answer sequence_file "free" "584,16" "undefined";
    answer sequence_file "allocate" "16" "600";
    answer sequence_file "lists_reset" "1000" "undefined";
    answer sequence_file "allocate" "200000" "616";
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

let () =
  if Array.length Sys.argv <> 3 then fail_usage ();
  let lines = String.split_on_char '\n' (read_file Sys.argv.(1)) in
  let folder = Sys.argv.(2) in
  let counts = { bodies = 0; same_bodies = 0; stubs = 0; same_stubs = 0; not_ported = 0;
                 kept = 0; same_kept = 0; areas = 0; same_areas = 0; constants = 0; same_constants = 0;
                 differences = 0 } in
  let points = ref [] in
  (* Number's text's address, from the constant line. *)
  let number_text_at = ref 0 in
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
      | [ "constant"; text; at ] ->
          counts.constants <- counts.constants + 1;
          number_text_at := int_of_string at;
          if text = Arguments_runtime.number_text then counts.same_constants <- counts.same_constants + 1
          else differ counts (Printf.sprintf "constant: oracle %S, ocaml %S" text Arguments_runtime.number_text)
      | [ "area-bytes"; heap; numbers; hex ] ->
          counts.areas <- counts.areas + 1;
          let heap = bit (field "heap" heap) and table_kept = bit (field "numbers" numbers) in
          if oracle_hex (Runtime.area_bytes ~heap ~table_kept) = hex then
            counts.same_areas <- counts.same_areas + 1
          else differ counts (Printf.sprintf "area heap=%b table_kept=%b" heap table_kept)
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
      | [ "arguments"; first; area; uses; index; name; signature; locals; hex ] ->
          let first = int_field "first" first in
          ignore (int_field "area" area);
          let uses = field "uses" uses in
          let uses : Arguments_runtime.uses = { arguments = uses.[0] = '1'; numbers = uses.[1] = '1' } in
          let index = int_of_string index in
          if Arguments_runtime.names.(index) <> name then
            differ counts (Printf.sprintf "argument routine %d is %s here, %s in the oracle" index Arguments_runtime.names.(index) name);
          (* The places the printer gives (WasmRuntime.roc): the WASI imports 2
             and 3, process.argv's global 1. *)
          let routines =
            Array.of_list (Runtime.arguments ~first ~uses ~sizes_import:2 ~values_import:3 ~global:1
                             ~number_text_at:!number_text_at)
          in
          let wanted = if index = Arguments_runtime.array_routine then uses.arguments else uses.numbers in
          routine_line ~what:(Printf.sprintf "arguments first=%d %d %s" first index name)
            ~expected:(String.concat "\t" [ signature; locals; hex ])
            (if wanted then Runtime.Body routines.(index) else Runtime.Stub routines.(index))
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
        (Encode.module_bytes (variant_module ~first ~area ~block ~signatures ()));
      Buffer.add_string manifest ("module\t" ^ file ^ "\n"))
    [ (false, false); (false, true); (true, false); (true, true) ];
  (* The allocator's sequence runs on a module of its own, its heap fresh. *)
  let sequence_file = "runtime-sequence.wasm" in
  let sequence_block =
    Runtime.block ~first ~area ~heap:true ~frees:true ~calls:(variant_calls ~first ~every_call:false) in
  write_file (Filename.concat folder sequence_file)
    (Encode.module_bytes (variant_module ~first ~area ~block:sequence_block ~signatures ()));
  Buffer.add_string manifest ("module\t" ^ sequence_file ^ "\n");
  (* The arrays' and objects' scenarios, on modules that free and that
     keep, each fresh, so a freed block's reuse is known. *)
  List.iter
    (fun frees ->
      let file = Printf.sprintf "runtime-heap-frees%d.wasm" (Bool.to_int frees) in
      let block =
        Runtime.block ~first ~area ~heap:true ~frees ~calls:(variant_calls ~first ~every_call:false) in
      write_file (Filename.concat folder file)
        (Encode.module_bytes (variant_module ~first ~area ~block ~signatures ()));
      Buffer.add_string manifest (Printf.sprintf "module\t%s\nheap\t%s\t%d\n" file file (Bool.to_int frees)))
    [ false; true ];
  (* Arguments' routines after the block, as a module whose program reads
     process.argv and calls Number has them: the WASI imports 2 and 3, the
     array's global 1, Number's text a constant at data_start. *)
  let arguments_file = "runtime-arguments.wasm" in
  let number_text_at = Memory_layout.data_start in
  let arguments_block =
    Runtime.block ~first ~area ~heap:true ~frees:true ~calls:(variant_calls ~first ~every_call:true) in
  let arguments =
    Runtime.arguments ~first ~uses:{ arguments = true; numbers = true } ~sizes_import:2 ~values_import:3
      ~global:1 ~number_text_at
  in
  let constant =
    let text = Arguments_runtime.number_text in
    let b = Buffer.create 128 in
    Buffer.add_int64_le b (Int64.of_int (String.length text));
    Buffer.add_int64_le b (Int64.of_int (String.length text));
    Buffer.add_string b text;
    Buffer.contents b
  in
  write_file (Filename.concat folder arguments_file)
    (Encode.module_bytes
       (variant_module ~first ~area ~block:arguments_block ~signatures
          ~after:(Long_lists.mapi (fun index routine -> (Arguments_runtime.names.(index), routine)) arguments)
          ~constants:[ (number_text_at, constant) ] ()));
  Buffer.add_string manifest (Printf.sprintf "module\t%s\narguments\t%s\n" arguments_file arguments_file);
  List.iter (fun l -> Buffer.add_string manifest (l ^ "\n"))
    (unit_cases ~area ~file:(variant_file false true) ~every_call_file:(variant_file true true)
       ~sequence_file ~numbers:(oracle_numbers "oracles/vm/numbers"));
  write_file (Filename.concat folder "manifest.txt") (Buffer.contents manifest);
  Printf.printf
    "RUNTIME: %d of %d bodies and %d of %d stubs byte-identical; %d not ported yet; kept %d of %d; areas %d of %d; constants %d of %d\n"
    counts.same_bodies counts.bodies counts.same_stubs counts.stubs counts.not_ported
    counts.same_kept counts.kept counts.same_areas counts.areas counts.same_constants counts.constants;
  if counts.differences > 0 then exit 1
