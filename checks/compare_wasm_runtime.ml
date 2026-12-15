(* The runtime's compare (the wasm design's tier R): holds wasm/runtime.ml
   and its routines to oracles/wasm/runtime/runtime.txt, the `wasm-runtime
   1` oracle (oracles/roc/WasmRuntime.roc's header says the format), and
   writes the modules node validates and runs
   (scripts/wasm_runtime_compare.shale):

     compare_wasm_runtime <runtime.txt> <folder>

   Each `area-bytes` line is held to Memory_layout's bytes; each `body`
   line to the routine at its offset under its variant, its signature,
   locals and instructions' bytes; each `kept` line to Runtime.block's
   choice of body or stub for its calls, and to the area's length; the
   `arguments` and `reads` lines to their routines. A line whose routine,
   or whose area's table, this port doesn't have yet is counted not ported,
   never as a difference. It prints each difference, then

     RUNTIME: k of K bodies byte-identical; p not ported yet; kept m of M; areas a of A (q not ported yet)

   and exits 1 on any difference. Into the folder it writes, for each of
   the four body variants, a module of the whole block (the four WASI
   imports, then the 42 routines, a stub with the oracle's signature where
   this port has no body yet; memory 0 and its small area; the heap's and
   process.argv's globals), each ported routine exported by its name, and
   manifest.txt for checks/wasm_runtime.mjs: a `module` line each, and the
   unit cases (`remainder` held to node's own %, `call` held to what it
   writes and how it exits). *)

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

let hex_of_string s =
  let b = Buffer.create (2 * String.length s) in
  String.iter (fun c -> Buffer.add_string b (Printf.sprintf "%02x" (Char.code c))) s;
  Buffer.contents b

let hex_or_dash s = if s = "" then "-" else hex_of_string s

let type_text : Value_type.t -> string = function
  | I32 -> "i32" | I64 -> "i64" | F32 -> "f32" | F64 -> "f64"

let type_of_text = function
  | "i32" -> Value_type.I32 | "i64" -> I64 | "f32" -> F32 | "f64" -> F64
  | other -> failwith ("compare_wasm_runtime: a type `" ^ other ^ "`")

let types_text types = String.concat "," (List.map type_text types)

let types_of_text = function
  | "" | "-" -> []
  | text -> List.map type_of_text (String.split_on_char ',' text)

(* `(<types>)->(<types>)` back to a function type. *)
let signature_of_text text =
  match String.index_opt text '>' with
  | Some arrow when arrow > 0 && text.[arrow - 1] = '-' ->
      let inner s = String.sub s 1 (String.length s - 2) in
      let parameters = inner (String.sub text 0 (arrow - 1)) in
      let results = inner (String.sub text (arrow + 1) (String.length text - arrow - 1)) in
      ({ parameters = types_of_text parameters; results = types_of_text results }
        : Wasm_module.function_type)
  | _ -> failwith ("compare_wasm_runtime: a signature `" ^ text ^ "`")

(* A routine as the oracle writes it: signature, locals, the body's hex. *)
let routine_text (routine : Runtime_routine.t) =
  let b = Buffer.create 256 in
  List.iter (Encode.write_instruction b) routine.body;
  Printf.sprintf "(%s)->(%s)\t%s\t%s"
    (types_text routine.signature.parameters)
    (types_text routine.signature.results)
    (if routine.locals = [] then "-" else types_text routine.locals)
    (hex_or_dash (Buffer.contents b))

let bit text = match text with
  | "1" -> true | "0" -> false
  | _ -> failwith ("compare_wasm_runtime: a bit `" ^ text ^ "`")

(* `name=value` to value. *)
let field name text =
  let prefix = name ^ "=" in
  let n = String.length prefix in
  if String.length text >= n && String.sub text 0 n = prefix then
    String.sub text n (String.length text - n)
  else failwith ("compare_wasm_runtime: `" ^ name ^ "=` expected, read `" ^ text ^ "`")

type counts = {
  mutable bodies : int; mutable same_bodies : int; mutable bodies_not_ported : int;
  mutable kept : int; mutable same_kept : int;
  mutable areas : int; mutable same_areas : int; mutable areas_not_ported : int;
  mutable differences : int;
}

let differ counts what =
  counts.differences <- counts.differences + 1;
  if counts.differences <= 20 then print_endline ("DIFFER " ^ what)

(* The deciding calls, in the kept lines' bit order (WasmRuntime.roc's CALLS). *)
let deciding_calls ~first =
  let own = first + Runtime.own_offset in
  [ own + Runtime.print_number_routine; own + Runtime.write_number_routine;
    first + Runtime.number_joined_routine; own + Runtime.remainder_routine;
    own + Runtime.print_boolean_routine; own + Runtime.write_boolean_routine;
    own + Runtime.trap_routine; first + Runtime.slice_routine ]

let chosen_calls ~first mask_text =
  List.filteri (fun k _ -> mask_text.[k] = '1') (deciding_calls ~first)

(* The calls a body variant is built under (WasmRuntime.roc's body lines). *)
let variant_calls ~first ~numbers =
  if numbers then deciding_calls ~first
  else
    let own = first + Runtime.own_offset in
    [ own + Runtime.remainder_routine; own + Runtime.print_boolean_routine ]

(* The module node validates for one body variant: the oracle's signature
   for each offset, this port's body where it has one. *)
let variant_module ~first ~area ~(block : Runtime.t) ~(signatures : Wasm_module.function_type array) =
  let types = ref [] in
  let type_index signature =
    let rec find i = function
      | [] -> types := !types @ [ signature ]; i
      | s :: rest -> if s = signature then i else find (i + 1) rest
    in
    Type_index.of_int (find 0 !types)
  in
  let fd_write = type_index { parameters = [ I32; I32; I32; I32 ]; results = [ I32 ] } in
  let exit_type = type_index { parameters = [ I32 ]; results = [] } in
  let args_type = type_index { parameters = [ I32; I32 ]; results = [ I32 ] } in
  let import name type_index : Wasm_module.function_import =
    { module_name = "wasi_snapshot_preview1"; name; type_index }
  in
  let imports =
    [ import "fd_write" fd_write; import "proc_exit" exit_type;
      import "args_sizes_get" args_type; import "args_get" args_type ]
  in
  let codes =
    Array.to_list
      (Array.mapi
         (fun offset entry ->
           let routine : Runtime_routine.t =
             match entry with
             | Runtime.Routine routine -> routine
             | Runtime.Body_not_ported | Runtime.Stub_not_ported ->
                 { signature = signatures.(offset); locals = []; body = [ Wasm_instr.Unreachable ] }
           in
           ({ code_type_index = type_index routine.signature; locals = routine.locals;
              body = Array.of_list routine.body; code_name = Some Runtime.routine_names.(offset) }
             : Wasm_module.code))
         block.routines)
  in
  let exports =
    List.concat
      (List.mapi
         (fun offset entry ->
           match entry with
           | Runtime.Routine routine when not (Runtime_routine.is_stub routine) ->
               [ ({ export_name = Runtime.routine_names.(offset);
                    target = Function (Func_index.of_int (first + offset)) } : Wasm_module.export) ]
           | _ -> [])
         (Array.to_list block.routines))
  in
  ({ Wasm_module.empty with
     types = !types;
     function_imports = imports;
     codes;
     memories = [ Limits.memory ~min_pages:1 ];
     globals = [ { mutability = Mutable; initial_value = Initial_i32 (Wasm_i32.of_int32 0l) };
                 { mutability = Mutable; initial_value = Initial_i64 0L } ];
     exports = { export_name = "memory"; target = Memory (Memory_index.of_int 0) } :: exports;
     data_segments = [ { data_offset = Wasm_i32.of_int32 (Int32.of_int area);
                         bytes = Memory_layout.small_area_bytes } ];
   } : Wasm_module.t)

(* The unit cases node runs (checks/wasm_runtime.mjs): the remainder held
   to node's own %, over small cases and the edges (zeros, infinities,
   NaN, subnormals, the largest double); and the writing routines held to
   what they write (fd_write writes at most 3 bytes a call there, so
   write_all's loop over a short write is exercised) and how they end. *)
let unit_cases ~area ~file ~trap_file =
  let remainders = [
    "5.5,2"; "-5.5,2"; "5.5,-2"; "7,7"; "1,3"; "0,3"; "-0,3"; "3,0"; "3,-0";
    "Infinity,2"; "-Infinity,2"; "5,Infinity"; "5,-Infinity"; "NaN,2"; "2,NaN";
    "5e-324,3e-324"; "1e-310,3e-320"; "1.7976931348623157e308,3";
    "1.7976931348623157e308,5e-324"; "1e300,1e-300"; "123456789.125,0.001";
    "9007199254740993,10"; "-1e-7,1e-8"; "2.2250738585072014e-308,1e-308";
  ] in
  let texts = area + Memory_layout.booleans_offset in
  List.map (fun xy -> Printf.sprintf "remainder\t%s\tremainder\t%s" file xy) remainders
  @ [
    Printf.sprintf "call\t%s\tboolean_print\t0\tfalse\\n\t\t0" file;
    Printf.sprintf "call\t%s\tboolean_print\t1\ttrue\\n\t\t0" file;
    Printf.sprintf "call\t%s\tboolean_write\t1\ttrue \t\t0" file;
    Printf.sprintf "call\t%s\twrite_all\t%d,9\tfalsetrue\t\t0" file texts;
    Printf.sprintf "call\t%s\twrite_all\t%d,0\t\t\t0" file texts;
    Printf.sprintf "call\t%s\twrite_all\t%d,1\tf\t\t0" file texts;
    Printf.sprintf "call\t%s\ttrap\t%d,5,0,0,0,0\t\tfalse\\n\t1" trap_file texts;
    Printf.sprintf "call\t%s\ttrap\t%d,0,0,0,0,0\t\t\\n\t1" trap_file texts;
    Printf.sprintf "call\t%s\ttrap\t%d,4,0,0,%d,5\t\ttrue\\n\t1" trap_file (texts + 5) texts;
  ]

let () =
  if Array.length Sys.argv <> 3 then fail_usage ();
  let lines = String.split_on_char '\n' (read_file Sys.argv.(1)) in
  let folder = Sys.argv.(2) in
  let first = ref 0 and area = ref 0 in
  let counts = { bodies = 0; same_bodies = 0; bodies_not_ported = 0; kept = 0; same_kept = 0;
                 areas = 0; same_areas = 0; areas_not_ported = 0; differences = 0 } in
  let signatures = Array.make Runtime.count ({ parameters = []; results = [] } : Wasm_module.function_type) in
  let body_line ~what ~expected ~(routine : Runtime_routine.t option) =
    counts.bodies <- counts.bodies + 1;
    match routine with
    | None -> counts.bodies_not_ported <- counts.bodies_not_ported + 1
    | Some routine ->
        let got = routine_text routine in
        if got = expected then counts.same_bodies <- counts.same_bodies + 1
        else differ counts (Printf.sprintf "%s\n  oracle %s\n  ocaml  %s" what expected got)
  in
  List.iter
    (fun line ->
      match String.split_on_char '\t' line with
      | [ "" ] | [ "wasm-runtime 1" ] -> ()
      | [ "first"; n ] -> first := int_of_string n
      | [ "area"; n ] -> area := int_of_string n
      | [ "constant"; _; _ ] -> ()
      | [ "area-bytes"; heap; numbers; hex ] ->
          counts.areas <- counts.areas + 1;
          let heap = bit (field "heap" heap) and numbers = bit (field "numbers" numbers) in
          (match Memory_layout.area_bytes ~heap ~numbers ~table:None with
           | None -> counts.areas_not_ported <- counts.areas_not_ported + 1
           | Some bytes ->
               if hex_or_dash bytes = hex then counts.same_areas <- counts.same_areas + 1
               else differ counts (Printf.sprintf "area heap=%b numbers=%b" heap numbers))
      | [ "body"; numbers; frees; offset; name; signature; locals; hex ] ->
          let numbers = bit (field "numbers" numbers) and frees = bit (field "frees" frees) in
          let offset = int_of_string offset in
          signatures.(offset) <- signature_of_text signature;
          if Runtime.routine_names.(offset) <> name then
            differ counts (Printf.sprintf "routine %d is %s here, %s in the oracle" offset Runtime.routine_names.(offset) name);
          let block = Runtime.block ~first:!first ~area:!area ~heap:true ~frees
              ~calls:(variant_calls ~first:!first ~numbers) in
          let routine = match block.routines.(offset) with
            | Runtime.Routine r -> Some r
            | Runtime.Body_not_ported | Runtime.Stub_not_ported -> None
          in
          body_line ~what:(Printf.sprintf "body numbers=%b frees=%b %d %s" numbers frees offset name)
            ~expected:(String.concat "\t" [ signature; locals; hex ]) ~routine
      | [ "kept"; heap; frees; calls; kinds; length ] ->
          counts.kept <- counts.kept + 1;
          let heap = bit (field "heap" heap) and frees = bit (field "frees" frees) in
          let calls = field "calls" calls in
          let block = Runtime.block ~first:!first ~area:!area ~heap ~frees
              ~calls:(chosen_calls ~first:!first calls) in
          let got =
            String.init Runtime.count (fun offset ->
                match block.routines.(offset) with
                | Runtime.Routine r -> if Runtime_routine.is_stub r then 's' else 'b'
                | Runtime.Stub_not_ported -> 's'
                | Runtime.Body_not_ported -> 'b')
          in
          if got = kinds && string_of_int block.area_length = length then
            counts.same_kept <- counts.same_kept + 1
          else
            differ counts (Printf.sprintf "kept heap=%b frees=%b calls=%s: oracle %s %s, ocaml %s %d"
                             heap frees calls kinds length got block.area_length)
      | [ "arguments"; uses; index; name; signature; locals; hex ] ->
          body_line ~what:(Printf.sprintf "arguments %s %s %s" uses index name)
            ~expected:(String.concat "\t" [ signature; locals; hex ]) ~routine:None
      | [ "reads"; index; name; signature; locals; hex ] ->
          body_line ~what:(Printf.sprintf "reads %s %s" index name)
            ~expected:(String.concat "\t" [ signature; locals; hex ]) ~routine:None
      | _ -> failwith ("compare_wasm_runtime: a line the format doesn't have: " ^ line))
    lines;
  let manifest = Buffer.create 4096 in
  List.iter
    (fun (numbers, frees) ->
      let block = Runtime.block ~first:!first ~area:!area ~heap:true ~frees
          ~calls:(variant_calls ~first:!first ~numbers) in
      let file = Printf.sprintf "runtime-numbers%d-frees%d.wasm" (Bool.to_int numbers) (Bool.to_int frees) in
      write_file (Filename.concat folder file)
        (Encode.module_bytes (variant_module ~first:!first ~area:!area ~block ~signatures));
      Buffer.add_string manifest ("module\t" ^ file ^ "\n");
      ())
    [ (false, false); (false, true); (true, false); (true, true) ];
  List.iter (fun l -> Buffer.add_string manifest (l ^ "\n"))
    (unit_cases ~area:!area ~file:"runtime-numbers0-frees1.wasm" ~trap_file:"runtime-numbers1-frees1.wasm");
  write_file (Filename.concat folder "manifest.txt") (Buffer.contents manifest);
  Printf.printf "RUNTIME: %d of %d bodies byte-identical; %d not ported yet; kept %d of %d; areas %d of %d (%d not ported yet)\n"
    counts.same_bodies counts.bodies counts.bodies_not_ported counts.same_kept counts.kept
    counts.same_areas counts.areas counts.areas_not_ported;
  if counts.differences > 0 then exit 1
