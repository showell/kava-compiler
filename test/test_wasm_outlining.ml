(* Outlining (wasm/lowering/outlining.ml): each rule beside its near miss,
   held exactly. First hand-made bodies, through Outlining.outlined itself:
   the fresh rule's edges, the branches a region may hold, the value-typed
   block, the names, which functions run once. Then compiled plants (the
   runs are oracles/wasm/extra's outlining-*.kava): which functions were
   added, with their parameters and results. Its line:
   `WASM OUTLINING: N of N cases`. *)

open Wasm_backend
open Wasm_lowering

let failures = ref 0
let checks = ref 0

let check what got expected =
  incr checks;
  if got <> expected then begin
    incr failures;
    Printf.printf "FAIL %s\n  got      %s\n  expected %s\n" what got expected
  end

let get x = Wasm_instr.Local_get (Local_index.of_int x)
let set x = Wasm_instr.Local_set (Local_index.of_int x)
let call f = Wasm_instr.Call (Func_index.of_int f)

(* A function of [locals] i64 locals and no parameters. *)
let lowered ?(locals = 4) body : Lower.lowered = { parameters = []; results = []; locals = List.init locals (fun _ -> Value_type.I64); body = Array.of_list body }

(* What outlined made of [program] (`_start` first, at index 10; added from
   100): each added function, `name: P in, R out`, then each line. *)
let outlined ?(taken = []) program =
  let named = List.mapi (fun i l -> (l, if i = 0 then "_start" else Printf.sprintf "f%d" i)) program in
  let o = Outlining.outlined ~start_index:10 ~first_added:100 ~taken named in
  String.concat "; "
    (List.map (fun ((l : Lower.lowered), name) -> Printf.sprintf "%s: %d in, %d out" name (List.length l.parameters) (List.length l.results)) o.added
    @ o.lines)

(* Each added function of [program] and the loops its body holds. *)
let deepest_shape program =
  let named = List.mapi (fun i l -> (l, if i = 0 then "_start" else Printf.sprintf "f%d" i)) program in
  let o = Outlining.outlined ~start_index:10 ~first_added:100 ~taken:[] named in
  String.concat "; "
    (List.map
       (fun ((l : Lower.lowered), name) ->
         let n = Array.fold_left (fun n (i : Wasm_instr.t) -> match i with Loop _ -> n + 1 | _ -> n) 0 l.body in
         Printf.sprintf "%s: %d loop%s" name n (if n = 1 then "" else "s"))
       o.added)

(* An outer loop around [region]. *)
let around region = (Wasm_instr.Loop Empty :: region) @ [ Wasm_instr.Br 0; Wasm_instr.End ]

(* A block holding a loop that holds [inside]. *)
let nest inside = [ Wasm_instr.Block Empty; Wasm_instr.Loop Empty ] @ inside @ [ Wasm_instr.End; Wasm_instr.End ]

let () =
  (* The fresh rule. *)
  check "a set first, its get after: the local is the added function's own"
    (outlined [ lowered (around (nest [ Wasm_instr.I64_const 1L; set 0; get 0; Wasm_instr.Drop ])) ])
    "_start_outlined_1: 0 in, 0 out; _start: the block at 1 outlined as _start_outlined_1, 0 in, 0 out";
  check "a get before the set in flat order (set x (x + 1)): a parameter, and a result"
    (outlined [ lowered (around (nest [ get 0; set 0 ])) ])
    "_start_outlined_1: 1 in, 1 out; _start: the block at 1 outlined as _start_outlined_1, 1 in, 1 out";
  check "a set in an if's then-arm, its get in the else-arm: a parameter"
    (outlined [ lowered (around (nest [ Wasm_instr.I32_const (Wasm_i32.of_int32 1l); Wasm_instr.If Empty; Wasm_instr.I64_const 1L; set 0; Wasm_instr.Else; get 0; Wasm_instr.Drop; Wasm_instr.End ])) ])
    "_start_outlined_1: 1 in, 1 out; _start: the block at 1 outlined as _start_outlined_1, 1 in, 1 out";
  check "a set and its get in the same arm: own"
    (outlined [ lowered (around (nest [ Wasm_instr.I32_const (Wasm_i32.of_int32 1l); Wasm_instr.If Empty; Wasm_instr.I64_const 1L; set 0; get 0; Wasm_instr.Drop; Wasm_instr.End ])) ])
    "_start_outlined_1: 0 in, 0 out; _start: the block at 1 outlined as _start_outlined_1, 0 in, 0 out";
  check "a set in a block after its br_if 0, the get after the block: a parameter"
    (outlined [ lowered (around (nest [ Wasm_instr.Block Empty; Wasm_instr.I32_const (Wasm_i32.of_int32 1l); Wasm_instr.Br_if 0; Wasm_instr.I64_const 1L; set 0; Wasm_instr.End; get 0; Wasm_instr.Drop ])) ])
    "_start_outlined_1: 1 in, 1 out; _start: the block at 1 outlined as _start_outlined_1, 1 in, 1 out";
  check "the set before the block with the br_if, the get after it: own"
    (outlined [ lowered (around (nest [ Wasm_instr.I64_const 1L; set 0; Wasm_instr.Block Empty; Wasm_instr.I32_const (Wasm_i32.of_int32 1l); Wasm_instr.Br_if 0; Wasm_instr.End; get 0; Wasm_instr.Drop ])) ])
    "_start_outlined_1: 0 in, 0 out; _start: the block at 1 outlined as _start_outlined_1, 0 in, 0 out";
  check "a loop region whose second pass reads what its first set: a parameter"
    (outlined [ lowered (around [ Wasm_instr.Loop Empty; get 0; Wasm_instr.Drop; Wasm_instr.I64_const 1L; set 0; Wasm_instr.I32_const (Wasm_i32.of_int32 0l); Wasm_instr.Br_if 0; Wasm_instr.End ]) ])
    "_start_outlined_1: 1 in, 1 out; _start: the block at 1 outlined as _start_outlined_1, 1 in, 1 out";
  check "a loop region that sets before it reads, each pass: own"
    (outlined [ lowered (around [ Wasm_instr.Loop Empty; Wasm_instr.I64_const 1L; set 0; get 0; Wasm_instr.Drop; Wasm_instr.I32_const (Wasm_i32.of_int32 0l); Wasm_instr.Br_if 0; Wasm_instr.End ]) ])
    "_start_outlined_1: 0 in, 0 out; _start: the block at 1 outlined as _start_outlined_1, 0 in, 0 out";
  check "a local written on some paths and read after the loop: a parameter and a result"
    (outlined [ lowered (around (nest [ Wasm_instr.I32_const (Wasm_i32.of_int32 1l); Wasm_instr.If Empty; Wasm_instr.I64_const 1L; set 0; Wasm_instr.End ]) @ [ get 0; Wasm_instr.Drop ]) ])
    "_start_outlined_1: 1 in, 1 out; _start: the block at 1 outlined as _start_outlined_1, 1 in, 1 out";
  check "written on every path and read after the loop: a parameter and a result too"
    (outlined [ lowered (around (nest [ Wasm_instr.I64_const 1L; set 0 ]) @ [ get 0; Wasm_instr.Drop ]) ])
    "_start_outlined_1: 1 in, 1 out; _start: the block at 1 outlined as _start_outlined_1, 1 in, 1 out";
  check "only read in the region: a parameter, no result"
    (outlined [ lowered (around (nest [ get 1; Wasm_instr.Drop ]) @ [ Wasm_instr.I64_const 1L; set 1 ]) ])
    "_start_outlined_1: 1 in, 0 out; _start: the block at 1 outlined as _start_outlined_1, 1 in, 0 out";
  (* The branches. *)
  check "a branch to the region's own label: inside it"
    (outlined [ lowered (around (nest [ Wasm_instr.Br 1 ])) ])
    "_start_outlined_1: 0 in, 0 out; _start: the block at 1 outlined as _start_outlined_1, 0 in, 0 out";
  check "a branch past the region's label: refused, its inner block tried"
    (outlined [ lowered (around ([ Wasm_instr.Block Empty; Wasm_instr.Br 1 ] @ nest [] @ [ Wasm_instr.End ])) ])
    "_start_outlined_1: 0 in, 0 out; _start: the block at 1 refused: a branch leaves it; _start: the block at 3 outlined as _start_outlined_1, 0 in, 0 out";
  check "a br_table whose default leaves the region: refused"
    (outlined [ lowered (around (nest [ Wasm_instr.I32_const (Wasm_i32.of_int32 0l); Wasm_instr.Br_table ([| 0 |], 2) ])) ])
    "_start: the block at 1 refused: a branch leaves it; _start: the block at 2 refused: a branch leaves it";
  check "a br_table whose every target is inside: moved"
    (outlined [ lowered (around (nest [ Wasm_instr.I32_const (Wasm_i32.of_int32 0l); Wasm_instr.Br_table ([| 0 |], 1) ])) ])
    "_start_outlined_1: 0 in, 0 out; _start: the block at 1 outlined as _start_outlined_1, 0 in, 0 out";
  check "a return: refused"
    (outlined [ lowered (around (nest [ Wasm_instr.Return ])) ])
    "_start: the block at 1 refused: a return in it; _start: the block at 2 refused: a return in it";
  check "a loop with no loop inside: nothing moves"
    (outlined [ lowered (around [ Wasm_instr.Block Empty; get 0; Wasm_instr.Drop; Wasm_instr.End ]) ])
    "";
  check "a value-typed block holding a loop is not taken, its empty block inside it is"
    (outlined [ lowered (around ([ Wasm_instr.Block (Value I64) ] @ nest [] @ [ Wasm_instr.I64_const 1L; Wasm_instr.End; Wasm_instr.Drop ])) ])
    "_start_outlined_1: 0 in, 0 out; _start: the block at 2 outlined as _start_outlined_1, 0 in, 0 out";
  (* Again inside an added function. *)
  check "a three-deep nest: the round moves, and its middle loop again"
    (outlined [ lowered (around (nest (nest []))) ])
    "_start_outlined_1: 0 in, 0 out; _start_outlined_2: 0 in, 0 out; _start: the block at 1 outlined as _start_outlined_1, 0 in, 0 out; _start_outlined_1: the block at 2 outlined as _start_outlined_2, 0 in, 0 out";
  (* Names. *)
  check "a name taken by another code is stepped around"
    (outlined ~taken:[ "_start_outlined_1" ] [ lowered (around (nest [])) ])
    "_start_outlined_2: 0 in, 0 out; _start: the block at 1 outlined as _start_outlined_2, 0 in, 0 out";
  (* Runs once. *)
  let nested = lowered (around (nest [])) in
  check "called once from _start, outside a loop: moved"
    (outlined [ lowered [ call 11 ]; nested ])
    "f1_outlined_1: 0 in, 0 out; f1: the block at 1 outlined as f1_outlined_1, 0 in, 0 out";
  check "called twice: not moved" (outlined [ lowered [ call 11; call 11 ]; nested ]) "";
  check "called once, inside a loop: not moved" (outlined [ lowered [ Wasm_instr.Loop Empty; call 11; Wasm_instr.End ]; nested ]) "";
  check "called once from a function that runs once: moved"
    (outlined [ lowered [ call 11 ]; lowered [ call 12 ]; nested ])
    "f2_outlined_1: 0 in, 0 out; f2: the block at 1 outlined as f2_outlined_1, 0 in, 0 out";
  check "called once from _start and once by itself: not moved"
    (outlined [ lowered [ call 11 ]; lowered (call 11 :: around (nest [])) ])
    "";
  check "never called: not moved" (outlined [ lowered []; nested ]) "";
  check "f1 and f2 calling each other once, _start calling f1: neither runs once"
    (outlined [ lowered [ call 11 ]; lowered [ call 12 ]; lowered (call 11 :: around (nest [])) ])
    "";
  check "f1 and f2 calling each other once, no call from _start: neither runs once"
    (outlined [ lowered []; lowered (call 12 :: around (nest [])); lowered (call 11 :: around (nest [])) ])
    "";
  check "the near miss, f2 called once by f1 alone: moved"
    (outlined [ lowered [ call 11 ]; lowered [ call 12 ]; lowered (around (nest [])) ])
    "f2_outlined_1: 0 in, 0 out; f2: the block at 1 outlined as f2_outlined_1, 0 in, 0 out";
  (* A region in an if's arm. *)
  let one = Wasm_instr.I32_const (Wasm_i32.of_int32 1l) in
  check "a region in an if's else arm: moved"
    (outlined [ lowered (around ([ one; Wasm_instr.If Empty; Wasm_instr.Else ] @ nest [] @ [ Wasm_instr.End ])) ])
    "_start_outlined_1: 0 in, 0 out; _start: the block at 4 outlined as _start_outlined_1, 0 in, 0 out";
  check "a region in an if's then arm whose branch leaves the if: refused"
    (outlined [ lowered (around ([ one; Wasm_instr.If Empty ] @ nest [ Wasm_instr.Br 2 ] @ [ Wasm_instr.Else; Wasm_instr.End ])) ])
    "_start: the block at 3 refused: a branch leaves it; _start: the block at 4 refused: a branch leaves it";
  (* A br_table's other targets. *)
  check "a br_table whose non-default target leaves the region: refused"
    (outlined [ lowered (around (nest [ Wasm_instr.I32_const (Wasm_i32.of_int32 0l); Wasm_instr.Br_table ([| 2 |], 0) ])) ])
    "_start: the block at 1 refused: a branch leaves it; _start: the block at 2 refused: a branch leaves it";
  check "a br_table whose non-default target is the region's own label: moved"
    (outlined [ lowered (around (nest [ Wasm_instr.I32_const (Wasm_i32.of_int32 0l); Wasm_instr.Br_table ([| 1 |], 0) ])) ])
    "_start_outlined_1: 0 in, 0 out; _start: the block at 1 outlined as _start_outlined_1, 0 in, 0 out";
  (* most_crossing: a block reading locals 0 to n - 1 around a nest. *)
  let reading n = List.concat (List.init n (fun x -> [ get x; Wasm_instr.Drop ])) in
  check "a region of 33 parameters: refused, its inner block moved"
    (outlined [ lowered ~locals:40 (around ([ Wasm_instr.Block Empty ] @ reading 33 @ nest [] @ [ Wasm_instr.End ])) ])
    "_start_outlined_1: 0 in, 0 out; _start: the block at 1 refused: 33 parameters, past 32; _start: the block at 68 outlined as _start_outlined_1, 0 in, 0 out";
  check "a region of 32 parameters: moved"
    (outlined [ lowered ~locals:40 (around ([ Wasm_instr.Block Empty ] @ reading 32 @ nest [] @ [ Wasm_instr.End ])) ])
    "_start_outlined_1: 32 in, 0 out; _start: the block at 1 outlined as _start_outlined_1, 32 in, 0 out";
  (* deepest: each added function searched again, to 3 levels. *)
  let rec nests k = if k = 0 then [] else nest (nests (k - 1)) in
  check "a nest 5 deep: 3 levels of added functions, the third not searched again (its 3 loops kept)"
    (deepest_shape [ lowered (around (nests 5)) ])
    "_start_outlined_1: 1 loop; _start_outlined_2: 1 loop; _start_outlined_3: 3 loops";
  check "a nest 3 deep: 3 levels, each keeping its own loop"
    (deepest_shape [ lowered (around (nests 3)) ])
    "_start_outlined_1: 1 loop; _start_outlined_2: 1 loop; _start_outlined_3: 1 loop"

(* The added functions of a compiled plant, `name (P in, R out)`, in index
   order. *)
let added path =
  let text = In_channel.with_open_bin path In_channel.input_all in
  match Program_module.compiled ~file:(Filename.basename path) ~exports:[] ~keep:[] ~free_body:Listing text with
  | Compiled c ->
      let types = Array.of_list c.wasm.types in
      String.concat ", "
        (List.filter_map
           (fun (code : Wasm_module.code) ->
             match code.code_name with
             | Some name when (let rec has i = i + 10 <= String.length name && (String.sub name i 10 = "_outlined_" || has (i + 1)) in has 0) ->
                 let t = types.((code.code_type_index :> int)) in
                 Some (Printf.sprintf "%s (%d in, %d out)" name (List.length t.parameters) (List.length t.results))
             | _ -> None)
           c.wasm.codes)
  | Kava_refused why -> "kava refused: " ^ why
  | Lowering_refused r -> r.what

let plant name = "../test_programs/wasm/plants/" ^ name

let () =
  (* Since Unrolled_loops writes f's for-of over places once per item, the
     bits loop's round holds no loop, so only main's round moves. *)
  (* Site inlining (Inlining) copies count_squares into race_line at its
     loop site, so race_line's nests move; rocco's frame runs many times
     and moves nothing. *)
  check "squares: race_line's two nests, count_squares copied in"
    (added "../benchmark_kava_programs/squares_race.kava") "race_line_outlined_1 (5 in, 1 out), race_line_outlined_2 (5 in, 1 out)";
  check "rocco: nothing moved" (added "../benchmark_kava_programs/rocco.kava") "";
  check "nibble: main's round (the bits loop's own round holds no loop since the unroll)"
    (added "../benchmark_kava_programs/nibble_machine.kava")
    "main_outlined_1 (4 in, 3 out)";
  check "written on some paths: last and every, in and out, with r"
    (added (plant "outlining-written-some-paths.kava")) "_start_outlined_1 (3 in, 2 out)";
  check "branches: inner's and outerContinue's rounds move, outerBreak's (a break of the outer loop) stays"
    (added (plant "outlining-branches.kava")) "_start_outlined_1 (1 in, 1 out), _start_outlined_2 (2 in, 1 out)";
  check "return: after's round moves, inside's (a return in the inner loop) stays"
    (added (plant "outlining-return.kava")) "_start_outlined_1 (2 in, 1 out)";
  check "trap: the round holding the item read moves" (added (plant "outlining-trap.kava")) "main_outlined_1 (2 in, 0 out)";
  check "runs once: the program's own _start_outlined_1, deep's round, the top-level nest, deep's middle loop; twice stays"
    (added (plant "outlining-runs-once.kava"))
    "_start_outlined_1 (1 in, 1 out), _start_outlined_2 (2 in, 1 out), _start_outlined_3 (2 in, 1 out), _start_outlined_4 (3 in, 1 out)";
  Printf.printf "WASM OUTLINING: %d of %d cases\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
