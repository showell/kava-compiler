(* growth_counted.exe: one compiler workload at a size, for
   scripts/compiler_growth.shale, which runs it under callgrind and counts
   only the instructions inside [counted_work] (--toggle-collect). Counts, not
   CPU time: the same on every run, so a busy box cannot move a verdict, and
   they see a square scan that allocates nothing, which words miss.

     growth_counted.exe <probe> <n>

   Each probe's input is built and read outside [measured]; the work held
   runs once inside [counted_work], from a settled heap. *)

open Middle

(* A settled heap first, so a collection the input's build left owing is
   not counted against the work. *)
let[@inline never] counted_work (work : unit -> unit) = work ()

let measured work =
  Gc.full_major ();
  counted_work work

(* claims_measured: a size of n roots over n parameters, each found by a
   table (test_middle.ml holds its outcome). *)
let claimed n =
  let names = List.init n (fun i -> Printf.sprintf "p%d" i) in
  Printf.sprintf "function f(%s): i64 cost linear(%s) {\n  return 0;\n}\nsize f(%s) {\n  return [%s];\n}\nconsole.log(1);\n"
    (String.concat ", " (List.map (fun name -> name ^ ": i64") names)) (String.concat " + " names) (String.concat ", " names) (String.concat ", " names)

(* read's and typed's: n expects, untyped and typed. *)
let expects ~typed n =
  (if typed then "const a: number = 1;\n" else "const a = 1;\n") ^ String.concat "" (List.init n (fun _ -> "expect a + 1 === 2;\n")) ^ "console.log(a);\n"

let () =
  match Sys.argv with
  | [| _; probe; size |] -> (
    let n = int_of_string size in
    match probe with
    | "claims" ->
      let reader = match Kava_reader.read ~file:"t.kava" (claimed n) with Ok facts -> facts | Error refusal -> failwith ("refused: " ^ refusal.why) in
      measured (fun () -> ignore (Rules_on_reader.claims_measured reader : (unit, Refusal.t) result))
    | "read" ->
      let text = expects ~typed:false n in
      measured (fun () -> match Kava_program.read ~file:"t.kava" text with Ok read -> ignore (List.length read.expect_traps) | Error _ -> ())
    | "typed" ->
      let text = expects ~typed:true n in
      measured (fun () -> match Kava_program.typed ~file:"t.kava" text with Ok _ -> () | Error _ -> ())
    | other -> failwith ("growth_counted: no probe " ^ other ^ "; the probes are claims, read and typed"))
  | _ -> failwith "growth_counted: give a probe (claims, read or typed) and a size"
