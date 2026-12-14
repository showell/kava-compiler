(* A tripwire for Compile (vm/compile.ml) time that grows faster than the
   program, in the two shapes that once did: a chain of `.map(function ...)`
   links (each call once stored its callee's whole spine as text) and
   functions nested N deep. Compile alone is timed: the front end runs once
   per program, outside the clock, and nothing is printed. It fails when
   the 2N program takes more than [ratio_bound] times the N program (linear
   work doubles; quadratic work quadruples). Each time is the least of
   [rounds] runs of this process's CPU time (Sys.time), so a busy box slows
   a run but rarely all of them, and a full collection before each run
   starts every one from the same heap. N is 3200 for the chain and 6400
   for the nesting, so the 2N runs take about 0.1 and 0.35 s: long enough
   for the ratio to rise above the noise, and past the depths (about 3200
   to 6400) where OCaml's scan of a deep stack at each minor collection
   still bends the nesting's curve. *)

let ratio_bound = 3.0
let rounds = 5

let chain links =
  let link = ".map(function (x) { let y = x * 2; let z = [y, y + 1, `${y}`]; return z.length + y; })" in
  "let a = [1, 2, 3];\nlet b = a" ^ String.concat "" (List.init links (fun _ -> link)) ^ ";\nconsole.log(b.length);\n"

let nested depth =
  let opening = List.init depth (fun i -> Printf.sprintf "function f%d(x) { let y = x + %d; " i i) in
  (* f(k)'s body ends calling f(k + 1), innermost first. *)
  let closing = List.init (depth - 1) (fun i -> Printf.sprintf "return f%d(y); }\n" (depth - 1 - i)) in
  String.concat "" opening ^ "return y; }\n" ^ String.concat "" closing ^ "console.log(f0(1));\n"

(* The least CPU time, in seconds, of [rounds] Compile runs on [text]'s tree. *)
let compile_seconds text =
  let tree =
    match Front_end.resolved_program text Ast.Core with
    | Ok resolved -> resolved.tree
    | Error (fault : Lexer.fault) -> failwith ("the parser refused a growth program: " ^ fault.why)
  in
  let once () =
    Gc.full_major ();
    let started = Sys.time () in
    (match Compile.program tree with
     | Ok _ -> ()
     | Error (Compile.Unsupported why) -> failwith ("the compiler refused a growth program: " ^ why));
    Sys.time () -. started
  in
  (* A run past a second already shows the growth: the rest are skipped,
     so a regression fails in seconds, not minutes. *)
  let least = ref (once ()) in
  for _ = 2 to rounds do
    if !least <= 1.0 then least := Float.min !least (once ())
  done;
  !least

let failures = ref 0

let held what (make : int -> string) n =
  let small = compile_seconds (make n) in
  let large = compile_seconds (make (2 * n)) in
  let ratio = large /. small in
  let fits = ratio <= ratio_bound in
  if not fits then incr failures;
  Printf.printf "%s %s: %d took %.1f ms, %d took %.1f ms, ratio %.2f (bound %.1f)\n" (if fits then "ok  " else "FAIL") what n (small *. 1000.0)
    (2 * n) (large *. 1000.0) ratio ratio_bound

let () =
  held "a chain of .map(function ...) links" chain 3200;
  held "functions nested deep" nested 6400;
  if !failures > 0 then exit 1
