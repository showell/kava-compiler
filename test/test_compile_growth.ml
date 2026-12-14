(* A tripwire for Compile (vm/compile.ml) time that grows faster than the
   program, in the two shapes that once did: a chain of `.map(function ...)`
   links (each call once stored its callee's whole spine as text) and
   functions nested N deep (Rlist.drop_last once copied the functions and
   scopes stacks at every pop). Compile alone is timed: the front end runs
   once per program, outside the clock, and nothing is printed.

   Each round times the N program and then the 4N program, back to back,
   each after a full collection, in this process's CPU time (Sys.time),
   and takes their ratio; the test fails when the median of [rounds] ratios
   passes [ratio_bound]. Linear work gives about 4 and quadratic about 16,
   so a bound of 8 sits between them; timing the pair inside one round
   means a burst of load slows both sides of a ratio, not one whole side.
   N is 1600 for the chain and 240 for the nesting: the parser refuses a
   program nested past Parser_basics.nesting_limit (1000), so the nesting's
   4N program is 960 deep, where its ratio is about 5.2 (it was 3200,
   whose ratio OCaml's scan of a deep stack at each minor collection bent
   less, before the limit). A run past a second ends the rounds early, so a regression fails
   in about a minute at worst, never hangs. *)

let ratio_bound = 8.0
let rounds = 5

let chain links =
  let link = ".map(function (x) { let y = x * 2; let z = [y, y + 1, `${y}`]; return z.length + y; })" in
  "let a = [1, 2, 3];\nlet b = a" ^ String.concat "" (List.init links (fun _ -> link)) ^ ";\nconsole.log(b.length);\n"

let nested depth =
  let opening = List.init depth (fun i -> Printf.sprintf "function f%d(x) { let y = x + %d; " i i) in
  (* f(k)'s body ends calling f(k + 1), innermost first. *)
  let closing = List.init (depth - 1) (fun i -> Printf.sprintf "return f%d(y); }\n" (depth - 1 - i)) in
  String.concat "" opening ^ "return y; }\n" ^ String.concat "" closing ^ "console.log(f0(1));\n"

(* The CPU time, in seconds, of one Compile run on [tree]. *)
let compile_seconds tree =
  Gc.full_major ();
  let started = Sys.time () in
  (match Compile.program tree with
   | Ok _ -> ()
   | Error (Compile.Unsupported why) -> failwith ("the compiler refused a growth program: " ^ why));
  Sys.time () -. started

let resolved_tree text =
  match Front_end.resolved_program text Ast.Core with
  | Ok resolved -> resolved.tree
  | Error (fault : Lexer.fault) -> failwith ("the parser refused a growth program: " ^ fault.why)

let median values =
  let sorted = List.sort Float.compare values in
  List.nth sorted (List.length sorted / 2)

let failures = ref 0

let held what (make : int -> string) n =
  let small = resolved_tree (make n) in
  let large = resolved_tree (make (4 * n)) in
  let rec round so_far left =
    if left = 0 then so_far
    else
      let small_seconds = compile_seconds small in
      let large_seconds = compile_seconds large in
      let so_far = (large_seconds /. small_seconds) :: so_far in
      if large_seconds > 1.0 then so_far else round so_far (left - 1)
  in
  let ratios = List.rev (round [] rounds) in
  let ratio = median ratios in
  let fits = ratio <= ratio_bound in
  if not fits then incr failures;
  Printf.printf "%s %s, %d against %d: median ratio %.2f of [%s] (bound %.1f)\n" (if fits then "ok  " else "FAIL") what n (4 * n) ratio
    (String.concat "; " (List.map (Printf.sprintf "%.2f") ratios))
    ratio_bound

let () =
  held "a chain of .map(function ...) links" chain 1600;
  held "functions nested deep" nested 240;
  if !failures > 0 then exit 1
