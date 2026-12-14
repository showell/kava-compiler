(* A tripwire for Compile (vm/compile.ml) work that grows faster than the
   program. Compile alone is measured: the front end runs once per program,
   outside the measure, and nothing is printed.

   A chain of `.map(function ...)` links (each call once stored its
   callee's whole spine as text) is timed.

   Each round times the N program and then the 4N program, back to back,
   each after a full collection, in this process's CPU time (Sys.time),
   and takes their ratio; the test fails when the median of [rounds] ratios
   passes [ratio_bound]. Linear work gives about 4 and quadratic about 16,
   so a bound of 8 sits between them; timing the pair inside one round
   means a burst of load slows both sides of a ratio, not one whole side.
   N is 1600. A run past a second ends the rounds early, so a regression
   fails in about a minute at worst, never hangs.

   Four nesting shapes are held by the words Compile allocates, which are
   the same on every run, each to 960 of the parser's levels at 4N (the
   parser refuses past Parser_basics.nesting_limit, 1000): functions
   nested (Rlist.drop_last once copied the functions and scopes stacks at
   every pop), ifs nested, a ternary chain and calls nested (each once
   copied its ops at every enclosing level, a words ratio near 16; the ops
   rope, vm/emitted_ops.ml, holds them near 4). Their time is not held:
   at these depths the garbage collector's work grows faster than the
   compiler's (each minor collection scans a stack as deep as the nesting,
   and there are more of them at 4N), so the time ratio of nested
   functions sat at 5 to 8 while Compile's own work was linear; with a
   minor heap large enough that no collection runs (OCAMLRUNPARAM=s=8M)
   it is about 4. *)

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

let repeated piece n = String.concat "" (List.init n (fun _ -> piece))

(* Ifs nested N deep (each `if {` is two of the parser's levels). *)
let nested_ifs depth = "let x = 1;\n" ^ repeated "if (x) { " depth ^ "x = x + 1;" ^ repeated " }" depth ^ "\nconsole.log(x);\n"

(* A ternary chain N long, each one the else of the last. *)
let ternary_chain length = "let x = 1;\nlet y = " ^ repeated "x ? 1 : " length ^ "0;\nconsole.log(y);\n"

(* Calls nested N deep, each the argument of the next. *)
let nested_calls depth = "function f(a) { return a + 1; }\nconsole.log(" ^ repeated "f(" depth ^ "1" ^ repeated ")" depth ^ ");\n"

(* The words one Compile run on [tree] allocates: the same on every run, so
   one pair decides. *)
let compile_words tree =
  let before = Gc.minor_words () in
  (match Compile.program tree with
   | Ok _ -> ()
   | Error (Compile.Unsupported why) -> failwith ("the compiler refused a growth program: " ^ why));
  Gc.minor_words () -. before

(* Linear words grow 4 times from N to 4N and quadratic ones 16: the bound
   of 5 is the linear-time tripwires' (scripts/linear_time_tripwires.shale). *)
let words_ratio_bound = 5.0

let held_words what (make : int -> string) n =
  let small = compile_words (resolved_tree (make n)) in
  let large = compile_words (resolved_tree (make (4 * n))) in
  let ratio = large /. small in
  let fits = ratio <= words_ratio_bound in
  if not fits then incr failures;
  Printf.printf "%s %s, %d against %d: words ratio %.2f (bound %.1f)\n" (if fits then "ok  " else "FAIL") what n (4 * n) ratio words_ratio_bound

let () =
  held "a chain of .map(function ...) links" chain 1600;
  held_words "functions nested deep" nested 240;
  held_words "ifs nested deep" nested_ifs 120;
  held_words "a ternary chain" ternary_chain 240;
  held_words "calls nested deep" nested_calls 240;
  if !failures > 0 then exit 1
