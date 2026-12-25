let chain links =
  let link = ".map(function (x) { let y = x * 2; let z = [y, y + 1, `${y}`]; return z.length + y; })" in
  "let a = [1, 2, 3];\nlet b = a" ^ String.concat "" (List.init links (fun _ -> link)) ^ ";\nprint_line(`${b.length}`);\n"

let nested depth =
  let opening = List.init depth (fun i -> Printf.sprintf "function f%d(x) { let y = x + %d; " i i) in
  let closing = List.init (depth - 1) (fun i -> Printf.sprintf "return f%d(y); }\n" (depth - 1 - i)) in
  String.concat "" opening ^ "return y; }\n" ^ String.concat "" closing ^ "print_line(`${f0(1)}`);\n"

let resolved_tree text =
  match Front_end.resolved_program text Ast.Core with
  | Ok resolved -> Ast.block_without_expects resolved.tree
  | Error (fault : Lexer.fault) -> failwith ("the parser refused a growth program: " ^ fault.why)

let failures = ref 0

let repeated piece n = String.concat "" (List.init n (fun _ -> piece))

let nested_ifs depth = "let x = 1;\n" ^ repeated "if (x) { " depth ^ "x = x + 1;" ^ repeated " }" depth ^ "\nprint_line(`${x}`);\n"

let ternary_chain length = "let x = 1;\nlet y = " ^ repeated "x ? 1 : " length ^ "0;\nprint_line(`${y}`);\n"

let nested_calls depth = "function f(a) { return a + 1; }\nconsole.log(" ^ repeated "f(" depth ^ "1" ^ repeated ")" depth ^ ");\n"

let compile_words tree =
  let before = Gc.minor_words () in
  (match Compile.program tree with
   | Ok _ -> ()
   | Error (Compile.Unsupported why) -> failwith ("the compiler refused a growth program: " ^ why));
  Gc.minor_words () -. before

let words_ratio_bound = 5.0

let held_words what (make : int -> string) n =
  let small = compile_words (resolved_tree (make n)) in
  let large = compile_words (resolved_tree (make (4 * n))) in
  let ratio = large /. small in
  let fits = ratio <= words_ratio_bound in
  if not fits then incr failures;
  Printf.printf "%s %s, %d against %d: words ratio %.2f (bound %.1f)\n" (if fits then "ok  " else "FAIL") what n (4 * n) ratio words_ratio_bound

let () =
  held_words "a chain of .map(function ...) links" chain 1600;
  held_words "functions nested deep" nested 240;
  held_words "ifs nested deep" nested_ifs 120;
  held_words "a ternary chain" ternary_chain 240;
  held_words "calls nested deep" nested_calls 240;
  if !failures > 0 then exit 1
