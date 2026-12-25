open Harness

open Middle
open Middle_pins

let stack_mark_kb () =
  let status = In_channel.with_open_bin "/proc/self/status" In_channel.input_all in
  match List.find_opt (fun line -> String.starts_with ~prefix:"VmStk:" line) (String.split_on_char '\n' status) with
  | Some line -> Scanf.sscanf line "VmStk: %d kB" Fun.id
  | None -> failwith "test_long_inputs: /proc/self/status has no VmStk line, so the stack can't be held"

let stack_growth_bound = 0

let is_full = Array.length Sys.argv > 1 && Sys.argv.(1) = "full"

let size_of audit_size = if is_full then audit_size else 10_000

let start_mark = stack_mark_kb ()

let stack_held_after name =
  let grown = stack_mark_kb () - start_mark in
  check (Printf.sprintf "the stack grew %d kB by the end of: %s (bound %d kB)" grown name stack_growth_bound) (grown <= stack_growth_bound)

let held name ok =
  check name ok;
  stack_held_after name

let held_text name actual expected =
  same name actual expected;
  stack_held_after name

let repeated count ~between piece =
  let text = Buffer.create (count * 16) in
  for i = 1 to count do
    if i > 1 then Buffer.add_string text between;
    Buffer.add_string text (piece i)
  done;
  Buffer.contents text

let linked ~start ~link ~finish links = start ^ repeated links ~between:"" (fun _ -> link) ^ finish

let spine_length (tree : Ast.js_expression) =
  let rec down (tree : Ast.js_expression) links =
    match tree with
    | Binary { left; _ } -> down left (links + 1)
    | Member { receiver; _ } | Call { callee = receiver; _ } -> down receiver (links + 1)
    | _ -> links
  in
  down tree 0

let declared_value program : Ast.js_expression option =
  match program with Ok [ Ast.Declare (_, [ { init; _ } ]) ] -> Option.map Ast.value_expression init | _ -> None

let is_printed program : bool =
  let lines = Ast_lines.resolved_lines program in
  let start = Ast_lines.header ^ "\nn\t0\t" in
  String.length lines > String.length start && String.sub lines 0 (String.length start) = start

let resolved text : (Ast.js_statement list, string) result =
  match Front_end.resolved_program text Ast.Core with
  | Ok resolved -> Ok (Ast.program_statements resolved.tree)
  | Error (fault : Lexer.fault) -> Error fault.why

let spans_outcome text =
  match (Parser.unresolved_program text, Lexer.tokens text) with
  | Ok tree, Ok tokens -> (match Tree_invariants.check_spans tokens (Ast.as_block tree) with _ -> "holds" | exception Tree_invariants.Broken why -> why)
  | _ -> "no parse"

let nothing_found = "moves [] appends [] takes []"

let () =
  let lines = size_of 400_000 in
  let program = repeated lines ~between:"\n" (fun _ -> "x = 1;") in
  held (Printf.sprintf "%d lines resolve, one statement each" lines)
    (match resolved program with Ok statements -> List.length statements = lines | Error _ -> false);
  let items = size_of 300_000 in
  let program = "let a = [" ^ repeated items ~between:"," (fun _ -> "0") ^ "];" in
  held (Printf.sprintf "a %d-item array literal resolves, every item kept" items)
    (match resolved program with
     | Ok [ Ast.Declare (_, [ { init = Some Plain_value (Ast.Array_lit (elements, _)); _ } ]) ] -> List.length elements = items
     | _ -> false);
  let operators = size_of 200_000 in
  let program = "let s = 1" ^ repeated operators ~between:"" (fun _ -> "+1") ^ ";" in
  held (Printf.sprintf "a chain of %d `+`s resolves, every operator kept" operators)
    (match declared_value (resolved program) with Some value -> spine_length value = operators | None -> false);
  held (Printf.sprintf "the tree printer prints the chain of %d `+`s" operators) (is_printed program);
  let links = size_of 100_000 in
  let program = "let a = [1];\nlet b = a" ^ repeated links ~between:"" (fun _ -> ".map(f)") ^ ";" in
  held (Printf.sprintf "a chain of %d `.map(...)` links resolves, a member and a call each" links)
    (match resolved program with
     | Ok [ _; Ast.Declare (_, [ { init = Some (Plain_value (value) | Handed_value (value)); _ } ]) ] -> spine_length value = 2 * links
     | _ -> false)

let () =
  let count = size_of 60_000 in
  let text = repeated count ~between:"" (fun n -> Printf.sprintf "let a%d: i32 = %d;\n" n n) in
  let name = Printf.sprintf "a program of %d typed declarations, %d tokens, is read whole" count ((7 * count) + 1) in
  match Kava_reader.read ~file:"long.kava" text with
  | Ok facts ->
    let typed = match Ownership.parse_blanked facts with Ok tree -> Hashtbl.length (Tree_types.of_program facts tree).names | Error _ -> 0 in
    held name (Tokens.count facts.tokens = (7 * count) + 1 && typed = count && List.length facts.strip_cuts = count)
  | Error refusal -> check (name ^ ", not refused: " ^ refusal.why) false
  | exception Kava_reader.Crashed why -> check (name ^ ", not crashed: " ^ why) false

let () =
  let terms = size_of 200_000 in
  let chain first link = linked ~start:("own const o = { k: 1 };\nlet a = 1;\nlet x = " ^ first) ~link ~finish:";\nprint_line(`${x}`);\n" (terms - 1) in
  held_text (Printf.sprintf "a %d-term sum walks whole" terms) (ownership_outcome (chain "a" " + a")) nothing_found;
  held_text (Printf.sprintf "a %d-link member chain of an owned record walks whole, to the refusal at its root" terms) (ownership_outcome (chain "o" ".k"))
    "found 3:9 `o.k` is lent by `o`, and this use would keep it: use it in place, or hand `o` over whole";
  let links = size_of 100_000 in
  held_text (Printf.sprintf "a %d-link `.map(f)` chain walks whole" links)
    (ownership_outcome (linked ~start:"function f(x) { return x; }\nlet a = [1];\nlet b = a" ~link:".map(f)" ~finish:";\nprint_line(`${b}`);\n" links))
    nothing_found;
  held_text (Printf.sprintf "a %d-link optional chain walks whole" links)
    (ownership_outcome (linked ~start:"let a = [1];\nlet b = a" ~link:"?.at(0)" ~finish:";\nprint_line(`${b}`);\n" links))
    nothing_found;
  held_text (Printf.sprintf "a %d-link chain of changes of an `inout` parameter walks whole" links)
    (ownership_outcome (linked ~start:"function f(inout q) {\n  q" ~link:".sort()" ~finish:";\n}\nlet q = [1];\nf(inout q);\n" links))
    nothing_found;
  held_text (Printf.sprintf "near miss: a change at the end of a %d-link chain of a `lent` parameter is refused at its root" links)
    (ownership_outcome (linked ~start:"function f(lent q) {\n  q" ~link:".toReversed()" ~finish:".sort();\n}\nlet q = [[1]];\nf(lent q);\n" links))
    "found 2:3 `q` is lent, and `sort` would change it: lend it for change instead (`inout q`)";
  held_text (Printf.sprintf "an `inout` call's other argument, a %d-term sum, is read whole" links)
    (ownership_outcome
       (linked ~start:"function g(inout a, b) { return b; }\nlet s = [1];\nlet t = 0;\ng(inout s, t" ~link:" + t" ~finish:");\nprint_line(`${s}`);\n" links))
    nothing_found;
  let refused = ownership_outcome (linked ~start:"function g(inout a) { a.push(1); }\nlet t = [0];\ng(t" ~link:".at(0)" ~finish:");\nprint_line(`${t}`);\n" links) in
  let says = "found 3:3 `g` lends its parameter `a` for change, and `inout` lends only a variable: copy `t.at(0).at(0)" in
  held (Printf.sprintf "a %d-link argument that can't be lent for change is spelled whole in its refusal" links)
    (String.length refused > 6 * links && String.sub refused 0 (String.length says) = says)

let () =
  let terms = size_of 100_000 in
  let sum = linked ~start:"let a = 1;\nlet x = a" ~link:" + a" ~finish:" + Math.pow(a, 2);\nprint_line(`${x}`);\n" terms in
  held (Printf.sprintf "a `Math.pow` at the end of a %d-term sum is refused" terms) (String.starts_with ~prefix:"builtins 2:" (found_of_outcome sum));
  let links = size_of 100_000 in
  let chain = "let a0 = [];\n" ^ repeated links ~between:"" (fun i -> Printf.sprintf "let a%d = a%d;\n" i (i - 1)) ^ Printf.sprintf "a%d.push = 1;\n" links in
  held_text (Printf.sprintf "a builtin written over at the end of a %d-variable chain is refused" links) (found_of_outcome chain)
    (Printf.sprintf "builtins %d:1 builtins: this writes over an array's `push`, and kava's builtins are fixed: name your own function instead" (links + 2))

let ruled_outcome text =
  match Kava_program.typed ~file:"t.kava" text with
  | Error refusal -> Printf.sprintf "%s %s %s" (Refusal.step_word refusal.rule) (place refusal.position) refusal.why
  | Ok _ -> "read"

let () =
  let links = size_of 100_000 in
  let chain = repeated links ~between:"" (fun i -> if i < links then Printf.sprintf "function f%d() { return f%d(); }\n" i (i + 1) else Printf.sprintf "function f%d() { return K; }\n" i) in
  held_text (Printf.sprintf "a top-level call reaching a later `const` through a %d-function chain is refused" links)
    (ruled_outcome (chain ^ "print_line(`${f1()}`);\nconst K = 1;\n"))
    (Printf.sprintf "early-calls %d:15 `f1` reads `K`, which is declared at line %d; JavaScript throws if it's read before then: move the declaration above this call"
       (links + 1) (links + 2));
  held_text (Printf.sprintf "near miss: the `const` above the call, through the %d-function chain" links)
    (ruled_outcome (chain ^ "const K = 1;\nprint_line(`${f1()}`);\n")) "read";
  let calls = size_of 100_000 in
  held_text (Printf.sprintf "%d top-level calls of `math_floor`, the last with no argument, are held to their arity" calls)
    (ruled_outcome (repeated calls ~between:"" (fun _ -> "print_line(`${math_floor(1)}`);\n") ^ "print_line(`${math_floor()}`);\n"))
    (Printf.sprintf "typing %d:25 arity: `math_floor` takes exactly 1 argument, and is given 0: pass exactly those" (calls + 1))

let typed_outcome text =
  match Kava_program.typed ~file:"t.kava" text with
  | Error refusal -> Printf.sprintf "%s %s %s" (Refusal.step_word refusal.rule) (place refusal.position) refusal.why
  | Ok _ -> "typed"

let () =
  let terms = size_of 100_000 in
  held_text (Printf.sprintf "a %d-term typed sum is typed whole" terms)
    (typed_outcome (linked ~start:"const a: i32 = 1;\nconst x: i32 = a" ~link:" + a" ~finish:";\nprint_line(`${x}`);\n" terms)) "typed";
  held_text (Printf.sprintf "a %d-term sum of integer literals is settled whole" terms)
    (typed_outcome (linked ~start:"const x: i64 = 1" ~link:" + 1" ~finish:";\nprint_line(`${x}`);\n" terms)) "typed";
  let links = size_of 100_000 in
  held_text (Printf.sprintf "a %d-link `.slice(0, 1)` chain of a typed array is typed whole" links)
    (typed_outcome (linked ~start:"const a: i32[] = [1];\nconst b: i32[] = a" ~link:".slice(0, 1)" ~finish:";\nprint_line(`${b.length}`);\n" links)) "typed";
  let items = size_of 100_000 in
  held_text (Printf.sprintf "a %d-item typed array literal is typed whole" items)
    (typed_outcome ("const a: i32[] = [" ^ repeated items ~between:", " (fun _ -> "1") ^ "];\nprint_line(`${a.length}`);\n")) "typed";
  held_text (Printf.sprintf "a %d-long `&&` chain in a typed program is typed whole" terms)
    (typed_outcome (linked ~start:"const t: boolean = true;\nconst b: boolean = t" ~link:" && t" ~finish:";\nprint_line(`${b}`);\n" terms)) "typed";
  let lines = size_of 60_000 in
  held_text (Printf.sprintf "%d typed declarations are typed whole" lines)
    (typed_outcome (repeated lines ~between:"" (fun n -> Printf.sprintf "let a%d: i32 = %d;\n" n n))) "typed"

let () =
  let n = size_of 100_000 in
  held_text (Printf.sprintf "a %d-long `&&` chain of literals inside a Binary holds" n)
    (spans_outcome ("x = 0 + (" ^ repeated n ~between:" && " (fun _ -> "1") ^ ");\n")) "holds";
  held_text (Printf.sprintf "a %d-long left-deep `+` chain holds" n) (spans_outcome ("x = " ^ repeated n ~between:" + " (fun _ -> "1") ^ ";\n")) "holds"

let () =
  finish "LONG INPUTS"
