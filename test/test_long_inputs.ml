open Middle

let failures = ref 0
let checks = ref 0

let check name ok =
  incr checks;
  if not ok then begin
    incr failures;
    Printf.printf "FAIL %s\n" name
  end

let same_text name actual expected =
  incr checks;
  if actual <> expected then begin
    incr failures;
    Printf.printf "FAIL %s\n  got:      %S\n  expected: %S\n" name actual expected
  end

let stack_mark_kb () =
  let status = In_channel.with_open_bin "/proc/self/status" In_channel.input_all in
  match List.find_opt (fun line -> String.starts_with ~prefix:"VmStk:" line) (String.split_on_char '\n' status) with
  | Some line -> Scanf.sscanf line "VmStk: %d kB" Fun.id
  | None -> failwith "test_long_inputs: /proc/self/status has no VmStk line, so the stack can't be held"

let stack_growth_bound = 0

let is_full = Array.length Sys.argv > 1 && Sys.argv.(1) = "full"

let size_of audit_size = if is_full then audit_size else 40_000

let start_mark = stack_mark_kb ()

let stack_held_after name =
  let grown = stack_mark_kb () - start_mark in
  check (Printf.sprintf "the stack grew %d kB by the end of: %s (bound %d kB)" grown name stack_growth_bound) (grown <= stack_growth_bound)

let held name ok =
  check name ok;
  stack_held_after name

let held_text name actual expected =
  same_text name actual expected;
  stack_held_after name

let repeated count ~between piece =
  let text = Buffer.create (count * 16) in
  for i = 1 to count do
    if i > 1 then Buffer.add_string text between;
    Buffer.add_string text (piece i)
  done;
  Buffer.contents text

let linked ~start ~link ~finish links = start ^ repeated links ~between:"" (fun _ -> link) ^ finish

let spine_length (tree : Ast.expression) =
  let rec down (tree : Ast.expression) links =
    match tree with
    | Binary { left; _ } -> down left (links + 1)
    | Member { receiver; _ } | Call { callee = receiver; _ } -> down receiver (links + 1)
    | _ -> links
  in
  down tree 0

let declared_value program : Ast.expression option =
  match program with Ok [ Ast.Declare (_, [ { init; _ } ]) ] -> init | _ -> None

let is_printed program : bool =
  let lines = Ast_lines.resolved_lines program in
  let start = Ast_lines.header ^ "\nn\t0\t" in
  String.length lines > String.length start && String.sub lines 0 (String.length start) = start

let resolved text : (Ast.statement list, string) result =
  match Front_end.resolved_program text Ast.Core with
  | Ok resolved -> Ok resolved.tree.statements
  | Error (fault : Lexer.fault) -> Error fault.why

let place (p : Lexer.source_position) = Printf.sprintf "%d:%d" p.line p.column

let ownership_outcome text =
  match Kava_reader.read ~file:"t.kava" text with
  | Error refusal -> "reader: " ^ refusal.why
  | Ok reader -> (
    let refused (refusal : Refusal.t) = Printf.sprintf "%s %s %s" (Refusal.step_word refusal.rule) (place refusal.position) refusal.why in
    match Ownership.parse_blanked reader Expects_as_code with
    | Error refusal -> refused refusal
    | Ok tree -> (
      match Expects_read_only.expects_read_only reader tree.tree with
      | Error refusal -> refused refusal
      | Ok () -> (
        match Ownership.found reader tree ~uses:(Global_uses.of_program tree.tree) with
        | Error refusal -> refused refusal
        | Ok found ->
          let places items = String.concat "," (List.map place items) in
          Printf.sprintf "moves [%s] appends [%s] takes [%s]" (places found.moves)
            (String.concat "," (List.map (fun (a : Ownership_facts.append) -> place a.name ^ "+" ^ place a.operator) found.appends))
            (String.concat "," (List.map (fun (t : Ownership_facts.take) -> place t.dot ^ "/" ^ place t.call) found.takes)))))

let found_of_outcome text =
  match Kava_program.owned ~file:"t.kava" text with
  | Ok _ -> "found"
  | Error refusal -> Printf.sprintf "%s %s %s" (Refusal.step_word refusal.rule) (place refusal.position) refusal.why

let spans_outcome text =
  match (Parser.unresolved_program text, Lexer.tokens text) with
  | Ok tree, Ok tokens -> (match Tree_invariants.check_spans tokens tree with _ -> "holds" | exception Tree_invariants.Broken why -> why)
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
     | Ok [ Ast.Declare (_, [ { init = Some (Ast.Array_lit (elements, _)); _ } ]) ] -> List.length elements = items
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
     | Ok [ _; Ast.Declare (_, [ { init = Some value; _ } ]) ] -> spine_length value = 2 * links
     | _ -> false)

let () =
  let count = size_of 60_000 in
  let text = repeated count ~between:"" (fun n -> Printf.sprintf "let a%d: i32 = %d;\n" n n) in
  let name = Printf.sprintf "a program of %d typed declarations, %d tokens, is read whole" count ((7 * count) + 1) in
  match Kava_reader.read ~file:"long.kava" text with
  | Ok facts ->
    held name (Tokens.count facts.tokens = (7 * count) + 1 && List.length facts.typed_names = count && List.length facts.checked_edits = 2 * count)
  | Error refusal -> check (name ^ ", not refused: " ^ refusal.why) false
  | exception Kava_reader.Crashed why -> check (name ^ ", not crashed: " ^ why) false

let () =
  let terms = size_of 200_000 in
  let chain first link = linked ~start:("own const o = { k: 1 };\nlet a = 1;\nlet x = " ^ first) ~link ~finish:";\nconsole.log(x);\n" (terms - 1) in
  held_text (Printf.sprintf "a %d-term sum walks whole" terms) (ownership_outcome (chain "a" " + a")) nothing_found;
  held_text (Printf.sprintf "a %d-link member chain of an owned record walks whole, to the refusal at its root" terms) (ownership_outcome (chain "o" ".k"))
    "found 3:9 `o.k` is lent by `o`, and this use would keep it: use it in place, or hand `o` over whole";
  let links = size_of 100_000 in
  held_text (Printf.sprintf "a %d-link `.map(f)` chain walks whole" links)
    (ownership_outcome (linked ~start:"function f(x) { return x; }\nlet a = [1];\nlet b = a" ~link:".map(f)" ~finish:";\nconsole.log(b);\n" links))
    nothing_found;
  held_text (Printf.sprintf "a %d-link optional chain walks whole" links)
    (ownership_outcome (linked ~start:"let a = [1];\nlet b = a" ~link:"?.at(0)" ~finish:";\nconsole.log(b);\n" links))
    nothing_found;
  held_text (Printf.sprintf "a %d-link chain of changes of an `inout` parameter walks whole" links)
    (ownership_outcome (linked ~start:"function f(inout q) {\n  q" ~link:".sort()" ~finish:";\n}\nlet q = [1];\nf(inout q);\n" links))
    nothing_found;
  held_text (Printf.sprintf "near miss: a change at the end of a %d-link chain of a `lent` parameter is refused at its root" links)
    (ownership_outcome (linked ~start:"function f(lent q) {\n  q" ~link:".toReversed()" ~finish:".sort();\n}\nlet q = [[1]];\nf(lent q);\n" links))
    "found 2:3 `q` is lent, and `sort` would change it: lend it for change instead (`inout q`)";
  held_text (Printf.sprintf "an `inout` call's other argument, a %d-term sum, is read whole" links)
    (ownership_outcome
       (linked ~start:"function g(inout a, b) { return b; }\nlet s = [1];\nlet t = 0;\ng(inout s, t" ~link:" + t" ~finish:");\nconsole.log(s);\n" links))
    nothing_found;
  let refused = ownership_outcome (linked ~start:"function g(inout a) { a.push(1); }\nlet t = [0];\ng(t" ~link:".at(0)" ~finish:");\nconsole.log(t);\n" links) in
  let says = "found 3:3 `g` lends its parameter `a` for change, and `inout` lends only a variable: copy `t.at(0).at(0)" in
  held (Printf.sprintf "a %d-link argument that can't be lent for change is spelled whole in its refusal" links)
    (String.length refused > 6 * links && String.sub refused 0 (String.length says) = says)

let () =
  let terms = size_of 100_000 in
  let sum = linked ~start:"let a = 1;\nlet x = a" ~link:" + a" ~finish:" + Math.pow(a, 2);\nconsole.log(x);\n" terms in
  held (Printf.sprintf "a `Math.pow` at the end of a %d-term sum is refused" terms) (String.starts_with ~prefix:"math 2:" (found_of_outcome sum));
  let links = size_of 100_000 in
  let chain = "let a0 = [];\n" ^ repeated links ~between:"" (fun i -> Printf.sprintf "let a%d = a%d;\n" i (i - 1)) ^ Printf.sprintf "a%d.push = 1;\n" links in
  held_text (Printf.sprintf "a builtin written over at the end of a %d-variable chain is refused" links) (found_of_outcome chain)
    (Printf.sprintf "builtins %d:1 builtins: this writes over an array's `push`, and kava's builtins are fixed: name your own function instead" (links + 2))

let ruled_outcome text =
  match Kava_program.ruled ~file:"t.kava" text with
  | Error refusal -> Printf.sprintf "%s %s %s" (Refusal.step_word refusal.rule) (place refusal.position) refusal.why
  | Ok ruled -> (
    match Kava_program.arity_reported ruled with
    | Error refusal -> Printf.sprintf "%s %s %s" (Refusal.step_word refusal.rule) (place refusal.position) refusal.why
    | Ok () -> "read")

let () =
  let links = size_of 100_000 in
  let chain = repeated links ~between:"" (fun i -> if i < links then Printf.sprintf "function f%d() { return f%d(); }\n" i (i + 1) else Printf.sprintf "function f%d() { return K; }\n" i) in
  held_text (Printf.sprintf "a top-level call reaching a later `const` through a %d-function chain is refused" links)
    (ruled_outcome (chain ^ "console.log(f1());\nconst K = 1;\n"))
    (Printf.sprintf "early-calls %d:13 `f1` reads `K`, which is declared at line %d; JavaScript throws if it's read before then: move the declaration above this call"
       (links + 1) (links + 2));
  held_text (Printf.sprintf "near miss: the `const` above the call, through the %d-function chain" links)
    (ruled_outcome (chain ^ "const K = 1;\nconsole.log(f1());\n")) "read";
  let calls = size_of 100_000 in
  held_text (Printf.sprintf "%d top-level calls of `Math.floor`, the last with no argument, are held to their arity" calls)
    (ruled_outcome (repeated calls ~between:"" (fun _ -> "console.log(Math.floor(1));\n") ^ "console.log(Math.floor());\n"))
    (Printf.sprintf "arity %d:23 arity: `Math.floor` takes exactly 1 argument, and is given 0: pass exactly those" (calls + 1))

let typed_outcome text =
  match Kava_program.typed ~file:"t.kava" text with
  | Error refusal -> Printf.sprintf "%s %s %s" (Refusal.step_word refusal.rule) (place refusal.position) refusal.why
  | Ok _ -> "typed"

let () =
  let terms = size_of 100_000 in
  held_text (Printf.sprintf "a %d-term typed sum is typed whole" terms)
    (typed_outcome (linked ~start:"const a: i32 = 1;\nconst x: i32 = a" ~link:" + a" ~finish:";\nconsole.log(x);\n" terms)) "typed";
  held_text (Printf.sprintf "a %d-term sum of integer literals is settled whole" terms)
    (typed_outcome (linked ~start:"const x: i64 = 1" ~link:" + 1" ~finish:";\nconsole.log(x);\n" terms)) "typed";
  let links = size_of 100_000 in
  held_text (Printf.sprintf "a %d-link `.slice(0, 1)` chain of a typed array is typed whole" links)
    (typed_outcome (linked ~start:"const a: i32[] = [1];\nconst b: i32[] = a" ~link:".slice(0, 1)" ~finish:";\nconsole.log(b);\n" links)) "typed";
  let items = size_of 100_000 in
  held_text (Printf.sprintf "a %d-item typed array literal is typed whole" items)
    (typed_outcome ("const a: i32[] = [" ^ repeated items ~between:", " (fun _ -> "1") ^ "];\nconsole.log(a);\n")) "typed";
  held_text (Printf.sprintf "a %d-long `&&` chain in a typed program is typed whole" terms)
    (typed_outcome (linked ~start:"const t: boolean = true;\nconst b: boolean = t" ~link:" && t" ~finish:";\nconsole.log(b);\n" terms)) "typed";
  let lines = size_of 60_000 in
  held_text (Printf.sprintf "%d typed declarations are typed whole" lines)
    (typed_outcome (repeated lines ~between:"" (fun n -> Printf.sprintf "let a%d: i32 = %d;\n" n n))) "typed"

let () =
  let n = size_of 100_000 in
  held_text (Printf.sprintf "a %d-long `&&` chain of literals inside a Binary holds" n)
    (spans_outcome ("x = 0 + (" ^ repeated n ~between:" && " (fun _ -> "1") ^ ");\n")) "holds";
  held_text (Printf.sprintf "a %d-long left-deep `+` chain holds" n) (spans_outcome ("x = " ^ repeated n ~between:" + " (fun _ -> "1") ^ ";\n")) "holds"

let () =
  Printf.printf "%d of %d checks passed\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
