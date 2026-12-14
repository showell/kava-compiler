(* The front end on big flat inputs a generated program can reach: each
   must come through the parser and the resolver (Front_end), and a chain
   through the tree printer (Ast_lines) too, never as a Stack_overflow or a
   SIGSEGV. The sizes are the stack audit's first failing ones. *)

let failures = ref 0
let checks = ref 0

let check name ok =
  incr checks;
  if not ok then begin
    incr failures;
    Printf.printf "FAIL %s\n" name
  end

(* [count] copies of [piece i], i from 1, joined by [between]. *)
let repeated count ~between piece =
  let text = Buffer.create (count * 16) in
  for i = 1 to count do
    if i > 1 then Buffer.add_string text between;
    Buffer.add_string text (piece i)
  done;
  Buffer.contents text

(* How many nodes stand on [tree]'s left spine above its foot: a binary
   chain's operators, a member or call chain's links. *)
let spine_length (tree : Ast.expression) =
  let rec down (tree : Ast.expression) links =
    match tree with
    | Binary (_, left, _, _, _) -> down left (links + 1)
    | Member (receiver, _, _, _) | Call (receiver, _, _, _) -> down receiver (links + 1)
    | _ -> links
  in
  down tree 0

(* The value of [program]'s only statement, a declaration, or none. *)
let declared_value program : Ast.expression option =
  match program with Ok [ Ast.Declare (_, [ { init; _ } ]) ] -> init | _ -> None

(* Whether the tree printer prints [program]'s tree, not a fault: its
   lines after the header start with a node's. *)
let is_printed program : bool =
  let lines = Ast_lines.resolved_lines program in
  let start = Ast_lines.header ^ "\nn\t0\t" in
  String.length lines > String.length start && String.sub lines 0 (String.length start) = start

(* The program's top-level statements, or its fault's text. *)
let resolved text : (Ast.statement list, string) result =
  match Front_end.resolved_program text Ast.Core with
  | Ok resolved -> Ok resolved.tree.statements
  | Error (fault : Lexer.fault) -> Error fault.why

let () =
  let lines = 400_000 in
  let program = repeated lines ~between:"\n" (fun _ -> "x = 1;") in
  check "400,000 lines resolve, one statement each" (match resolved program with Ok statements -> List.length statements = lines | Error _ -> false);
  let items = 300_000 in
  let program = "let a = [" ^ repeated items ~between:"," (fun _ -> "0") ^ "];" in
  check "a 300,000-item array literal resolves, every item kept"
    (match resolved program with
     | Ok [ Ast.Declare (_, [ { init = Some (Ast.Array_lit (elements, _)); _ } ]) ] -> List.length elements = items
     | _ -> false);
  let operators = 200_000 in
  let program = "let s = 1" ^ repeated operators ~between:"" (fun _ -> "+1") ^ ";" in
  check "a chain of 200,000 `+`s resolves, every operator kept"
    (match declared_value (resolved program) with Some value -> spine_length value = operators | None -> false);
  check "the tree printer prints the chain of 200,000 `+`s" (is_printed program);
  let links = 100_000 in
  let program = "let a = [1];\nlet b = a" ^ repeated links ~between:"" (fun _ -> ".map(f)") ^ ";" in
  check "a chain of 100,000 `.map(...)` links resolves, a member and a call each"
    (match resolved program with
     | Ok [ _; Ast.Declare (_, [ { init = Some value; _ } ]) ] -> spine_length value = 2 * links
     | _ -> false);
  Printf.printf "%d of %d checks passed\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
