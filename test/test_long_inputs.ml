(* The front end on big flat inputs a generated program can reach: each
   must come through the parser and the resolver (Front_end), never as a
   Stack_overflow or a SIGSEGV. The sizes are the stack audit's first
   failing ones. *)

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

(* The program's top-level statements, or its fault's text. *)
let resolved text : (Ast.statement list, string) result =
  match Front_end.resolved_program text Ast.Core with
  | Ok resolved -> Ok resolved.tree.statements
  | Error (fault : Lexer.fault) -> Error fault.why

let () =
  let lines = 400_000 in
  let program = repeated lines ~between:"\n" (fun i -> Printf.sprintf "let x%d = 1;" i) in
  check "400,000 lines resolve, one statement each" (match resolved program with Ok statements -> List.length statements = lines | Error _ -> false);
  let items = 300_000 in
  let program = "let a = [" ^ repeated items ~between:"," (fun _ -> "0") ^ "];" in
  check "a 300,000-item array literal resolves, every item kept"
    (match resolved program with
     | Ok [ Ast.Declare (_, [ { init = Some (Ast.Array_lit (elements, _)); _ } ]) ] -> List.length elements = items
     | _ -> false);
  Printf.printf "%d of %d checks passed\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
