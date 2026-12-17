(* A read kava program to a static x86-64 executable (the x86 design's
   X1): the one entry, and the one allow-list of what is compiled, every
   other form refused by name ("not compiled yet"). X1's slice: a program
   whose every statement is console.log of string literals. The lines it
   prints are one read-only text beside the code; `_start` writes it
   whole (Runtime.write_all) and exits 0. *)

open Ast

type refusal = { what : string; position : Lexer.source_position option }

type outcome = Compiled of string | Kava_refused of string | Lowering_refused of refusal

let supported = "X1 compiles console.log of string literals"

(* A refusal's text, as the wasm lowering's (Lower_refusals.text) reads. *)
let refusal_text r =
  let place = match r.position with Some p -> Printf.sprintf " (line %d, column %d)" p.line p.column | None -> "" in
  Printf.sprintf "not compiled yet: %s; %s%s" r.what supported place

exception Refused of refusal

let refuse what position = raise (Refused { what; position })

(* Where an expression starts, when its node keeps a place: a refusal's
   place. *)
let rec expression_place (e : expression) : Lexer.source_position option =
  match e with
  | Name (_, _, position) | Array_lit (_, position) | Destructure (_, _, position) | New (_, _, position) | Instance_of (_, _, _, position) -> Some position
  | Unary { position; _ } | Binary { position; _ } | Assign { position; _ } | Update { position; _ } | Member { position; _ } | Index { position; _ }
  | Call { position; _ } | Optional_member { position; _ } | Optional_index { position; _ } | Optional_call { position; _ } ->
      Some position
  | Template (_, _, position :: _) -> Some position
  | Logical (_, left, _) -> expression_place left
  | Conditional (test, _, _) -> expression_place test
  | Chain inner | Instance (_, inner) -> expression_place inner
  | Number _ | Text _ | Template (_, _, []) | Boolean _ | Null | Undefined | Object_lit _ | Function _ -> None

(* A statement's form, as a refusal names it, and its place where one is
   kept. *)
let statement_form (s : statement) : string * Lexer.source_position option =
  match s with
  | Expression e -> ("an expression statement other than console.log", expression_place e)
  | Declare (Self_name, _) -> ("a function's own name", None)
  | Declare ((Let | Const), declarators) ->
      ("a `let` or `const` declaration", match declarators with (d : declarator) :: _ -> Some d.position | [] -> None)
  | Function_declaration { definition; _ } -> ("a function declaration", Some definition.position)
  | If (test, _, _) -> ("an `if`", expression_place test)
  | While { test; _ } -> ("a `while` or `do` loop", expression_place test)
  | For { test; _ } -> ("a `for` loop", Option.bind test expression_place)
  | For_of { position; _ } -> ("a `for-of` loop", Some position)
  | Block_statement _ -> ("a block", None)
  | Return e -> ("a `return`", expression_place e)
  | Throw (_, position) -> ("a `throw`", Some position)
  | Try _ -> ("a `try`", None)
  | Switch { discriminant; _ } -> ("a `switch`", expression_place discriminant)
  | Break _ -> ("a `break`", None)
  | Continue _ -> ("a `continue`", None)
  | Labelled _ -> ("a labelled statement", None)
  | Empty -> ("an empty statement", None)

(* The line console.log prints for [arguments], each a string literal:
   the texts joined by one space, then a line break. *)
let printed_line arguments position =
  let texts =
    List.rev
      (List.fold_left
         (fun texts (argument : element) ->
           match argument with
           | Single (Text s) -> s :: texts
           | Single e -> refuse "console.log of anything but string literals" (match expression_place e with Some p -> Some p | None -> Some position)
           | Spread (_, p) -> refuse "console.log of a spread argument" (Some p))
         [] arguments)
  in
  String.concat " " texts ^ "\n"

let printed_text (statements : statement list) =
  let b = Buffer.create 256 in
  List.iter
    (fun (s : statement) ->
      match s with
      | Expression (Call { callee = Member { receiver = Name ("console", Global _, _); key = "log"; _ }; arguments; position; _ }) ->
          Buffer.add_string b (printed_line arguments position)
      | Expression (Call { position; _ }) -> refuse "a call other than console.log" (Some position)
      | _ ->
          let form, place = statement_form s in
          refuse form place)
    statements;
  Buffer.contents b

(* The executable printing [text] and exiting 0. *)
let executable text =
  let open X86_instr in
  let start =
    Assembly.
      [
        Function "_start";
        Instruction (Lea (Register.Rsi, Rip_label "rt.printed"));
        Instruction (Movabs (Register.Rdx, Int64.of_int (String.length text)));
        Instruction (Call "rt.write_all");
      ]
  in
  let program = Long_lists.concat_map Fun.id [ start; Runtime.exited 0l; Runtime.write_all; Assembly.[ Align 8; Label "rt.printed"; Data text ] ] in
  Elf.executable (Elf.assembled program)

let compiled ~file text : outcome =
  match Kava_program.read ~file text with
  | Error (refusal : Refusal.t) -> Kava_refused (Printf.sprintf "%s (line %d, column %d)" refusal.why refusal.position.line refusal.position.column)
  | Ok read -> (
      match printed_text read.compilers_tree.statements with
      | text -> Compiled (executable text)
      | exception Refused refusal -> Lowering_refused refusal)
