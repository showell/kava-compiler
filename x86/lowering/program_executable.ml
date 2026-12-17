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

(* The line console.log prints for [arguments], each a string literal:
   the texts joined by one space, then a line break. *)
let printed_line arguments position =
  let texts =
    List.rev
      (List.fold_left
         (fun texts (argument : element) ->
           match argument with
           | Single (Text s) -> s :: texts
           | Single _ | Spread _ -> refuse "console.log of anything but string literals" (Some position))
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
      | _ -> refuse "a statement other than console.log of string literals" None)
    statements;
  Buffer.contents b

(* The executable printing [text] and exiting 0. *)
let executable text =
  let open X86_instr in
  let start =
    Assembly.
      [
        Function "_start";
        Instruction (Lea (Register.Rsi, Rip_label "printed"));
        Instruction (Movabs (Register.Rdx, Int64.of_int (String.length text)));
        Instruction (Call "write_all");
      ]
  in
  let program = Long_lists.concat_map Fun.id [ start; Runtime.exited 0l; Runtime.write_all; Assembly.[ Align 8; Label "printed"; Data text ] ] in
  Elf.executable (Assembly.assembled program)

let compiled ~file text : outcome =
  match Kava_program.read ~file text with
  | Error (refusal : Refusal.t) -> Kava_refused (Printf.sprintf "%s (line %d, column %d)" refusal.why refusal.position.line refusal.position.column)
  | Ok read -> (
      match printed_text read.compilers_tree.statements with
      | text -> Compiled (executable text)
      | exception Refused refusal -> Lowering_refused refusal)
