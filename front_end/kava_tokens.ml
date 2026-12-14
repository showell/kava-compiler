(* Written by hand for kava/roc/KavaTokens.roc at roc-js-interpreter
   0439308d, as docs/MIDDLE.md's call per unit says (glue to the hand
   lexer): never transpiled, and context to every run as a cut-over module
   is (scripts/transpile.shale). *)

(* A KavaScript program's tokens: the subset's own lexer's
   (front_end/lexer.ml), each with the byte where it starts and the byte
   after it ends, so the program's text can be cut and patched at its
   tokens, every other byte left as it was written. Its fields are the
   Roc's, flat, as the transpiled middle layers read them. *)

open Roc

type spanned = { kind : Lexer.token_kind; line : int; column : int; before : Lexer.break; start : int; end_ : int }

(* The tokens of [text], the last always End (its span the text's length,
   twice); or the lexer's first fault: KavaTokens.roc's spanned_tokens_of,
   which takes the text's bytes; the driver that reads a program has its
   text. *)
let spanned_tokens (text : string) : (spanned Rlist.t, Lexer.fault) result =
  match Lexer.spanned_tokens text with
  | Error fault -> Error fault
  | Ok placed ->
    Ok
      (List.fold_left
         (fun spanned ((token : Lexer.token), start, end_) ->
           Rlist.append spanned
             { kind = token.kind; line = token.position.line; column = token.position.column; before = token.before; start; end_ })
         Rlist.empty placed)
