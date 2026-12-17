(* The words each run-time trap prints: the one home of a trap's quoted
   operation, its place and its messages, read by the backends that lower
   traps (wasm's W4, x86) and by checked mode's patches (U9-3). Roc oracle:
   KavaFacts.trap_messages (kava/roc/KavaFacts.roc), whose operators and
   places were twins of KavaTypingPatches' (KavaFacts.roc:13-15); here both
   read [quoted].

   A message is `kava: <said> (<place>)`, its place `<file>, line <n>,
   column <n>`. A trap's words come from its anchor (Trap.anchor): the
   place is [anchor.operator]'s, and the quoted operation is that token's
   own spelling, but for two kinds, whose words are fixed: Math.abs quotes
   `Math.abs` however its callee is written (`(Math).abs`), and an item's
   read or store quotes `[]`. *)

type position = Lexer.source_position

(* The operation a message quotes, as written, and where the message places
   it. *)
type quoted = { spelling : string; place : position }

(* A trap's quoted operation. A token the anchor names that isn't in
   [tokens] is kava's bug: Invalid_argument. *)
val quoted : Tokens.t -> Trap.t -> quoted

(* The quoted operation as a message says it, in backquotes: "`+`". *)
val quoted_text : quoted -> string

(* A place as a message says it: "absolute.kava, line 6, column 10". *)
val place_text : file:string -> position -> string

(* What a trap prints, by the checks a backend lowers: past the range
   ([overflow]), a zero divisor ([zero]), a negative exponent ([negative]),
   an item outside the array, a key the Map doesn't hold, and a
   conversion's message, whose value is known only as the program runs, so
   it comes as the text before the value and the text after. A wrapping or
   keeping conversion prints nothing. *)
type messages =
  | Overflow_message of string  (* an operation, a negation, `+=`, `-=`, `*=`, `++`, `--`, `Math.abs` *)
  | Remainder_messages of { zero : string }  (* `%` and `%=`: a zero divisor *)
  | Division_messages of { overflow : string; zero : string }  (* divTrunc, divFloor *)
  | Power_messages of { overflow : string; negative : string }  (* `**` *)
  | Conversion_message of { before : string; after : string }  (* toI32, toI64 *)
  | Outside_message of string  (* an item's read or store *)
  | Missing_message of string  (* a Map's `get` or `take` *)
  | Length_message of string  (* `new Array(n).fill(v)`'s length *)
  | Silent  (* wrapI32, and a conversion that keeps its value: nothing printed *)

(* A trap's messages, in [file]. *)
val messages : file:string -> Tokens.t -> Trap.t -> messages
