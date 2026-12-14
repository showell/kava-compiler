(* Why a program is refused, and where (docs/MIDDLE_TYPES.md, C4, FROZEN).
   Roc oracle: Lexer.Fault and KavaProgram.Step (kava/roc/KavaProgram.roc). *)

(* The rule that refused, in report order. [Parse] is the parse of the
   blanked text; Arity is judged early and reported last. *)
type rule =
  | Tokens | Reader | Claims | Ghosts | Parse | Expects
  | Defaults | Math | Searches | Builtins | Ownership
  | Handovers | Block_functions | Early_calls | Cost | Enforced_only
  | Typing | Contracts | Arity

(* [why] is kava's text, byte for byte; [position] is where it points. *)
type t = { rule : rule; why : string; position : Lexer.source_position }

(* The word `kava-found 1` prints for a rule (FoundLines.roc's step_word):
   one for each of the eleven rules up to the ownership rules. Asking it of
   a later rule, which that format never prints, raises Invalid_argument. *)
val step_word : rule -> string
