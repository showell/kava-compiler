(* Why a program is refused, and where (docs/MIDDLE_TYPES.md, C4, FROZEN).
   Roc oracle: Lexer.Fault and KavaProgram.Step (kava/roc/KavaProgram.roc). *)

(* The rule that refused, in report order. [Parse] is the parse of the
   blanked text; Arity is judged early and reported after the type rules;
   [Expects_cut] is the compilers' reparse with the expects cut (C3), the
   last step. *)
type rule =
  | Tokens | Reader | Claims | Ghosts | Parse | Expects
  | Defaults | Math | Searches | Builtins | Ownership
  | Handovers | Block_functions | Early_calls | Cost | Enforced_only
  | Typing | Contracts | Arity | Expects_cut

(* [why] is kava's text, byte for byte; [position] is where it points. *)
type t = { rule : rule; why : string; position : Lexer.source_position }

(* The word the oracles print for a rule: `kava-found 1`'s for the eleven
   rules up to the ownership rules (FoundLines.roc's step_word), and
   `kava-proved 1`'s for every rule (ProvedLines.roc's step_word and
   read_step_word), which are the same words for those eleven. *)
val step_word : rule -> string
