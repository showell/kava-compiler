(* Why a program is refused, and where (docs/MIDDLE_TYPES.md, C4).
   Roc oracle: Lexer.Fault and KavaProgram.Step. *)

type rule =
  | Tokens | Reader | Claims | Ghosts | Parse | Expects
  | Defaults | Math | Searches | Builtins | Ownership
  | Handovers | Block_functions | Early_calls | Cost | Enforced_only
  | Typing | Contracts | Arity

type t = { rule : rule; why : string; position : Lexer.source_position }

let step_word = function
  | Tokens -> "tokens"
  | Reader -> "reader"
  | Claims -> "claims"
  | Ghosts -> "ghosts"
  | Parse -> "tree"
  | Expects -> "expects"
  | Defaults -> "defaults"
  | Math -> "math"
  | Searches -> "searches"
  | Builtins -> "builtins"
  | Ownership -> "found"
  | Handovers | Block_functions | Early_calls | Cost | Enforced_only | Typing | Contracts | Arity ->
    invalid_arg "Refusal.step_word: kava-found 1 prints no rule past the ownership rules"
