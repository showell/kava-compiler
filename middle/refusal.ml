(* Why a program is refused, and where (docs/MIDDLE_TYPES.md, C4).
   Roc oracle: Lexer.Fault and KavaProgram.Step. *)

type rule =
  | Tokens | Reader | Claims | Ghosts | Parse | Expects
  | Defaults | Math | Searches | Builtins | Ownership
  | Handovers | Block_functions | Early_calls | Cost | Enforced_only
  | Typing | Contracts | Arity | Expects_cut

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
  | Handovers -> "handovers"
  | Block_functions -> "block-functions"
  | Early_calls -> "early-calls"
  | Cost -> "cost"
  | Enforced_only -> "enforced-only"
  | Typing -> "typing"
  | Contracts -> "contracts"
  | Arity -> "arity"
  | Expects_cut -> "expects-cut"
