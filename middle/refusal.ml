type rule =
  | Tokens | Reader | Claims | Ghosts | Parse | Expects
  | Defaults | Math | Calls_only | Builtins | Ownership
  | Handovers | Block_functions | Early_calls | Cost | Enforced_only
  | Typing | Contracts | Arity | One_effect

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
  | Calls_only -> "calls-only"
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
  | One_effect -> "one-effect"
