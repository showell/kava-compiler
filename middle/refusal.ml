type rule =
  | Tokens | Reader | Claims | Parse | Expects
  | Defaults | Calls_only | Builtins | Ownership
  | Handovers | Block_functions | Early_calls | Cost | Enforced_only
  | Typing | Contracts | Arity | One_effect

type t = { rule : rule; why : string; position : Source_position.t }

let step_word = function
  | Tokens -> "tokens"
  | Reader -> "reader"
  | Claims -> "claims"
  | Parse -> "tree"
  | Expects -> "expects"
  | Defaults -> "defaults"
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
