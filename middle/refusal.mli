type rule =
  | Tokens | Reader | Claims | Ghosts | Parse | Expects
  | Defaults | Math | Calls_only | Builtins | Ownership
  | Handovers | Block_functions | Early_calls | Cost | Enforced_only
  | Typing | Contracts | Arity | One_effect

type t = { rule : rule; why : string; position : Lexer.source_position }

val step_word : rule -> string
