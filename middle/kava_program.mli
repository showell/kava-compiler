type owned = {
  reader : Reader_facts.t;
  tree : Resolve.resolved_program;
  bindings : Bindings_facts.t;
  kinds : Receiver_kinds.t;
  own_calls : (string * Lexer.source_position) list;
  uses : Global_uses.t;
  found : Ownership_facts.found;
}

val owned : file:string -> string -> (owned, Refusal.t) result

type ruled = { owned : owned; is_judged : bool }

val ruled : file:string -> string -> (ruled, Refusal.t) result

val arity_reported : ruled -> (unit, Refusal.t) result

type typed = { ruled : ruled; proved : Typing.proved }

val typed : file:string -> string -> (typed, Refusal.t) result

type read = { typed : typed; compilers_tree : Ast.program; program_traps : Trap.t list; expect_traps : Trap.t list }

val read : file:string -> string -> (read, Refusal.t) result
