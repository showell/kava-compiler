type handling = Kept | Lent | Moved of Ownership_facts.into | Handed of Ownership_facts.into | Lent_for_change | Test

exception Refused of Refusal.t

val refuse : Lexer.source_position -> string -> 'a

val variable : Ast.slot -> Binding.t option

val argument_hold : Ownership_paths.walk -> Lexer.source_position -> Kava_types.hold

val spent_why : string -> Ownership_paths.status -> string option

val name_used : name:string -> slot:Ast.slot -> at:Lexer.source_position -> handling:handling -> Ownership_paths.flow -> Ownership_paths.flow

val item_kept : string -> string -> string

val name_assigned : name:string -> slot:Ast.slot -> at:Lexer.source_position -> Ownership_paths.flow -> Ownership_paths.flow

val declared :
  name:string -> slot:Ast.slot -> mode:Ownership_paths.mode -> shape:Kava_types.shape option -> Ownership_paths.flow -> Ownership_paths.flow

val owned_variable : Ast.slot -> Ownership_paths.flow -> Binding.t option

val with_append : Ownership_paths.flow -> Ownership_facts.append -> Ownership_paths.flow
