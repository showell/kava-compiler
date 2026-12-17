(* A1's allow-list, its one home (docs/ITEM_LOANS.md, "A1. Anything put
   into a held value is new"): a value put into a held one (a transfer, T1
   to T5, which Ownership_walk finds) must be new, a value nothing else
   names, every item and field of it too, by the design's eight rules; any
   other is refused, naming it and what would share it, with a fix that
   compiles. *)

(* Every method name of an Array, a Map, a Set, a string and an Object
   (ECMAScript 2025's, and kava's `take`). *)
val builtin_methods : string list

(* Whether a type's values hold a part that can change beneath their top
   (T5 judges a loan of one): an array of what can change, a record with a
   field that can, a Map of such values, an instance. *)
val is_deep : Kava_types.shape option -> bool

(* Rule 8's methods, whose answer an owned array may be given back to it
   (`ys = ys.filter(...)`): `filter`, `slice`, `toSorted`, `toReversed`. *)
val is_keeping_method : string -> bool

(* A transfer: [code] put where a value of [shape] goes, [into] naming the
   place (`ys`, `f`'s parameter `p`); refused unless it is new, at the
   value's first place or [at]. [given_back] is the owned array an
   assignment gives back to (rule 8); [lending], `lent` or `inout`, says
   the place is a loan, whose fix lends a held value rather than hand one
   over. *)
val transfer :
  ?given_back:Binding.t -> ?lending:string -> into:string -> Ast.expression -> Kava_types.shape option -> at:Lexer.source_position -> Ownership_paths.flow -> unit

(* Q8 (Steve, 2026-12-17): notes [code], given to the plain name [name],
   when it calls a function declared `): own T`; [fix] says how to hold
   it. Ownership refuses the first noted after the walk. *)
val plain_bound : name:string -> fix:string -> Ast.expression -> at:Lexer.source_position -> Ownership_paths.flow -> unit

(* Q8 extended (Steve, 2026-12-17): the first call of a function declared
   `): own T` that [code] gives: [code] itself, an arm of a conditional or
   of `&&`, `||` or `??`, or an item or a field of an array or an object
   literal in it, at any depth, with the called name. *)
val owned_result_call : Ast.expression -> Ownership_paths.flow -> (string * Ast.expression) option

(* Q8 extended: notes [code], put in a place of [receiver] (a field or an
   item store, or a `push`-like method's argument) when no `own` name
   holds [receiver], when [code] gives an `): own` result
   ([owned_result_call]). Ownership refuses the first noted after the walk,
   as [plain_bound]'s. *)
val put_unheld : receiver:Ast.expression -> Ast.expression -> at:Lexer.source_position -> Ownership_paths.flow -> unit
