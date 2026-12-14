(* A `cost` claim's words: which name a class, which are drafted, how a
   fault spells the claims, and how a claim is carried (deleted in strip
   mode, a comment in a checked build). Roc oracle: KavaReaderClaims
   (kava/roc/KavaReaderClaims.roc); the grammar reads the claim. *)

type class_named = Constant_class | Sized of Reader_facts.sized_class

(* The class a claim's word names, if any: the one home of the words. *)
val class_named : string -> class_named option

(* Whether a class is read but refused until the static check enforces it. *)
val is_drafted : Reader_facts.sized_class -> bool

(* Whether the `cost` here starts a claim: a name (no infix word) follows it
   on its line. *)
val is_cost_start : Reader_state.t -> bool

(* The claims the static check enforces, as a fault names them. *)
val enforced_spellings : string

(* What a fault says of the classes a claim may name, after [lead]. *)
val classes_named : string -> string

(* The addition [first] up to [past] carried: deleted in strip mode with the
   spaces on [side], a comment in a checked build; refused if it holds `*/`. *)
val carry : Reader_state.t -> first:Tokens.index -> past:Tokens.index -> side:Edits.side -> unit

(* The new spelling of a claim written the old way, `cost O(claim) where
   n = size`. *)
val ported_spelling : string -> string -> string
