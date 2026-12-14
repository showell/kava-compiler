(* A cost claim's size, parsed once when the reader reads the claim: a sum
   of terms, each a name, a name's `.length`, or a difference `a - b`.
   Roc oracle: KavaCostSize (kava/roc/KavaCostSize.roc). *)

(* What a term measures of its root name: the name's value, or its `.length`. *)
type measure = Value | Length

(* A name, or a name's `.length`. *)
type atom = { root : string; measure : measure }

(* One term of the sum. A difference is a size only where the function's
   own `requires` proves `0 <= smaller` and `smaller <= larger`. *)
type term = Plain of atom | Difference of { larger : atom; smaller : string }

(* A claim's size: its text as written, and its terms. *)
type claim_size = { text : string; terms : term list }

(* A size's text read as a sum of terms, its spaces ignored; None when it is
   no such sum. *)
val parse : string -> claim_size option

(* What a fault says of a size that isn't a sum of terms the claim may name. *)
val unread_text : string -> string

(* The root names of a size's terms, in order: `xs` of `xs.length`, both
   names of a difference. *)
val roots : claim_size -> string list

(* Whether a term of the size is [root]'s `.length`. *)
val is_length : claim_size -> string -> bool

(* A text with its spaces (0x20 bytes) taken out. *)
val without_spaces : string -> string
