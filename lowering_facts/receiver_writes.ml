(* What an operation writes into the block it is called on: the one home
   of the forms that grow a receiver or put their arguments into it, so
   every analysis that asks (Escapes' frames walk, for the page contract;
   Owned_frees, for what an owner's block may come to hold) reads the same
   list, and a form added here reaches them all.

   - grows: Always for a method that may make the receiver's next block
     (an array's push, unshift and splice, a Map's set, a Set's add);
     At_the_length for an item store, `a[i] = v`, which writes in place
     below the length and appends at it (Item_stores); Never for one that
     writes only where items already are (fill).
   - stores_arguments: whether its arguments end up held by the receiver
     (every form here). *)

type growth = Never | Always | At_the_length

type write = { grows : growth; stores_arguments : bool }

(* A method's write by its name, whatever its receiver's kind (kava's
   checks have settled which names a receiver has): an answer for every
   method the lowering compiles (Lower_refusals.compiled_methods, which a
   test holds to this) and for owned_frees' fill and splice; None for a
   name this doesn't know, which its readers treat as a fault. *)
let of_method (key : string) : write option =
  match key with
  | "push" | "unshift" | "splice" | "set" | "add" -> Some { grows = Always; stores_arguments = true }
  | "fill" -> Some { grows = Never; stores_arguments = true }
  | "join" | "slice" | "sort" | "lastIndexOf" | "charCodeAt" | "indexOf" | "includes" | "trim" | "toUpperCase" | "toLowerCase" | "repeat"
  | "padEnd" | "replaceAll" | "split" | "get" | "has" | "delete" ->
      Some { grows = Never; stores_arguments = false }
  | _ -> None

(* `a[i] = v`. *)
let item_store : write = { grows = At_the_length; stores_arguments = true }
