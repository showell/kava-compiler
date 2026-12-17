(* C: no ownership words on numbers (docs/ITEM_LOANS.md, part C, D1 to
   D5; D4c replaces A3), judged once typing has proved its types, wherever
   kava knows the type: `lent`, `inout` and `own` on a parameter, an
   owned declaration, a `): own T` result or a call's argument (a name, a
   field or an item read, a call: any whose type the walk kept) of a number, an i32, an i64, a
   boolean or a bigint, and `lent` on a string item (D2s). A string keeps
   `lent` and `own`. Each is refused (kind 4, wrong) with the word to
   drop; the first in written order is the refusal. *)

val refusal : Reader_facts.t -> Resolve.resolved_program -> Typing_state.t -> Refusal.t option
