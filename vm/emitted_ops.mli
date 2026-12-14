(* The ops Compile emits for one function, as a rope: joining two is O(1)
   and so is a length, so a node nested N deep costs its own ops, not its
   ops again at every enclosing level. The rope is walked once, when the
   function is finished ([finished]), and that walk also resolves the
   placeholders: each break and continue against the breakable it leaves,
   and each optional link against the end of its chain. *)

open Roc

(* One emitted op, or a placeholder for a jump whose distance is known only
   once the code around it is: a break (Exit) or a continue (Next) out of
   the breakable at that target, or an optional link's short (Short). *)
type emitted = Do of Bytecode.op | Exit of int | Next of int | Short

type t

val empty : t

val of_list : emitted list -> t

val concat : t -> t -> t
(* O(1). *)

val append : t -> emitted -> t
(* O(1). *)

val len : t -> int
(* O(1): the ops [finished] gives, one for each emitted item. *)

val is_empty : t -> bool

val first_items : t -> int -> emitted list
(* The first [n] items as emitted, placeholders unresolved: [n] reads. *)

val resolved_breakable : t -> offset:int -> exit:int -> next:int option -> target:int -> t
(* [body], the breakable at [target], placed at position [offset] of a
   frame in which its break jumps to [exit] and its continue to [next]:
   each Exit and Next of [target] inside it, not already resolved by an
   inner breakable of the same target, becomes the jump there (a Loop when
   backward). Resolved in [finished]; O(1) here. *)

val resolved_chain : t -> t
(* [body], a whole optional chain: each Short inside it, not inside an inner
   chain, becomes Short_if_nullish to the chain's end. Resolved in
   [finished]; O(1) here. *)

val finished : t -> Bytecode.op Rlist.t
(* The ops in order, every placeholder resolved: one walk, an explicit
   stack (never recursion on the rope's depth). Crashes on a placeholder
   that nothing resolves. *)
