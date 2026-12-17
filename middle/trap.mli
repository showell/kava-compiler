(* The middle's one trap type: an integer operation, a conversion or an item
   access that checked mode and the backends guard. Made by U5 (typing's
   walk), read by U8 (texts, the expects' split, the backends' views) and
   U9 (patches). Roc oracle: KavaTypingProved.Trap
   (kava/roc/KavaTypingProved.roc:11-32), with the anchors of the U6-U9
   design's 2.4.

   The Roc's trap carries a `scalar : Shape` beside its kind, and only some
   pairs mean anything: an integer operation's scalar is i32 or i64; a
   conversion's is its target; `toNumber`'s kept value's is `number`
   (KavaTypingExpressions.roc:3359-3367); an item access's is the item's
   type, which no reader reads as a type. Here each kind carries exactly
   what it means, so no other pair can be built: only [Kept] can name
   `number`, and an item access names no type at all. *)

type position = Lexer.source_position

(* An operation on an integer type that can leave its range, or a
   conversion to one. A [Converted] trap's integer type is its target. *)
(* The compound assignments that can trap: an integer's `+=`, `-=`, `*=`
   and `%=`. A division is refused on integers, a bitwise or a comparing
   operator gives no trap, and `**=` is refused. *)
type compound_operator = Add_assign | Subtract_assign | Multiply_assign | Remainder_assign

type integer_operation =
  | Overflow
  | Remainder
  | Negated
  | Compound of compound_operator  (* `x += e`, as its operator *)
  | Stepped of Ast.step * Ast.fixity
  | Divided  (* divTrunc *)
  | Floored  (* divFloor *)
  | Converted  (* toI32 or toI64 narrowing *)
  | Wrapped  (* wrapI32 *)
  | Absolute  (* Math.abs *)
  | Powered  (* `**` *)

(* An access a read or a write of an item can miss: an array's item read
   (`xs[i]`), an array's item stored (`xs[i] = v`), a typed Map's `get`. *)
type item_operation = Indexed | Stored | Missing

(* The type a conversion keeps its value as: an integer type, or `number`
   (`toNumber`). *)
type kept_type = Kept_integer of Kava_integers.integer_type | Kept_number

type operation =
  | Integer_trap of integer_operation * Kava_integers.integer_type
  | Kept of kept_type  (* a conversion that keeps its value: widening, or to its own type *)
  | Item_trap of item_operation
  | Made_length  (* `new Array(n).fill(v)`'s n outside 0 to 2^32 - 1, JavaScript's RangeError *)

(* Where a trap's texts and patches anchor: the F6 span of the node it
   wraps, and the token a message quotes (F3), per the U6-U9 design's 2.4
   anchor table. *)
type anchor = { span : Edits.span; operator : position }

(* A trap: the operation's key position, the operation, and its anchor. Two
   traps are one when their positions' offsets and operations are equal;
   the anchor is a function of the node at that position. *)
type t = { position : position; operation : operation; anchor : anchor }

(* The compound assignment of a binary operator that can trap, or None. *)
val compound_assignment : Ast.binary_operator -> compound_operator option

(* Whether two traps are one: the key, (offset, operation), the anchor left
   out. *)
val is_same_trap : t -> t -> bool
