(* What typing (U5) hands the backends: each binding's and each operation's
   proved type, by its key (docs/ARCHITECTURE.md, the middle's record), each function's
   signature, by its number, and the first declared field. Roc oracle:
   KavaTypingProved.Proved (kava/roc/KavaTypingProved.roc:34-46), as the
   U4/U5 design's 2.7 and 11 change it: no trap list inside (typing's entry
   hands its traps on beside these, Trap.t), the expressions' sites keyed by
   C1's operations, and the one declared field a reader reads.

   Every table is insert-only: each adder refuses a key it already holds,
   and a Desugared position, which is never a key (C1), with
   Invalid_argument, kava's bug. *)

type position = Lexer.source_position

(* The kind of node an operation's fact is about (C1). *)
type operation =
  | Binary_operation  (* `a + b` at its operator; `a += b` at `a`'s first token *)
  | Unary_operation  (* at its operator *)
  | Step  (* `++x` at `++`; `x++` at `x` *)
  | Call  (* a written call at its `(`; `new C()` at `new`; `super(...)` at `super` *)
  | Member_read  (* at its `.`; a compound target's implied read at its Assign's or Update's position *)
  | Index_read  (* at its `[`; a compound target's implied read at its node's position *)
  | Array_literal  (* at its `[`, only where a typed place keeps it *)
  | Rest_copy  (* a destructuring's `...rest`, at the name *)

type site = { operation : operation; position : position }

(* Maps over Written positions, ordered by byte offset; over sites, by
   (operation, offset); over function numbers. *)
module Position_map : Map.S with type key = position
module Site_map : Map.S with type key = site
module Function_map : Map.S with type key = Ast.function_number

(* A parameter as typing proved it: its name, its position (F1's; Desugared
   for `this`), its type when proved, and the range U7 requires of it. *)
type parameter = { name : string; position : position; shape : Kava_types.shape option; required_range : Kava_integers.bounds option }

(* A function's result, as typing judged it, the one answer every
   backend reads (the x24 review's F4): a value of its type (its result
   type written); Void, no value (`: void` written, or no result type
   and every `return` gives none: `return;`, or a void call passed on,
   Typing_walk.is_valueless); or Untyped, no result type and a value of
   no known type. Each backend decides what of each it compiles. *)
type result = Value of Kava_types.shape | Void | Untyped

(* A function's signature: its name, if it has one (wasm prints none as
   ""), its position, its parameters in order (a typed class's `this`
   first), and its result. *)
type signature = { name : string option; position : position; parameters : parameter list; result : result }

(* A result's type: Value's; None for Void and Untyped. *)
val result_shape : result -> Kava_types.shape option

type t = {
  binding_shapes : Kava_types.shape Position_map.t;  (* each typed local and written parameter, by its declaring name *)
  operation_shapes : Kava_types.shape Site_map.t;
  signatures : signature Function_map.t;
  first_declared_field : position option;  (* only the first is read (KavaTyping.roc:358) *)
  literal_shapes : Kava_types.shape Position_map.t;
      (* each number literal's type, by its token's position, where a want
         or a sibling settled it (Declared; a step's 1 at its Update's
         position); a literal nothing settled has none here, and the
         lowering's Node_kinds.literal gives its kind by its place (kava's
         rule) or JavaScript's number. Not the Roc's: no oracle prints it. *)
}

(* Every table empty: an unjudged program's (KavaTypingProved.nothing_proved). *)
val nothing_proved : t

(* [t] with one more entry; a key it holds, or a Desugared position, is
   refused (Invalid_argument). *)
val binding_added : t -> position -> Kava_types.shape -> t
val operation_added : t -> site -> Kava_types.shape -> t
val signature_added : t -> Ast.function_number -> signature -> t

(* [t] with a literal's type at its position; the same type again is no
   change (a literal walked twice), another type is refused
   (Invalid_argument), kava's bug. *)
val literal_added : t -> position -> Kava_types.shape -> t

(* [t] with a declared field met: the first one met is kept. *)
val declared_field_met : t -> position -> t
