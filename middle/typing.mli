(* Typing's step: the program's types judged, or its first fault. Roc
   oracle: KavaTyping.found_in (kava/roc/KavaTyping.roc).

   The order is the Roc's (the U4/U5 design's 4.4): a reserved name
   declared; then, for a program the type rules don't judge, its first
   `**`, or nothing proved; then the class checks; then the one walk
   (Typing_walk), whose report is its first fault in written order, else
   the first unmet `expect`, else the first coercion fault. *)

(* What typing proved: the tables the backends read, and the traps in the
   order the walk met them, each body's spliced where it is written, the
   expects' traps among them (U8 splits those off). *)
type proved = { typing : Typing_facts.t; traps : Trap.t list }

(* A form the walk doesn't type yet (U5-2 is ported form by form): the
   compare counts such a program apart, by the form's name, and never as a
   match. Raised by nothing once the walk is whole. *)
exception Walk_awaited of string

(* The program's types judged, or the first refusal, at Typing.
   [written_methods] is each key an object literal of the program gives a
   function (Bindings_facts.written_methods). *)
val proved_program : Reader_facts.t -> Resolve.resolved_program -> written_methods:Bindings_facts.Names.t -> (proved, Refusal.t) result
