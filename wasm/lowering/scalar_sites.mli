(* Which object literals are scalar replaced (the wasm design's 3.7; W8's
   L5): each such literal's fields are wasm locals of the function that
   makes it, and no object is allocated. Facts only: Lower reads them.

   A literal S is replaced when its site is Escapes' Local and the group of
   object bindings that plain copies join with S's own binding takes only
   these uses, an allow-list:
   - S itself only as a whole statement `const b = S` or `b = S`;
   - a copy, as a whole statement, `const c = b` or `c = b`, both in the
     group;
   - `b.k` read, `b.k = v`, `b.k op= v`, `b.k++` and `b.k--`, of a key S
     writes.
   Every other use keeps S allocated: `===`, a test, printing, a template,
   an argument, a return, a store into a field or an item, an assignment
   used as a value, and any binding of the group with another source (a
   parameter, a call's answer, a read, another literal, a conditional).
   Made again: one site's objects share its locals, so S inside a loop is
   replaced only when its group is the one binding (one object live at a
   time). *)

type t

(* The one entry. *)
val of_program : Kava_program.read -> Program_facts.t -> Escapes.t -> t

(* Whether [e] is a replaced literal (the node itself). *)
val is_replaced : t -> Ast.expression -> bool

(* Whether the site numbered [n] (Escapes.site_index) is a replaced
   literal: it allocates nothing, so it takes no slot, no free and no part
   in a pass's reset. *)
val is_replaced_site : t -> int -> bool

(* The replaced site whose objects the binding holds, by its number; None
   for every other binding. *)
val site_of_binding : t -> Binding.t -> int option

(* Whether the replaced literal [e]'s field values name a binding of its
   own group (`p = { x: p.x + 1 }`): its fields are then set through
   temporaries, after every value is made. *)
val reads_its_own : t -> Ast.expression -> bool

(* The review aid: one line a replaced literal, `owner {keys}`. *)
val dump : t -> string
