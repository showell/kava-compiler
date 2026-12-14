(* KavaScript's static rules judged on the bindings walk's facts, each its
   first broken one. Roc oracle: KavaRules' defaults_held, math_held,
   searches_held, builtins_kept, search_calls, arity_held and
   block_functions_held (kava/roc/KavaRules.roc:403-620). *)

(* The first default value kava refuses: any parameter's, and a pattern's
   that is no literal. Refused at [Defaults]. *)
val defaults_held : Bindings_facts.t -> (unit, Refusal.t) result

(* The first use of the global `Math` other than a member read of one of
   its allow-listed members (Builtin_table.math_members). Refused at
   [Math]. `Math` reached as another global's property
   (`globalThis.Math.pow`) is the builtins rule's: `globalThis` is refused
   there. *)
val math_held : Bindings_facts.t -> (unit, Refusal.t) result

(* The callee's place of each call of the global `indexOfFrom`, in the
   walk's order: every build writes it as JavaScript's search. *)
val search_calls : Bindings_facts.t -> Lexer.source_position list

(* The first use of the global `indexOfFrom` that is no call's callee, the
   calls given as [search_calls] gives them. Refused at [Searches]. *)
val searches_held : Bindings_facts.t -> Lexer.source_position list -> (unit, Refusal.t) result

(* The builtins rule, refused at [Builtins], at the first place written of
   either kind. One kind is a spelling that reaches past the builtins'
   rules (Bindings_facts.reflective): a member key `__proto__`, by name or
   a constant key; the names `globalThis`, `Reflect` and `Function`
   anywhere, declared too; and a member of the global `Object` its
   allow-list (Builtin_table.object_members) doesn't hold, called, read,
   written or destructured. The owner's call: kava refuses them until a
   program proves a need, where the Roc passes them (its type step refuses
   some later), divergences compare_found lists. The other is a write that
   replaces a builtin: any write to a global's prototype; any write to a
   member of a global whose members are builtins
   (Builtin_table.is_builtin_global: `Math.floor = f`, `Object.keys = f`,
   `console.log = f`, by any key), a local of its name no global; and a
   write of a builtin method's name as a property of a known array or
   string (Receiver_kinds). Known gaps, the owner's to decide (the rule reads
   spellings alone, and each of these passes, as the Roc's does): a write
   through a parameter (`xs.push = f` of a parameter `xs`), on a member's
   value (`o.a.push = f`), through a computed key (`o[k]` with `k`
   "__proto__"), through an alias (`const A = Array; A.prototype.push =
   f`, `const O = Object; O.assign(...)`), and through `prototype` or
   `constructor` on a value (`[].constructor.prototype.push = f`,
   `o.constructor`). *)
val builtins_kept : Bindings_facts.t -> Receiver_kinds.t -> (unit, Refusal.t) result

(* The first call of a builtin that doesn't pass its one arity
   (Coercions.arity_fault), in the walk's order, refused at [Arity] at its
   `(`. A global and a member of `Math` are held by their names; a method
   only when its receiver is known to be an array or a string
   (Receiver_kinds), by that kind's arity: an allow-list, so a receiver of
   any other kind is never judged by the method's name alone. Asked only of
   a program typing doesn't judge (Judged): a judged program's counts are
   typing's, by each receiver's type. *)
val arity_held : Bindings_facts.t -> Receiver_kinds.t -> (unit, Refusal.t) result

(* The first `function name(...)` declared inside a block (its name bound in
   a block's scope, not the program's or a function's), in the walk's
   order, refused at [Block_functions] at its function: JavaScript outside
   strict mode lets its name reach past the block (Annex B), while every
   pass binds it to the block. *)
val block_functions_held : Bindings_facts.t -> (unit, Refusal.t) result
