(* KavaScript's static rules judged on the bindings walk's facts, each its
   first broken one, in every program. Roc oracle: KavaRules'
   defaults_held, math_held, searches_held, builtins_kept and search_calls
   (kava/roc/KavaRules.roc:403-580). *)

(* The first default value kava refuses: any parameter's, and a pattern's
   that is no literal. Refused at [Defaults]. *)
val defaults_held : Bindings_facts.t -> (unit, Refusal.t) result

(* The first use of the global `Math` other than a member read of one of
   its allow-listed members (Builtin_table.math_members). Refused at
   [Math]. A known gap, the owner's to decide: `Math` reached as another
   global's property (`globalThis.Math.pow`) is no use of the global name,
   and passes. *)
val math_held : Bindings_facts.t -> (unit, Refusal.t) result

(* The callee's place of each call of the global `indexOfFrom`, in the
   walk's order: every build writes it as JavaScript's search. *)
val search_calls : Bindings_facts.t -> Lexer.source_position list

(* The first use of the global `indexOfFrom` that is no call's callee.
   Refused at [Searches]. *)
val searches_held : Bindings_facts.t -> (unit, Refusal.t) result

(* The first write that replaces a builtin: any write to a global's
   prototype, and a write of a builtin method's name as a property of a
   known array or string (Receiver_kinds). Refused at [Builtins]. Known
   gaps, the owner's to decide (the rule reads these spellings alone, and
   each of these passes, as the Roc's does): a write through a parameter
   (`xs.push = f` of a parameter `xs`), through `__proto__`
   (`[].__proto__.push = f`), by a call (`Object.assign(Array.prototype,
   ...)`), on a member's value (`o.a.push = f`), and to a global's
   prototype reached another way (`globalThis.Array.prototype.push = f`,
   `const A = Array; A.prototype.push = f`). *)
val builtins_kept : Bindings_facts.t -> Receiver_kinds.t -> (unit, Refusal.t) result
