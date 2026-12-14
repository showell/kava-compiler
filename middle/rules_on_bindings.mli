(* KavaScript's static rules judged on the bindings walk's facts, each its
   first broken one, in every program. Roc oracle: KavaRules'
   defaults_held, math_held, searches_held, builtins_kept and search_calls
   (kava/roc/KavaRules.roc:403-580). *)

(* The first default value kava refuses: any parameter's, and a pattern's
   that is no literal. Refused at [Defaults]. *)
val defaults_held : Bindings_facts.t -> (unit, Refusal.t) result

(* The first use of the global `Math` other than a member read of one of
   its allow-listed members (Builtin_table.math_members). Refused at
   [Math]. *)
val math_held : Bindings_facts.t -> (unit, Refusal.t) result

(* The callee's place of each call of the global `indexOfFrom`, in the
   walk's order: every build writes it as JavaScript's search. *)
val search_calls : Bindings_facts.t -> Lexer.source_position list

(* The first use of the global `indexOfFrom` that is no call's callee.
   Refused at [Searches]. *)
val searches_held : Bindings_facts.t -> (unit, Refusal.t) result

(* The first write that replaces a builtin: any write to a global's
   prototype, and a write of a builtin method's name as a property of a
   known array or string (Receiver_kinds). Refused at [Builtins]. *)
val builtins_kept : Bindings_facts.t -> Receiver_kinds.t -> (unit, Refusal.t) result
