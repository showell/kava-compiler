(* What the reader records as it passes a token: each name's role, each
   site counted mode charges, and the names a declaration binds. Roc
   oracle: KavaReaderUses (kava/roc/KavaReaderUses.roc). *)

(* The place here recorded when counted mode charges it: in ordinary code,
   a method's call (`.m(`), or a string grown by name, `s += e` where a
   statement starts, or the second `s` of `s = s + e`. *)
val record_site : Reader_state.t -> unit

(* Past a `...` spread, recorded in ordinary code. *)
val spread_met : Reader_state.t -> unit

(* After a bracket read from its opener: when it was a pattern (an `=`,
   `of` or `in` follows), the spreads recorded inside it dropped, since its
   `...` is a rest. [sites_mark] is the sites as they were at the opener,
   the token [opener]; no site before the mark lies inside the bracket
   (asserted), so the ones after it are all the Roc's filter drops. *)
val drop_pattern_spreads : Reader_state.t -> opener:Tokens.index -> sites_mark:Reader_facts.charged_site list -> unit

(* The name [word] here met, its role read from the tokens on either side. *)
val name_met : Reader_state.t -> string -> unit

(* The names the uses added since [uses_mark] bind, in order. *)
val bound_names : Reader_state.t -> uses_mark:Reader_facts.use list -> string list

(* A function's or a class's optional name here, bound and passed. *)
val bound_name : Reader_state.t -> string option
