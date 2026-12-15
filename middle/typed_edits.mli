(* Two kinds of edit, as the Roc's KavaTypingEdits holds both: strip
   mode's edits for what the type rules proved, and the search edits,
   which every build writes. Each writes one of kava's own functions as the
   plain JavaScript it stands for. Roc oracle: KavaTypingEdits.strip_edits,
   division_edits, search_edits and search_call_edits
   (kava/roc/KavaTypingEdits.roc).

   Each edit is found from a trap's or a search's place, the callee name's
   token, never by a name's spelling: a call the type rules didn't prove
   (an object's property of that name, an untyped program's call) gets no
   edit. A program may not declare one of these names
   (Typing_shapes.reserved_names), so no local shadows one. *)

(* Strip mode's edit of each conversion, division and wrap among [traps]
   (Typing.proved's), in their order: `toI32(x)`, `toI64(x)` and
   `toNumber(x)` as `(x)`; `divTrunc(a, b)` as `Math.trunc((a) / (b))`;
   `divFloor(a, b)` as `Math.floor((a) / (b))`; `wrapI32(x)` as
   `((x) | 0)`. A trailing comma, `divTrunc(a, b,)`, is dropped, where
   the Roc keeps it as a SyntaxError inside the parentheses. Every other
   trap gives none. *)
val strip_edits : Tokens.t -> Trap.t list -> Edits.edit list

(* Each `indexOfFrom(s, t, start)` at [searches] (its name's place) as
   `(s).indexOf(t, start)`, in their order; a trailing comma stays, in
   JavaScript's own call. *)
val search_edits : Tokens.t -> Lexer.source_position list -> Edits.edit list
