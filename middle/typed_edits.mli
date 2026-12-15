(* Strip mode's edits for what the type rules proved, and every build's
   search edits: kava's own functions written as the plain JavaScript they
   stand for. Roc oracle: KavaTypingEdits.strip_edits, division_edits,
   search_edits and search_call_edits (kava/roc/KavaTypingEdits.roc).

   Each edit is found from a trap's or a search's place, the callee name's
   token, never by a name's spelling: a call the type rules didn't prove
   (an object's property of that name, an untyped program's call) gets no
   edit. A program may not declare one of these names
   (Typing_shapes.reserved_names), so no local shadows one. *)

(* Strip mode's edit of each conversion, division and wrap among [traps]
   (Typing.proved's), in their order: `toI32(x)`, `toI64(x)` and
   `toNumber(x)` as `(x)`; `divTrunc(a, b)` as `Math.trunc((a) / (b))`;
   `divFloor(a, b)` as `Math.floor((a) / (b))`; `wrapI32(x)` as
   `((x) | 0)`. Every other trap gives none. *)
val strip_edits : Tokens.t -> Trap.t list -> Edits.edit list

(* Each `indexOfFrom(s, t, start)` at [searches] (its name's place) as
   `(s).indexOf(t, start)`, in their order. *)
val search_edits : Tokens.t -> Lexer.source_position list -> Edits.edit list
