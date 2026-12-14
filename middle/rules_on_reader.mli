(* KavaScript's static rules judged on the reader's facts alone, before the
   tree is parsed: each gives the first broken one, a refusal at its token.
   Roc oracle: KavaRules' claims_measured, ghosts_kept_apart and
   enforced_only (kava/roc/KavaRules.roc:43-339). *)

(* Each `cost` claim, in written order, held to what a claim may measure:
   a claim on a method, a constructor or an arrow isn't enforced yet; a
   claim needs its function's `size` generator; each name its size measures
   is a typed parameter of its function, of a type that fits the use. An
   addition whose enforcement isn't built, drafted before the claim, is
   refused first, as [enforced_only] refuses it. Refused at [Claims]. *)
val claims_measured : Reader_facts.t -> (unit, Refusal.t) result

(* Non-interference: ordinary code never names a ghost, nor declares a
   name a ghost has, nor reads or writes a ghost field; a ghost writes only
   ghosts. The first use breaking it, in the reader's order. Refused at
   [Ghosts]. *)
val ghosts_kept_apart : Reader_facts.t -> (unit, Refusal.t) result

(* The first addition the program uses whose enforcement isn't built, by its
   token (the first drafted on a tie), refused at [rule]. *)
val enforced_only : Reader_facts.t -> Refusal.rule -> (unit, Refusal.t) result
