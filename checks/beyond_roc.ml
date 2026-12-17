(* The programs of the Roc-held middle corpus (oracles/middle/programs)
   that kava refuses by a rule of its own the Roc lacks, by the owner's
   call, each with the step that refuses it and the start of the refusal
   it gets. An allow-list: a program not listed, or refused at another
   step or for another reason, still differs. The middle's compares
   (compare_proved, compare_strips, trap_texts_in_checked) count these
   apart, as refused beyond the Roc, since the Roc's oracles read them.
   Steve, 2026-12-17: "yes, keep beyond_roc".

   - The case rule (Steve, 12-17; Early_calls.case_declarations_held): a
     case's `let` is its own, and both programs write `label`, declared
     in case "x", from case "y", where JavaScript throws (the Roc's x86
     compile refuses assigned-unready.kava for that reason too).

   - Exactly N parameters (LANGUAGE.md; Steve 12-17, "yes, add both to
     beyond_roc"; Typing_walk.arity_held): both programs call `sq` with
     an extra argument, which typing refuses by name, where the Roc
     refuses them later, at the bytecode ("a call with 2 arguments to 1
     parameter"). *)

type listed = { path : string; step : string; why : string }

let case_rule = "`label` is written here, but it is declared in another case of this switch"

let arity_rule = "type: `sq` takes 1 parameter, and this call passes 2 arguments"

let listed =
  [
    { path = "x86/tests/coercion.kava"; step = "early-calls"; why = case_rule };
    { path = "x86/tests/refused/assigned-unready.kava"; step = "early-calls"; why = case_rule };
    { path = "x86/tests/kava/integer-count.kava"; step = "typing"; why = arity_rule };
    { path = "x86/tests/kava/integer-count-nested.kava"; step = "typing"; why = arity_rule };
  ]

(* Whether the program at [path], refused at [step] with [why], is listed. *)
let is_beyond ~path ~step ~why : bool =
  List.exists (fun l -> String.ends_with ~suffix:("/" ^ l.path) path && l.step = step && String.starts_with ~prefix:l.why why) listed

(* The same, for a refusal whose step its line doesn't carry (a strip
   refusal's "kava: ..." line): listed by path and text alone. *)
let is_beyond_text ~path ~why : bool = List.exists (fun l -> String.ends_with ~suffix:("/" ^ l.path) path && String.starts_with ~prefix:l.why why) listed
