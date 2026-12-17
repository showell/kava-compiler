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

(* The Roc's refusal texts kava words differently, by the owner's call,
   each with the programs whose oracles print it: an allow-list by path
   and text. The compares read these programs' oracles (`.proved`,
   `.strip.refusal`, `.checked.refusal`) through [as_held], which puts
   kava's words in place of the Roc's, so the oracles themselves stay the
   Roc's.

   - The i64-to-number reason (Steve, 12-17): kava holds an i64 to
     ±(2^53 - 1), so "an i64 can exceed 2^53" is no longer true; the
     conversion is still written out, and the text says why. The kava
     words are Typing_texts.i64_to_number_why itself, one constant.

   A listed program's oracle that lacks the Roc's text is a stale entry,
   and [as_held] fails on it, naming the program. *)

type reworded = { programs : string list; roc : string; kava : string }

let reworded =
  [
    { programs =
        [ "kava/tests/refused/type-i64-number.kava"; "kava/tests/refused/type-mixed.kava"; "kava/tests/refused/type-comparison-mixed.kava";
          "kava/tests/refused/type-math-i64.kava"; "wasm/tests/refused/loop-bound-number-length.kava" ];
      roc = "an i64 can exceed 2^53, where a number may round it";
      kava = Middle.Typing_texts.i64_to_number_why };
  ]

(* [text] with every literal [roc] replaced by [kava], and how many. *)
let replaced ~roc ~kava text =
  let roc_length = String.length roc and length = String.length text in
  let out = Buffer.create length and count = ref 0 in
  let rec from i =
    if i > length - roc_length then Buffer.add_substring out text i (length - i)
    else if String.sub text i roc_length = roc then (incr count; Buffer.add_string out kava; from (i + roc_length))
    else (Buffer.add_char out text.[i]; from (i + 1))
  in
  from 0;
  (Buffer.contents out, !count)

(* The oracle [text] of the program at [path], with kava's words in place
   of each Roc text [reworded] lists for it; any other program's unchanged. *)
let as_held ~path text : string =
  List.fold_left
    (fun text r ->
      if List.exists (fun p -> String.ends_with ~suffix:("/" ^ p) path) r.programs then
        match replaced ~roc:r.roc ~kava:r.kava text with
        | _, 0 -> failwith (Printf.sprintf "Beyond_roc.reworded: %s is listed, and its oracle lacks the Roc's text %S: a stale entry" path r.roc)
        | held, _ -> held
      else text)
    text reworded

(* Whether the program at [path], refused at [step] with [why], is listed. *)
let is_beyond ~path ~step ~why : bool =
  List.exists (fun l -> String.ends_with ~suffix:("/" ^ l.path) path && l.step = step && String.starts_with ~prefix:l.why why) listed

(* The same, for a refusal whose step its line doesn't carry (a strip
   refusal's "kava: ..." line): listed by path and text alone. *)
let is_beyond_text ~path ~why : bool = List.exists (fun l -> String.ends_with ~suffix:("/" ^ l.path) path && String.starts_with ~prefix:l.why why) listed
