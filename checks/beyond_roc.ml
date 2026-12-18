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

type reworded = { programs : string list; roc : string; kava : string }

let reworded =
  [
    { programs =
        [ "kava/tests/refused/type-i64-number.kava"; "kava/tests/refused/type-mixed.kava"; "kava/tests/refused/type-comparison-mixed.kava";
          "kava/tests/refused/type-math-i64.kava"; "wasm/tests/refused/loop-bound-number-length.kava" ];
      roc = "an i64 can exceed 2^53, where a number may round it";
      kava = Middle.Typing_texts.i64_to_number_why };
  ]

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

let as_held ~path text : string =
  List.fold_left
    (fun text r ->
      if List.exists (fun p -> String.ends_with ~suffix:("/" ^ p) path) r.programs then
        match replaced ~roc:r.roc ~kava:r.kava text with
        | _, 0 -> failwith (Printf.sprintf "Beyond_roc.reworded: %s is listed, and its oracle lacks the Roc's text %S: a stale entry" path r.roc)
        | held, _ -> held
      else text)
    text reworded

let is_beyond ~path ~step ~why : bool =
  List.exists (fun l -> String.ends_with ~suffix:("/" ^ l.path) path && l.step = step && String.starts_with ~prefix:l.why why) listed

let is_beyond_text ~path ~why : bool = List.exists (fun l -> String.ends_with ~suffix:("/" ^ l.path) path && String.starts_with ~prefix:l.why why) listed
