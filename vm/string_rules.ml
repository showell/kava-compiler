(* Cut over from the transpiler's output for js/roc/StringRules.roc at commit
   f7166ccb; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). *)

open Roc

type side = Pad_start | Pad_end

type ascii_trimmed_at_argument = 
(* port-suspect 2 anonymous-union-type: named for the union ascii_trimmed_at takes as argument (Roc line 338) *)
Start | End | Both

type text_method_of_limited_unlimited = 
(* port-suspect 2 anonymous-union-type: named for the union text_method_of builds (Roc line 214) *)
int option

(* The methods the VM runs on ASCII text alone: JavaScript's case mapping
   of other text is Unicode's, which the VM doesn't have. *)
let ascii_only_methods : Rstr.t Rlist.t = (Rlist.of_list [ "toUpperCase"; "toLowerCase" ])

let is_empty_text_first (arguments : Builtin_arguments.t) : bool =
(match (Builtin_arguments.text_at arguments 0) with
| Some (text) -> ((Text_value.is_empty (text)))
| None -> (false))

let numbered_arguments (name : Rstr.t) : int Rlist.t =
(match name with
| ("charAt" | "charCodeAt" | "at") -> ((Rlist.of_list [ 0 ]))
| ("slice" | "substring") -> ((Rlist.of_list [ 0; 1 ]))
| ("indexOf" | "includes") -> ((Rlist.of_list [ 1 ]))
| _ -> (Rlist.empty))

let is_space_byte (byte : int) : bool =
  byte = 32 (* ' ' *) || byte = 9 (* '\t' *) || byte = 10 (* '\n' *) || byte = 13 (* '\r' *) || byte = 11 || byte = 12

(* The text with its white space taken off the ends asked for: ASCII text's
   in place; other text's by JavaScript's set (vm/string_to_number.mli). *)
let ascii_trimmed_at (text : Text_value.t) (ends : ascii_trimmed_at_argument) : Text_value.t =
  if not (Text_value.is_ascii text) then
    Text_value.of_string (String_to_number.trimmed_ends (Text_value.to_string text) ~trim_start:(ends <> End) ~trim_end:(ends <> Start))
  else
  let length = Text_value.length_in_bytes text in
  let rec first_kept i = if ends <> End && i < length && is_space_byte (Text_value.byte_at text i) then first_kept (i + 1) else i in
  let start = first_kept 0 in
  let rec end_kept i = if ends <> Start && i > start && is_space_byte (Text_value.byte_at text (i - 1)) then end_kept (i - 1) else i in
  let stop = end_kept length in
  Text_value.sub text ~start_byte:start ~length_in_bytes:(stop - start)

let clamped_index (subject : Heap.value) (count : int) : int =
(match subject with
| Heap.Number (x) -> ((if (((F64.is_nan (x))) || ((F64.is_lte (x) (0.0)))) then (begin
0
end)
else ((if (F64.is_gte (x) ((U64.to_f64 (count)))) then (begin
count
end)
else (begin

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 313) *)
(match (F64.to_u64_try ((F64.div_trunc_by (x) (1.0)))) with Ok value -> value | Error _ -> 0)
end)))))
| _ -> (0))

(* A byte index found, as JavaScript's number: its UTF-16 index, or -1. *)
let index_number (text : Text_value.t) (found : int option) : float =
  match found with Some byte_index -> float_of_int (Text_value.unit_of_byte text byte_index) | None -> -1.0

let text_padded (machine : Value_rules.machine) (text_value : Text_value.t) (arguments : Builtin_arguments.t) (side : side) (site : Lexer.source_position) : Value_rules.got =
begin
(* A fill left out pads with a space; an undefined one is refused, as
   the Roc refuses it. *)
let fill_given = (if not (Builtin_arguments.is_given arguments 1) then Some ((Text_value.of_ascii_byte (32 (* ' ' *))))
else Builtin_arguments.text_at arguments 1) in
(match ((Builtin_arguments.at arguments 0), fill_given) with
| (Heap.Number (wanted), Some (pad_value)) when (((Text_value.is_ascii (text_value))) && ((((Text_value.is_ascii (pad_value))) && ((((F64.is_eq ((F64.div_trunc_by (wanted) (1.0))) (wanted))) && ((F64.is_lt (wanted) (100000000.0)))))))) -> (begin
let text = (Text_value.to_string (text_value)) in
let pad_text = (Text_value.to_string (pad_value)) in
let count = (Rstr.count_utf8_bytes (text)) in
let target = (if (F64.is_lt (wanted) (0.0)) then (begin
0
end)
else (begin

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 400) *)
(match (F64.to_u64_try (wanted)) with Ok value -> value | Error _ -> 0)
end)) in
(if (((U64.is_lte (target) (count))) || ((Rstr.is_empty (pad_text)))) then (begin
({ machine = machine; value = Heap.Text ((Text_value.of_string (text))) } : Value_rules.got)
end)
else (begin
let need = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 405) *)
(U64.minus (target) (count)) in
let fill_bytes = (Rstr.to_utf8 (pad_text)) in
let copies = (U64.plus ((U64.div_trunc_by (need) ((Rlist.len (fill_bytes))))) (1)) in
let pad = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 408) *)
(match (Rstr.from_utf8 ((Rlist.sublist ((Rstr.to_utf8 ((Rstr.repeat (pad_text) (copies))))) ~start:(0) ~len:(need)))) with Ok value -> value | Error _ -> (Crash.crash "StringRules.text_padded: an ASCII cut")) in
(match side with
| Pad_start -> (({ machine = machine; value = Heap.Text ((Text_value.of_string ((Rstr.concat (pad) (text))))) } : Value_rules.got))
| Pad_end -> (({ machine = machine; value = Heap.Text ((Text_value.of_string ((Rstr.concat (text) (pad))))) } : Value_rules.got)))
end))
end)
| _ -> ((Value_rules.fault_got (machine) (("unsupported: `padStart` or `padEnd` other than to a whole length with ASCII text" ^ ((Value_rules.line_note (site))))))))
end

(* The text with the first occurrence of [phrase] replaced. *)
let text_replaced_once (text : Rstr.t) (phrase : Rstr.t) (replacement : Rstr.t) : Rstr.t =
  match Rstr.find text phrase 0 with
  | None -> text
  | Some at ->
    let after = at + String.length phrase in
    String.sub text 0 at ^ replacement ^ String.sub text after (String.length text - after)

(* A string method called on [text]. Reads, slices, searches and trims work
   on the value's bytes in place (Text_value); the methods that make a new
   text from the whole (replace, case, repeat, split by a phrase) take its
   string, the method's own order of cost. *)
let text_method_of (machine : Value_rules.machine) (text : Text_value.t) (name : Rstr.t) (arguments : Builtin_arguments.t) (site : Lexer.source_position) : Value_rules.got =
  let text_argument position = Builtin_arguments.text_at arguments position in
  let argument position = Builtin_arguments.at arguments position in
  (* Positions are UTF-16 units, JavaScript's (Text_value's unit index). *)
  let count = Text_value.length_in_utf16_units text in
  let place_of given =
    match given with
    | Heap.Number x ->
      if F64.is_nan x || (F64.is_gt x (-1.0) && F64.is_lt x 1.0) then Some 0
      else if F64.is_lt x 0.0 || F64.is_gte x (U64.to_f64 count) then None
      else Some (match F64.to_u64_try (F64.div_trunc_by x 1.0) with Ok value -> value | Error _ -> count)
    | _ -> Some 0
  in
  let got value : Value_rules.got = { machine; value } in
  let refused why = Value_rules.fault_got machine (why ^ Value_rules.line_note site) in
  let made (s : Rstr.t) = got (Heap.Text (Text_value.of_string s)) in
  let units_got first last =
    if last <= first then got (Heap.Text Text_value.empty)
    else match Value_rules.units_sliced text ~first ~last with Ok value -> got value | Error why -> refused why
  in
  let flat = Text_value.to_string in
  match name with
  | "charAt" -> (
    match place_of (argument 0) with
    | Some position -> (
      let found = Value_rules.char_at machine text position site in
      match found.value with Heap.Undefined -> { found with value = Heap.Text Text_value.empty } | _ -> found)
    | None -> got (Heap.Text Text_value.empty))
  | "charCodeAt" -> (
    match place_of (argument 0) with
    | Some position when position < count -> got (Heap.Number (float_of_int (Text_value.code_unit_at text position)))
    | _ -> got (Heap.Number (F64.div_by 0.0 0.0)))
  | "slice" ->
    units_got (Value_rules.relative_index (argument 0) count 0) (Value_rules.relative_index (argument 1) count count)
  | "substring" ->
    let clamp subject otherwise =
      match subject with
      | Heap.Number x ->
        if F64.is_nan x || F64.is_lt x 0.0 then 0
        else if F64.is_gte x (U64.to_f64 count) then count
        else (match F64.to_u64_try (F64.div_trunc_by x 1.0) with Ok value -> value | Error _ -> 0)
      | _ -> otherwise
    in
    let one_end = clamp (argument 0) 0 in
    let other_end = clamp (argument 1) count in
    units_got (min one_end other_end) (max one_end other_end)
  | "indexOf" -> (
    match text_argument 0 with
    | Some phrase ->
      let from = clamped_index (argument 1) count in
      (* The empty phrase is found where the search starts, a pair's low
         half too. *)
      if Text_value.is_empty phrase then got (Heap.Number (float_of_int from))
      else
        let from_byte = Text_value.byte_at_or_after_unit text from in
        got (Heap.Number (index_number text (Text_value.byte_index_from text ~phrase ~from_byte)))
    | None -> refused "unsupported: `indexOf` of anything but a string")
  | "lastIndexOf" -> (
    match (text_argument 0, Builtin_arguments.count arguments) with
    | Some phrase, 1 -> got (Heap.Number (index_number text (Text_value.last_byte_index text ~phrase)))
    | _ -> refused "unsupported: `lastIndexOf` of anything but a string, or from a position")
  | "includes" -> (
    match text_argument 0 with
    | Some phrase ->
      let from_byte = Text_value.byte_at_or_after_unit text (clamped_index (argument 1) count) in
      got (Heap.Boolean (Text_value.byte_index_from text ~phrase ~from_byte <> None))
    | None -> refused "unsupported: `includes` of anything but a string")
  | "startsWith" -> (
    match (text_argument 0, Builtin_arguments.count arguments) with
    | Some prefix, 1 -> got (Heap.Boolean (Text_value.starts_with text ~prefix))
    | _ -> refused "unsupported: `startsWith` of anything but a string, or from a position")
  | "endsWith" -> (
    match (text_argument 0, Builtin_arguments.count arguments) with
    | Some suffix, 1 -> got (Heap.Boolean (Text_value.ends_with text ~suffix))
    | _ -> refused "unsupported: `endsWith` of anything but a string, or to a position")
  | "at" -> (
    match Value_rules.at_index (argument 0) count with
    | Ok position -> units_got position (position + 1)
    | Error Value_rules.Out_of_range -> got Heap.Undefined)
  | "trimStart" -> got (Heap.Text (ascii_trimmed_at text Start))
  | "trimEnd" -> got (Heap.Text (ascii_trimmed_at text End))
  | "trim" -> got (Heap.Text (ascii_trimmed_at text Both))
  | "replace" | "replaceAll" -> (
    match (text_argument 0, text_argument 1) with
    | Some phrase, Some replacement
      when (not (Rstr.contains (flat replacement) "$")) && (Rstr.is_eq name "replace" || not (Text_value.is_empty phrase)) ->
      let phrase = flat phrase and replacement = flat replacement in
      if Rstr.is_eq name "replaceAll" then made (Rstr.join_with (Rstr.split_on (flat text) phrase) replacement)
      else made (text_replaced_once (flat text) phrase replacement)
    | _ -> refused ("unsupported: `" ^ name ^ "` but of a string by a string without `$`, or `replaceAll` of the empty string"))
  | "toUpperCase" -> made (Rstr.with_ascii_uppercased (flat text))
  | "toLowerCase" -> made (Rstr.with_ascii_lowercased (flat text))
  | "repeat" -> (
    match Builtin_arguments.at arguments 0 with
    | Heap.Number times
      when F64.is_gte times 0.0 && F64.is_eq (F64.div_trunc_by times 1.0) times && F64.is_lt times 100000000.0 ->
      made (Rstr.repeat (flat text) (match F64.to_u64_try times with Ok value -> value | Error _ -> 0))
    | _ -> refused "unsupported: `repeat` of anything but a whole number of times")
  | "split" -> (
    let limit =
      match Builtin_arguments.at arguments 1 with
      | Heap.Number most ->
        (* JavaScript reads the limit as ToUint32 (2^32 is 0, -1 is 2^32 - 1,
           1.5 is 1); the count of pieces is under every int, so a limit past
           the target's int stands for all of them. *)
        Some (Some (Inspect.position_of_index (Js_word.unsigned_of_word (Js_word.word_of most))))
      | Heap.Undefined -> Some None
      | _ -> None
    in
    let pieces =
      match text_argument 0 with
      | Some phrase when Text_value.is_empty phrase -> Some (Text_value.characters text)
      | Some phrase -> Some (Rlist.map (Rstr.split_on (flat text) (flat phrase)) Text_value.of_string)
      | None -> None
    in
    let texts all = Heap.array_of (Rlist.map all (fun piece -> Heap.Text piece)) in
    match (pieces, limit) with
    | Some all, Some None -> Value_rules.alloc machine (texts all)
    | Some all, Some (Some most) -> Value_rules.alloc machine (texts (Rlist.take_first all most))
    | _ -> refused "unsupported: `split` by anything but a string, or to a limit that is not a whole number")
  | "padStart" -> text_padded machine text arguments Pad_start site
  | "padEnd" -> text_padded machine text arguments Pad_end site
  | "concat" ->
    (* Each argument's text appended in turn; the last refusal, if any, is
       the fault, as the Roc's loop keeps it. *)
    let out = ref text in
    let why' = ref "" in
    Rlist.iter (Builtin_arguments.to_values arguments) (fun argument ->
        match Value_rules.text_of (machine : Value_rules.machine).store argument with
        | Ok phrase -> out := Text_value.appended !out (Text_value.of_string phrase)
        | Error (Run_status.Unsupported why) -> why' := why);
    if Rstr.is_eq !why' "" then got (Heap.Text !out) else Value_rules.fault_got machine (!why' ^ Value_rules.line_note site)
  | _ -> refused ("unsupported: the string method `" ^ name ^ "`")

let text_method (machine : Value_rules.machine) (text : Text_value.t) (name : Rstr.t) (arguments : Builtin_arguments.t) (site : Lexer.source_position) : Value_rules.got =
  if Rlist.contains ~eq:Rstr.is_eq ascii_only_methods name && not (Text_value.is_ascii text) then
    Value_rules.fault_got machine ("unsupported: `" ^ name ^ "` on a string with non-ASCII text" ^ Value_rules.line_note site)
  else if Rstr.is_eq name "split" && is_empty_text_first arguments && Text_value.has_pairs text then
    (* Into units, JavaScript would split a pair into its two halves. *)
    Value_rules.fault_got machine ("unsupported: `split` into characters of a string with a character past U+FFFF" ^ Value_rules.line_note site)
  else
    match Value_rules.numbered_places arguments (numbered_arguments name) with
    | Some numbered -> text_method_of machine text name numbered site
    | None -> Value_rules.fault_got machine (Value_rules.unnumbered_why name site)
