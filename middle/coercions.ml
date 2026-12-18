(* The implicit conversions typed code may make, and each builtin's one
   arity. Roc oracle: KavaCoercions. *)

open Builtin_table

type conversion = Concatenated | Arithmetic | Signed | Argument of argument_rule | Slot | Compared | Key | Joined

type evidence = Shaped of Kava_types.shape | Literal | A_function | Unproved

type operand = { evidence : evidence; text : unit -> string }

type spelling = Spelled of string | Unspelled

type call_given = { argument_count : int; has_spread : bool; receiver : spelling }

let is_number (shape : Kava_types.shape) : bool = match shape with Number | Whole _ -> true | _ -> false

(* The scalars whose text is short: numbers, booleans and strings; a bigint's
   text grows with its digits. *)
let has_short_text (shape : Kava_types.shape) : bool = match shape with Number | Whole _ | Boolean | Text -> true | _ -> false

(* Whether a site takes a value. The allow-list: anything unnamed is refused. *)
let takes site value =
  match (site, value) with
  | (Concatenated | Slot), Literal -> true
  | (Concatenated | Slot), Shaped shape -> has_short_text shape
  | Signed, Literal -> true
  | Signed, Shaped shape -> is_number shape
  | Argument Passed, _ -> true
  | Argument Index, Literal -> true
  | Argument Index, Shaped (Whole _) -> true
  | Argument Text, Shaped Text -> true
  | Argument Number, Literal -> true
  | Argument Number, Shaped shape -> is_number shape
  | Argument Scalar, Literal -> true
  | Argument Scalar, Shaped shape -> has_short_text shape
  | Argument Convertible, Literal -> true
  | Argument Convertible, Shaped Big -> true
  | Argument Convertible, Shaped shape -> has_short_text shape
  | Key, Literal -> true
  | Key, Shaped (Text | Whole _) -> true
  | Joined, Shaped item -> has_short_text item
  | _ -> false

let parameter_text parameter =
  match parameter with
  | Index -> "a built-in's index or count, an i32 or an i64"
  | Text -> "a built-in's text, a string"
  | Number -> "a built-in's number, which it converts to one"
  | Scalar -> "a built-in's value, which it converts to text"
  | Convertible -> "converted"
  | Passed -> "passed on"

let builtin_text builtin =
  match builtin with
  | Of_array name -> "an array's " ^ name
  | Of_text name -> "a string's " ^ name
  | Of_global name -> name
  | Of_math name -> "Math." ^ name
  | Of_object name -> "Object." ^ name

let other_text found = Printf.sprintf "but it is %s, not a number, a boolean or a string: write the field or the text you mean" (Kava_types.spelling found)

(* What to write instead, by the value's type. *)
let fix site value =
  match (site, value) with
  | Joined, Shaped (Array_of _) -> "but its items are arrays: join each row in a loop, then join the rows' texts"
  | Joined, _ -> "but its items aren't numbers, booleans or strings: build the text in a loop"
  | (Signed | Argument Number), Shaped Text -> "but it is a string: write `Number(s)` of it"
  | (Signed | Argument Number), Shaped Boolean -> "but it is a boolean: write `b ? 1 : 0` of it"
  | Argument Index, Shaped Number -> "but it is a number, which may hold a fraction: convert it, `toI64(...)`"
  | Argument Index, Shaped found -> Printf.sprintf "but it is %s: pass an i32 or an i64" (Kava_types.spelling found)
  | Argument Text, Shaped found -> Printf.sprintf "but it is %s: pass a string" (Kava_types.spelling found)
  | Key, Shaped found -> Printf.sprintf "but it is %s: key by a string or an integer" (Kava_types.spelling found)
  | (Signed | Argument Number), Shaped (Array_of _) -> "but it is an array: name the item you mean, `xs[i]`"
  | _, Shaped (Array_of _) -> "but it is an array: write `.join(\",\")` of it, or the one item you mean"
  | _, Shaped Big -> "but it is a bigint, whose text grows with its digits: write `.toString()` of it"
  | _, Shaped found -> other_text found
  | Argument Text, A_function -> "but it is a function: pass a string"
  | _, A_function -> "but it is a function: pass the value you mean"
  | _ -> "but it has no proved type: annotate where it comes from with its type"

let refusal site operand =
  let said = "`" ^ operand.text () ^ "`" in
  let place =
    match site with
    | Concatenated -> said ^ " is joined to a string by `+`, which converts it to text"
    | Slot -> said ^ " is a template's slot, which converts it to text"
    | Compared -> said ^ " is compared"
    | Arithmetic -> said ^ " is arithmetic's operand"
    | Signed -> said ^ " takes a sign, which converts it to a number"
    | Argument parameter -> said ^ " is " ^ parameter_text parameter
    | Key -> said ^ " is a computed key, which converts it to a string"
    | Joined -> said ^ " is joined, which converts each item to text"
  in
  place ^ ", " ^ fix site operand.evidence

type operand_kind = Numeric | Textual | Large | Other

let evidence_kind value : operand_kind = match value with Literal | Shaped (Number | Whole _) -> Numeric | Shaped Text -> Textual | Shaped Big -> Large | _ -> Other

(* The sites of two sides, each pair they take: a comparison two numbers or
   two strings; arithmetic two numbers or two bigints. *)
let check_pair site operands =
  let kinds = Long_lists.map (fun operand -> evidence_kind operand.evidence) operands in
  let is_taken : bool =
    match (site, kinds) with
    | Compared, ([ Numeric; Numeric ] | [ Textual; Textual ]) -> true
    | Arithmetic, ([ Numeric; Numeric ] | [ Large; Large ]) -> true
    | _ -> false
  in
  if is_taken then Ok ()
  else
    let quoted listed = String.concat " and " (Long_lists.map (fun operand -> "`" ^ operand.text () ^ "`") listed) in
    let said = quoted operands in
    let unproved = List.filter (fun operand -> operand.evidence = Unproved) operands in
    let verb = match site with Compared -> "are compared" | _ -> "are arithmetic's operands" in
    match unproved with
    | _ :: _ ->
      let owns, each = if List.length unproved = 1 then ("has", "it") else ("have", "each") in
      Error (Printf.sprintf "%s %s, but %s %s no proved type: annotate where %s comes from with its type" said verb (quoted unproved) owns each)
    | [] -> (
      match site with
      | Compared ->
        Error
          (said
         ^ " are compared, but a comparison takes two numbers or two strings: compare a number with a number, or text with text, converting one side where it comes from"
          )
      | _ ->
        Error
          (said
         ^ " are arithmetic's operands, but arithmetic takes two numbers or two bigints: convert a side where it comes from (`toNumber(...)`, `Number(s)` of a string), or annotate it with its type"
          ))

let check_operands site operands =
  match site with
  | Compared | Arithmetic -> check_pair site operands
  | _ -> (
    match List.find_opt (fun operand -> not (takes site operand.evidence)) operands with
    | Some refused -> Error (refusal site refused)
    | None -> Ok ())

(* A plain string literal: printable ASCII with no double quote and no
   backslash. *)
let is_plain text : bool = String.for_all (fun c -> c >= ' ' && c < '\127' && c <> '"' && c <> '\\') text

let receiver_spelled (receiver : Ast.expression) =
  match receiver with
  | Name (name, _, _) -> Spelled name
  | Member { receiver = Name (name, _, _); key; _ } -> Spelled (name ^ "." ^ key)
  | Text text -> if is_plain text && String.length text <= 12 then Spelled ("\"" ^ text ^ "\"") else Unspelled
  | _ -> Unspelled

let spelled_or receiver neutral = match receiver with Spelled spelled -> spelled | Unspelled -> neutral

(* The timers, which typed code may not call: they are async. *)
let is_timer builtin : bool = match builtin with Of_global ("setTimeout" | "setInterval" | "clearTimeout" | "clearInterval") -> true | _ -> false

let locale_compare_why =
  "`localeCompare` orders by the locale's collation, which the compiled backends don't have: compare the strings' code units, `a < b ? -1 : a > b ? 1 : 0`"

(* Why a call of a constant is refused: it is a number. *)
let constant_called builtin = Printf.sprintf "arity: `%s` is a number, not a function: read it as `%s`, with no call" (builtin_text builtin) (builtin_text builtin)

let parameters builtin argument_count =
  let named = builtin_text builtin in
  match signature builtin with
  | None when is_constant builtin -> Error (constant_called builtin)
  | None when is_timer builtin -> Error (Printf.sprintf "`%s`: timers run only in the playground, not in typed Kava: run the work in order (a loop) instead" named)
  | None when builtin = Of_text "localeCompare" -> Error locale_compare_why
  | None when builtin = Of_global "polygon" ->
    Error "`polygon` takes an array of [x, y] arrays, which the type rules don't type for the canvas host yet: draw the polygon from untyped code, or as lines"
  | None when builtin = Of_global "onClick" || builtin = Of_global "onCollect" ->
    Error (Printf.sprintf "`%s` takes a function the canvas host calls later, which typed code can't hand to the host: call `%s` from untyped code" named named)
  | None -> Error (Printf.sprintf "kava doesn't know `%s`'s types yet: write what it does with the built-ins it knows, or out of typed code" named)
  | Some fixed -> Ok (List.filteri (fun i _ -> i < argument_count) fixed)

(* What to write instead of a call of another count, naming its receiver as
   the call spells it (`xs` for an array, `s` for a string where it can't). *)
let arity_fix builtin receiver =
  let neutral = match builtin with Of_array _ -> "xs" | Of_text _ -> "s" | _ -> "v" in
  let name = spelled_or receiver neutral in
  match builtin with
  | Of_array "reduce" -> "pass the function and the initial value, `reduce(f, initial)`"
  | Of_text "padStart" -> "pass the width and the fill, `padStart(n, \" \")`"
  | Of_text "padEnd" -> "pass the width and the fill, `padEnd(n, \" \")`"
  | Of_text "substring" -> Printf.sprintf "pass both ends, `substring(start, %s.length)`" name
  | Of_text "startsWith" -> Printf.sprintf "test at a position with `indexOfFrom(%s, t, start) === start`" name
  | Of_text "endsWith" -> Printf.sprintf "test before a position with `%s.slice(0, end).endsWith(t)`" name
  | Of_text "lastIndexOf" -> Printf.sprintf "search back with `%s.slice(0, from + t.length).lastIndexOf(t)`" name
  | Of_array "lastIndexOf" -> "search back from a position with a loop"
  | Of_text "concat" -> "concatenate one string a call, or with `+`, `a + b + c`"
  | Of_text "toString" ->
    "a string is its own text, so drop the argument; a number's text in a radix, `n.toString(16)`, is read in typed code, where `n`'s type says it is a number"
  | Of_array "push" -> "push one value a call, a loop for many"
  | Of_array "unshift" -> "unshift one value a call, a loop for many"
  | Of_array "sort" -> "kava's sort wants a comparator, written at the call"
  | Of_array "concat" -> Printf.sprintf "concatenate one array a call, `%s.concat(ys)`" name
  | Of_array "fill" -> "fill the whole array with one value, `fill(v)`, or a part with a loop"
  | Of_array "splice" -> "pass the start and the count to remove; insert into a new array"
  | Of_math "max" -> "compare two at a time, `Math.max(a, Math.max(b, c))`"
  | Of_math "min" -> "compare two at a time, `Math.min(a, Math.min(b, c))`"
  | Of_global "parseInt" -> "pass the text and its radix, `parseInt(s, 10)`"
  | Of_global "stroke" -> "pass the color, and the width if it isn't 1, `stroke(c, w)`"
  | Of_global "text" -> "pass the words and the place, and the size if it isn't 16, `text(s, x, y, size)`"
  | Of_array "slice" -> Printf.sprintf "pass both ends, `slice(start, %s.length)`, or copy with `[...%s]`" name name
  | Of_text "slice" -> Printf.sprintf "pass both ends, `slice(start, %s.length)`" name
  | Of_text "split" -> Printf.sprintf "split on the separator alone, and keep the first parts, `%s.split(sep).slice(0, n)`" name
  | Of_array "join" -> "pass the separator, `join(\",\")`"
  | Of_array "indexOf" -> "search from a position with a loop"
  | Of_text "indexOf" -> Printf.sprintf "search from a position with `indexOfFrom(%s, t, start)`" name
  | Of_array "includes" -> "search from a position with a loop"
  | Of_text "includes" -> Printf.sprintf "search from a position with `indexOfFrom(%s, t, start) >= 0`" name
  | _ -> ( match signature builtin with Some [] -> "call it with none" | _ -> "pass exactly those")

(* What to write instead, for a method of a receiver of no proved kind,
   held by a name an array and a string share: a fix right for both. *)
let shared_fix method_name receiver =
  let name = spelled_or receiver "v" in
  match method_name with
  | "slice" -> Printf.sprintf "pass both ends, `slice(start, %s.length)`, or copy an array with `[...%s]`" name name
  | "indexOf" -> Printf.sprintf "search a string from a position with `indexOfFrom(%s, t, start)`, an array with a loop" name
  | "includes" -> Printf.sprintf "search a string from a position with `indexOfFrom(%s, t, start) >= 0`, an array with a loop" name
  | "concat" -> Printf.sprintf "concatenate one array a call, `%s.concat(ys)`, and strings with `+`" name
  | _ ->
    let of_array = arity_fix (Of_array method_name) receiver and of_text = arity_fix (Of_text method_name) receiver in
    if of_array = of_text then of_array else Printf.sprintf "for an array, %s; for a string, %s" of_array of_text

(* Why a call doesn't pass the [wanted] count of the built-in [named], or
   nothing; the refusal's kind, `arity:`, is said here. *)
let count_fault ?(optional = 0) ~named ~wanted ~instead given =
  let noun = if wanted = 1 then "argument" else "arguments" in
  let fewest = wanted - optional in
  let wanted_said =
    if wanted = 0 then "no arguments"
    else if optional = 0 then Printf.sprintf "exactly %d %s" wanted noun
    else if optional = 1 then Printf.sprintf "%d or %d arguments" fewest wanted
    else Printf.sprintf "from %d to %d arguments" fewest wanted
  in
  let said = Printf.sprintf "arity: `%s` takes %s" named wanted_said in
  if given.has_spread then Error (Printf.sprintf "%s, and a spread passes any number: %s" said instead)
  else if given.argument_count < fewest || given.argument_count > wanted then Error (Printf.sprintf "%s, and is given %d: %s" said given.argument_count instead)
  else Ok ()

let arity_fault builtin given =
  match signature builtin with
  | None when is_constant builtin -> Error (constant_called builtin)
  | None -> Ok ()
  | Some fixed -> count_fault ~optional:(optional_count builtin) ~named:(builtin_text builtin) ~wanted:(List.length fixed) ~instead:(arity_fix builtin given.receiver) given

let method_arity_fault method_name given =
  match (signature (Of_array method_name), signature (Of_text method_name)) with
  | Some _, None -> arity_fault (Of_array method_name) given
  | None, Some _ -> arity_fault (Of_text method_name) given
  | Some of_array, Some of_text when List.length of_array = List.length of_text ->
    count_fault ~named:("an array's or a string's " ^ method_name) ~wanted:(List.length of_array) ~instead:(shared_fix method_name given.receiver) given
  | _ -> Ok ()
