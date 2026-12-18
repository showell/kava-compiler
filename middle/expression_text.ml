(* An expression as a message names it. Roc oracle: KavaTypingSyntax.text_of. *)

(* Roc's F64.to_str: the shortest digits that read back (Number_text's, the
   one home of those), plain when the point falls 16 places in or 3 out at
   most, else in exponent form; `nan`, `inf` and `-inf`. It is not
   Number_text.number_text, which lays the digits out as JavaScript does
   (`1e+21`, `NaN`), and the Roc's messages spell numbers this way. *)
let roc_float_text value =
  if Float.is_nan value then "nan"
  else if value = Float.infinity then "inf"
  else if value = Float.neg_infinity then "-inf"
  else if value = 0.0 then if Float.sign_bit value then "-0" else "0"
  else
    let sign = if value < 0.0 then "-" else "" in
    let { Number_text.digits; point } = Number_text.significant_digits (Float.abs value) in
    let count = String.length digits in
    let body =
      if point > 16 || point <= -4 then
        let mantissa = if count = 1 then digits else String.sub digits 0 1 ^ "." ^ String.sub digits 1 (count - 1) in
        mantissa ^ "e" ^ string_of_int (point - 1)
      else if point <= 0 then "0." ^ String.make (-point) '0' ^ digits
      else if point >= count then digits ^ String.make (point - count) '0'
      else String.sub digits 0 point ^ "." ^ String.sub digits point (count - point)
    in
    sign ^ body

let rec number_text value =
  let is_whole : bool = Float.trunc value = value && value > -.Kava_integers.u64_bound_as_float && value < Kava_integers.u64_bound_as_float in
  if not is_whole then roc_float_text value
  else if value < 0.0 then "-" ^ number_text (-.value)
  else (* every digit of a whole double; -0 prints as 0, as the Roc's U64 does *)
    Printf.sprintf "%.0f" (Float.abs value)

let operator_spelling : Ast.binary_operator -> string = function
  | Add -> "+"
  | Subtract -> "-"
  | Multiply -> "*"
  | Divide -> "/"
  | Remainder -> "%"
  | Power -> "**"
  | Strict_equal -> "==="
  | Strict_not_equal -> "!=="
  | Less -> "<"
  | Less_or_equal -> "<="
  | Greater -> ">"
  | Greater_or_equal -> ">="
  | Bit_and -> "&"
  | Bit_or -> "|"
  | Bit_exclusive_or -> "^"
  | Shift_left -> "<<"
  | Shift_right -> ">>"
  | Shift_right_unsigned -> ">>>"

(* What is left to spell, in order: text as written, an expression, an
   expression inside a larger one (parenthesized when it is a binary,
   logical, conditional or assignment expression), an argument list, an
   assignment's target. *)
type piece = Written of string | Whole of Ast.expression | Inner of Ast.expression | Listed of Ast.element list | Target of Ast.target

(* An expression's pieces, one level down. *)
let pieces (code : Ast.expression) : piece list =
  match code with
  | Number (value, _, _) -> [ Written (number_text value) ]
  | Text written -> [ Written (Check_texts.string_literal written) ]
  | Template _ -> [ Written "a template" ]
  | Boolean true -> [ Written "true" ]
  | Boolean false -> [ Written "false" ]
  | Null -> [ Written "null" ]
  | Undefined -> [ Written "undefined" ]
  | Name (name, _, _) -> [ Written name ]
  | Array_lit _ -> [ Written "[...]" ]
  | Object_lit _ -> [ Written "{ ... }" ]
  | Unary { operator; operand; _ } ->
    [ Written (match operator with Not -> "!" | Negate -> "-" | Plus -> "+" | Type_of -> "typeof " | Bit_not -> "~"); Inner operand ]
  | Binary { operator; left; right; _ } -> [ Inner left; Written (" " ^ operator_spelling operator ^ " "); Inner right ]
  | Logical (operator, left, right) -> [ Inner left; Written (match operator with And -> " && " | Or -> " || " | Nullish -> " ?? "); Inner right ]
  | Conditional (test, yes, no) -> [ Inner test; Written " ? "; Inner yes; Written " : "; Inner no ]
  | Assign { target; operator; value; _ } ->
    (* The Roc spells every logical assignment `??=`, `&&=` and `||=` too. *)
    [ Target target;
      Written (match operator with Set -> " = " | Combine binary -> " " ^ operator_spelling binary ^ "= " | Logically _ -> " ??= ");
      Inner value ]
  | Update { target; step; fixity = Prefix; _ } -> [ Written (match step with Increment -> "++" | Decrement -> "--"); Target target ]
  | Update { target; step; fixity = Postfix; _ } -> [ Target target; Written (match step with Increment -> "++" | Decrement -> "--") ]
  | Member { receiver; key; _ } -> (
    match Class_desugaring.super_method key with Some method_name -> [ Written ("super." ^ method_name) ] | None -> [ Inner receiver; Written ("." ^ key) ])
  | Index { receiver; key; _ } -> [ Inner receiver; Written "["; Whole key; Written "]" ]
  | Call { callee; arguments; _ } -> [ Inner callee; Listed arguments ]
  | New (callee, arguments, _) -> [ Written "new "; Inner callee; Listed arguments ]
  | Optional_member { receiver; key; _ } -> [ Inner receiver; Written ("?." ^ key) ]
  | Optional_index { receiver; key; _ } -> [ Inner receiver; Written "?.["; Whole key; Written "]" ]
  | Optional_call { callee; arguments; _ } -> [ Inner callee; Written "?."; Listed arguments ]
  | Chain chain -> [ Whole chain ]
  | Function _ -> [ Written "a function" ]
  | Destructure _ | Instance _ | Instance_of _ -> [ Written "an expression" ]

(* An argument list's pieces: `(a, ...b)`. *)
let listed_pieces (items : Ast.element list) : piece list =
  let _, pieces_newest_first =
    List.fold_left
      (fun (number, newest_first) (item : Ast.element) ->
        let newest_first = if number > 0 then Written ", " :: newest_first else newest_first in
        let newest_first = match item with Single value -> Whole value :: newest_first | Spread (value, _) -> Whole value :: Written "..." :: newest_first in
        (number + 1, newest_first))
      (0, [ Written "(" ]) items
  in
  List.rev (Written ")" :: pieces_newest_first)

let target_pieces (target : Ast.target) : piece list =
  match target with
  | To_name (name, _, _) -> [ Written name ]
  | To_member (value, key) -> [ Whole value; Written ("." ^ key) ]
  | To_index { receiver = value; key; _ } -> [ Whole value; Written "["; Whole key; Written "]" ]

(* The pieces spelled by a loop over what is left, so a chain as long as
   the program never deepens the stack. *)
let spelled first =
  let out = Buffer.create 64 in
  let rec spell (left : piece list) =
    match left with
    | [] -> ()
    | Written text :: rest ->
      Buffer.add_string out text;
      spell rest
    | Whole code :: rest -> spell (List.rev_append (List.rev (pieces code)) rest)
    | Inner (Binary _ | Logical _ | Conditional _ | Assign _ as part) :: rest -> spell (Written "(" :: Whole part :: Written ")" :: rest)
    | Inner part :: rest -> spell (Whole part :: rest)
    | Listed items :: rest -> spell (List.rev_append (List.rev (listed_pieces items)) rest)
    | Target target :: rest -> spell (List.rev_append (List.rev (target_pieces target)) rest)
  in
  spell [ first ];
  Buffer.contents out

let spelling code = spelled (Whole code)

let target_spelling target = spelled (Target target)
