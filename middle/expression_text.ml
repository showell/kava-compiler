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

let rec add out (code : Ast.expression) =
  let text s = Buffer.add_string out s in
  match code with
  | Number (value, _) -> text (number_text value)
  | Text written -> text (Check_texts.string_literal written)
  | Template _ -> text "a template"
  | Boolean true -> text "true"
  | Boolean false -> text "false"
  | Null -> text "null"
  | Undefined -> text "undefined"
  | Name (name, _, _) -> text name
  | Array_lit _ -> text "[...]"
  | Object_lit _ -> text "{ ... }"
  | Unary { operator; operand; _ } ->
    text (match operator with Not -> "!" | Negate -> "-" | Plus -> "+" | Type_of -> "typeof " | Bit_not -> "~");
    add_inner out operand
  | Binary { operator; left; right; _ } ->
    add_inner out left;
    text (" " ^ operator_spelling operator ^ " ");
    add_inner out right
  | Logical (operator, left, right) ->
    add_inner out left;
    text (match operator with And -> " && " | Or -> " || " | Nullish -> " ?? ");
    add_inner out right
  | Conditional (test, yes, no) ->
    add_inner out test;
    text " ? ";
    add_inner out yes;
    text " : ";
    add_inner out no
  | Assign { target; operator; value; _ } ->
    add_target out target;
    (* The Roc spells every logical assignment `??=`, `&&=` and `||=` too. *)
    text (match operator with Set -> " = " | Combine binary -> " " ^ operator_spelling binary ^ "= " | Logically _ -> " ??= ");
    add_inner out value
  | Update { target; step; fixity = Prefix; _ } ->
    text (match step with Increment -> "++" | Decrement -> "--");
    add_target out target
  | Update { target; step; fixity = Postfix; _ } ->
    add_target out target;
    text (match step with Increment -> "++" | Decrement -> "--")
  | Member { receiver; key; _ } ->
    add_inner out receiver;
    text ("." ^ key)
  | Index { receiver; key; _ } ->
    add_inner out receiver;
    text "[";
    add out key;
    text "]"
  | Call { callee; arguments; _ } ->
    add_inner out callee;
    add_listed out arguments
  | New (callee, arguments, _) ->
    text "new ";
    add_inner out callee;
    add_listed out arguments
  | Optional_member { receiver; key; _ } ->
    add_inner out receiver;
    text ("?." ^ key)
  | Optional_index { receiver; key; _ } ->
    add_inner out receiver;
    text "?.[";
    add out key;
    text "]"
  | Optional_call { callee; arguments; _ } ->
    add_inner out callee;
    text "?.";
    add_listed out arguments
  | Chain chain -> add out chain
  | Function _ -> text "a function"
  | Destructure _ | Instance _ | Instance_of _ -> text "an expression"

(* A part inside a larger expression: parenthesized when it is a binary,
   logical, conditional or assignment expression. *)
and add_inner out (part : Ast.expression) =
  match part with
  | Binary _ | Logical _ | Conditional _ | Assign _ ->
    Buffer.add_char out '(';
    add out part;
    Buffer.add_char out ')'
  | _ -> add out part

and add_listed out (items : Ast.element list) =
  Buffer.add_char out '(';
  List.iteri
    (fun i (item : Ast.element) ->
      if i > 0 then Buffer.add_string out ", ";
      match item with
      | Single value -> add out value
      | Spread (value, _) ->
        Buffer.add_string out "...";
        add out value)
    items;
  Buffer.add_char out ')'

and add_target out (target : Ast.target) =
  match target with
  | To_name (name, _, _) -> Buffer.add_string out name
  | To_member (value, key) ->
    add out value;
    Buffer.add_string out ("." ^ key)
  | To_index (value, key) ->
    add out value;
    Buffer.add_char out '[';
    add out key;
    Buffer.add_char out ']'

let spelling code =
  let out = Buffer.create 64 in
  add out code;
  Buffer.contents out
