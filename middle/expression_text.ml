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

let string_literal text =
  let out = Buffer.create (String.length text + 2) in
  Buffer.add_char out '"';
  String.iter
    (function
      | '"' -> Buffer.add_string out "\\\""
      | '\\' -> Buffer.add_string out "\\\\"
      | '\n' -> Buffer.add_string out "\\n"
      | byte -> Buffer.add_char out byte)
    text;
  Buffer.add_char out '"';
  Buffer.contents out

let rec number_text value =
  let is_whole : bool = Float.trunc value = value && value > -.Kava_integers.u64_bound_as_float && value < Kava_integers.u64_bound_as_float in
  if not is_whole then roc_float_text value
  else if value < 0.0 then "-" ^ number_text (-.value)
  else
    Printf.sprintf "%.0f" (Float.abs value)

let operator_spelling : Operators.binary_operator -> string = function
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

let unary_spelling : Operators.unary_operator -> string = function Not -> "!" | Negate -> "-" | Plus -> "+" | Type_of -> "typeof " | Bit_not -> "~"

let callee_text (callee : Ast.expression) : string =
  match callee with
  | Name (name, _, _) -> "a call of " ^ name
  | Member { receiver = Name (owner, (Global _ | Undeclared), _); key; _ } -> "a call of " ^ owner ^ "." ^ key
  | Member { key; _ } -> "a call of the method " ^ key
  | _ -> "a call of a function value"

let rec expression_form (e : Ast.expression) : string =
  match e with
  | Number _ -> "a number literal"
  | Text _ -> "a string literal"
  | Template _ -> "a template"
  | Boolean _ -> "a boolean literal"
  | Null -> "`null`"
  | Undefined -> "`undefined`"
  | Name (name, _, _) -> "the name " ^ name
  | Array_lit _ -> "an array literal"
  | Object_lit _ -> "an object literal"
  | Unary { operator; _ } -> "a `" ^ String.trim (unary_spelling operator) ^ "`"
  | Binary { operator; _ } -> "a `" ^ operator_spelling operator ^ "`"
  | Logical (operator, _, _) -> "a `" ^ (match operator with And -> "&&" | Or -> "||" | Nullish -> "??") ^ "`"
  | Conditional _ -> "a conditional"
  | Member { key; _ } -> "a member `." ^ key ^ "`"
  | Index _ -> "an item read"
  | Call { callee; _ } -> callee_text callee
  | Optional_member _ | Optional_index _ | Optional_call _ -> "an optional chain (`?.`)"
  | Chain inner -> expression_form inner
  | Function _ -> "a function value"
  | New (Name (name, _, _), _, _, _) -> "a `new " ^ name ^ "`"
  | New _ -> "a `new`"
  | Instance _ -> "a class instance"
  | Instance_of _ -> "an `instanceof`"
  | Written _ -> .

type 'w piece = Spelled of string | Whole of 'w Ast.source_expression | Inner of 'w Ast.source_expression | Listed of 'w Ast.source_element list | Target of 'w Ast.source_target | Write of 'w Ast.source_write

let write_pieces (w : 'w Ast.source_write) : 'w piece list =
  match w with
  | Assign { target; operator; value; _ } ->
    [ Target target;
      Spelled (match operator with Set -> " = " | Combine binary -> " " ^ operator_spelling binary ^ "= " | Logically _ -> " ??= ");
      Inner value ]
  | Update { target; step; _ } -> [ Spelled (match step with Increment -> "++" | Decrement -> "--"); Target target ]
  | Destructure _ -> [ Spelled "an expression" ]

let pieces ~(nested : 'w -> 'w Ast.source_write) (code : 'w Ast.source_expression) : 'w piece list =
  match code with
  | Number (value, _, _) -> [ Spelled (number_text value) ]
  | Text written -> [ Spelled (string_literal written) ]
  | Template _ -> [ Spelled "a template" ]
  | Boolean true -> [ Spelled "true" ]
  | Boolean false -> [ Spelled "false" ]
  | Null -> [ Spelled "null" ]
  | Undefined -> [ Spelled "undefined" ]
  | Name (name, _, _) -> [ Spelled name ]
  | Array_lit _ -> [ Spelled "[...]" ]
  | Object_lit _ -> [ Spelled "{ ... }" ]
  | Unary { operator; operand; _ } ->
    [ Spelled (unary_spelling operator); Inner operand ]
  | Binary { operator; left; right; _ } -> [ Inner left; Spelled (" " ^ operator_spelling operator ^ " "); Inner right ]
  | Logical (operator, left, right) -> [ Inner left; Spelled (match operator with And -> " && " | Or -> " || " | Nullish -> " ?? "); Inner right ]
  | Conditional (test, yes, no) -> [ Inner test; Spelled " ? "; Inner yes; Spelled " : "; Inner no ]
  | Written n -> [ Write (nested n) ]
  | Member { receiver; key; _ } -> (
    match Class_desugaring.super_method key with Some method_name -> [ Spelled ("super." ^ method_name) ] | None -> [ Inner receiver; Spelled ("." ^ key) ])
  | Index { receiver; key; _ } -> [ Inner receiver; Spelled "["; Whole key; Spelled "]" ]
  | Call { callee; arguments; _ } -> [ Inner callee; Listed arguments ]
  | New (callee, arguments, _, _) -> [ Spelled "new "; Inner callee; Listed arguments ]
  | Optional_member { receiver; key; _ } -> [ Inner receiver; Spelled ("?." ^ key) ]
  | Optional_index { receiver; key; _ } -> [ Inner receiver; Spelled "?.["; Whole key; Spelled "]" ]
  | Optional_call { callee; arguments; _ } -> [ Inner callee; Spelled "?."; Listed arguments ]
  | Chain chain -> [ Whole chain ]
  | Function _ -> [ Spelled "a function" ]
  | Instance _ | Instance_of _ -> [ Spelled "an expression" ]

let listed_pieces (items : 'w Ast.source_element list) : 'w piece list =
  let _, pieces_newest_first =
    List.fold_left
      (fun (number, newest_first) (item : 'w Ast.source_element) ->
        let newest_first = if number > 0 then Spelled ", " :: newest_first else newest_first in
        let newest_first = match item with Single value -> Whole value :: newest_first | Spread (value, _) -> Whole value :: Spelled "..." :: newest_first in
        (number + 1, newest_first))
      (0, [ Spelled "(" ]) items
  in
  List.rev (Spelled ")" :: pieces_newest_first)

let target_pieces (target : 'w Ast.source_target) : 'w piece list =
  match target with
  | To_name (name, _, _) -> [ Spelled name ]
  | To_member (value, key) -> [ Whole value; Spelled ("." ^ key) ]
  | To_index { receiver = value; key; _ } -> [ Whole value; Spelled "["; Whole key; Spelled "]" ]

let spelled ~(nested : 'w -> 'w Ast.source_write) (first : 'w piece) =
  let out = Buffer.create 64 in
  let is_assign (part : 'w Ast.source_expression) : bool = match part with Written n -> ( match nested n with Assign _ -> true | Update _ | Destructure _ -> false) | _ -> false in
  let rec spell (left : 'w piece list) =
    match left with
    | [] -> ()
    | Spelled text :: rest ->
      Buffer.add_string out text;
      spell rest
    | Whole code :: rest -> spell (List.rev_append (List.rev (pieces ~nested code)) rest)
    | Inner part :: rest when (match part with Binary _ | Logical _ | Conditional _ -> true | _ -> is_assign part) -> spell (Spelled "(" :: Whole part :: Spelled ")" :: rest)
    | Inner part :: rest -> spell (Whole part :: rest)
    | Listed items :: rest -> spell (List.rev_append (List.rev (listed_pieces items)) rest)
    | Target target :: rest -> spell (List.rev_append (List.rev (target_pieces target)) rest)
    | Write w :: rest -> spell (List.rev_append (List.rev (write_pieces w)) rest)
  in
  spell [ first ];
  Buffer.contents out

let kava_nested (n : Ast.kava) : Ast.write = match n with _ -> .

let js_nested (Ast.Nested w : Ast.js) : Ast.js_write = w

let spelling (code : Ast.expression) = spelled ~nested:kava_nested (Whole code)

let target_spelling (target : Ast.target) = spelled ~nested:kava_nested (Target target)

let write_spelling (w : Ast.write) = spelled ~nested:kava_nested (Write w)

let js_write_spelling (w : Ast.js_write) = spelled ~nested:js_nested (Write w)

let js_spelling (code : Ast.js_expression) = spelled ~nested:js_nested (Whole code)
