type owner = Array | String | Map | Set

type measure = Receiver_length | Receiver_and_argument_lengths | Receiver_and_argument_count | Receiver_sorted | Result_length | One

type argument_rule = Index | Text | Number | Scalar | Convertible | Passed

type builtin = Of_array of string | Of_text of string | Of_global of string

type family = Unprefixed | Math

type row_owner = Method_of of owner | Global of family | Canvas_host

type usage = Called of argument_rule list | Constant | Unlisted

type written = As_value | Only_called of { strip_pieces : string list }

type row = { row_owner : row_owner; key : string; name : string; measure : measure option; usage : usage; optional : int; answer : Kava_types.shape option; written : written }

type text_method =
  | Char_at
  | At
  | Char_code_at
  | Code_point_at
  | Index_of
  | Last_index_of
  | Includes
  | Starts_with
  | Ends_with
  | Slice
  | Substring
  | Concat
  | Repeat
  | Pad_start
  | Pad_end
  | Trim
  | Trim_start
  | Trim_end
  | To_upper_case
  | To_lower_case
  | Replace_all
  | Split
  | To_string

type text_role = Query | Producer

type text_answer = Code_unit | Code_point | Position | Truth | Text_answer | Texts_answer

type text_stop =
  | Outside_the_string
  | Case_past_ascii
  | Times_a_fraction_or_below_zero
  | Pad_past_ascii
  | Empty_or_dollar_pattern
  | Pair_split
  | Past_longest_string

type text_facts = { name : string; parameters : argument_rule list; answer : text_answer; role : text_role; stops : text_stop list; measure : measure option }

let text_methods =
  [ Char_at; At; Char_code_at; Code_point_at; Index_of; Last_index_of; Includes; Starts_with; Ends_with; Slice; Substring; Concat; Repeat; Pad_start; Pad_end; Trim; Trim_start;
    Trim_end; To_upper_case; To_lower_case; Replace_all; Split; To_string ]

let text_facts (m : text_method) : text_facts =
  let query ?(stops = []) name parameters answer measure = { name; parameters; answer; role = Query; stops; measure } in
  let producer ?(stops = []) name parameters answer measure = { name; parameters; answer; role = Producer; stops; measure } in
  let one = Some One and receiver = Some Receiver_length and longest = Past_longest_string in
  match m with
  | Char_at -> query ~stops:[ Outside_the_string ] "char_at" [ Index ] Text_answer one
  | At -> query ~stops:[ Outside_the_string ] "at" [ Index ] Text_answer one
  | Char_code_at -> query ~stops:[ Outside_the_string ] "char_code_at" [ Index ] Code_unit one
  | Code_point_at -> query ~stops:[ Outside_the_string ] "code_point_at" [ Index ] Code_point None
  | Index_of -> query "index_of" [ Text ] Position receiver
  | Last_index_of -> query "last_index_of" [ Text ] Position receiver
  | Includes -> query "includes" [ Text ] Truth receiver
  | Starts_with -> query "starts_with" [ Text ] Truth receiver
  | Ends_with -> query "ends_with" [ Text ] Truth receiver
  | Slice -> producer "slice" [ Index; Index ] Text_answer (Some Result_length)
  | Substring -> producer "substring" [ Index; Index ] Text_answer None
  | Concat -> producer ~stops:[ longest ] "concat" [ Text ] Text_answer (Some Receiver_and_argument_lengths)
  | Repeat -> producer ~stops:[ Times_a_fraction_or_below_zero; longest ] "repeat" [ Index ] Text_answer None
  | Pad_start -> producer ~stops:[ Pad_past_ascii; longest ] "pad_start" [ Index; Text ] Text_answer None
  | Pad_end -> producer ~stops:[ Pad_past_ascii; longest ] "pad_end" [ Index; Text ] Text_answer None
  | Trim -> producer "trim" [] Text_answer receiver
  | Trim_start -> producer "trim_start" [] Text_answer None
  | Trim_end -> producer "trim_end" [] Text_answer None
  | To_upper_case -> producer ~stops:[ Case_past_ascii ] "to_upper_case" [] Text_answer receiver
  | To_lower_case -> producer ~stops:[ Case_past_ascii ] "to_lower_case" [] Text_answer receiver
  | Replace_all -> producer ~stops:[ Empty_or_dollar_pattern; longest ] "replace_all" [ Text; Text ] Text_answer None
  | Split -> producer ~stops:[ Pair_split ] "split" [ Text ] Texts_answer receiver
  | To_string -> producer "to_string" [] Text_answer None

let longest_text = (1 lsl 29) - 24

let text_answer_shape (a : text_answer) : Kava_types.shape =
  match a with Code_unit | Code_point | Position -> Whole I32 | Truth -> Boolean | Text_answer -> Text | Texts_answer -> Array_of Text

let text_answer_range (a : text_answer) : (int * int) option =
  match a with Code_unit -> Some (0, 0xFFFF) | Code_point -> Some (0, 0x10FFFF) | Position -> Some (-1, longest_text - 1) | Truth | Text_answer | Texts_answer -> None

let text_method_named name : text_method option = List.find_opt (fun m -> (text_facts m).name = name) text_methods

let text_row (m : text_method) : row =
  let f = text_facts m in
  { row_owner = Method_of String; key = f.name; name = f.name; measure = f.measure; usage = Called f.parameters; optional = 0; answer = None; written = As_value }

let family_name (family : family) key = match family with Unprefixed -> key | Math -> Ast.math_name key

let row ?answer ?(written = As_value) row_owner key measure parameters =
  let name = match row_owner with Global family -> family_name family key | Method_of _ | Canvas_host -> key in
  (match (written, parameters) with
  | Only_called { strip_pieces }, Some listed when List.length strip_pieces = List.length listed + 1 -> ()
  | Only_called _, _ -> invalid_arg ("Builtin_table: " ^ name ^ "'s strip pieces are not one more than its parameters")
  | As_value, _ -> ());
  { row_owner; key; name; measure; usage = (match parameters with Some listed -> Called listed | None -> Unlisted); optional = 0; answer; written }

let canvas ?(optional = 0) ?answer name parameters = { row_owner = Canvas_host; key = name; name; measure = None; usage = Called parameters; optional; answer; written = As_value }

let constant family key = { row_owner = Global family; key; name = family_name family key; measure = Some One; usage = Constant; optional = 0; answer = None; written = As_value }

let math_row key =
  match key with
  | "PI" | "E" -> constant Math key
  | "min" | "max" | "imul" -> row (Global Math) key (Some One) (Some [ Number; Number ])
  | _ -> row (Global Math) key (Some One) (Some [ Number ])

let rows =
  let a = Method_of Array and g = Global Unprefixed in
  let one = Some One and receiver = Some Receiver_length in
  [ row a "includes" receiver (Some [ Passed ]);
    row a "sort" (Some Receiver_sorted) (Some [ Passed ]);
    row a "index_of" receiver (Some [ Passed ]);
    row a "last_index_of" receiver (Some [ Passed ]);
    row a "shift" receiver (Some []);
    row a "join" receiver (Some [ Text ]);
    row a "unshift" (Some Receiver_and_argument_count) (Some [ Passed ]);
    row a "splice" (Some Receiver_and_argument_count) (Some [ Index; Index ]);
    row a "concat" (Some Receiver_and_argument_lengths) (Some [ Passed ]);
    row a "slice" (Some Result_length) (Some [ Index; Index ]);
    row a "map" receiver (Some [ Passed ]);
    row a "filter" receiver (Some [ Passed ]);
    row a "for_each" receiver (Some [ Passed ]);
    row a "reduce" receiver (Some [ Passed; Passed ]);
    row (Method_of Map) "get" one None;
    row (Method_of Map) "set" one None;
    row (Method_of Map) "has" one None; row (Method_of Set) "has" one None;
    row (Method_of Set) "add" one None;
    row (Method_of Map) "delete" one None; row (Method_of Set) "delete" one None;
    row a "some" receiver (Some [ Passed ]);
    row a "every" receiver (Some [ Passed ]);
    row a "find" receiver (Some [ Passed ]);
    row a "find_index" receiver (Some [ Passed ]);
    row a "fill" receiver (Some [ Passed ]);
    row a "reverse" receiver (Some []);
    row a "push" one (Some [ Passed ]);
    row a "pop" one (Some []);
    row a "at" one None;
    row a "flat_map" None (Some [ Passed ]);
    row a "take" None (Some [ Index ]);
    row g "Number" None (Some [ Convertible ]);
    row ~answer:Number g "parse_int" None (Some [ Text; Index ]);
    row ~answer:Number g "parse_float" None (Some [ Text ]);
    row ~answer:Boolean g "is_nan" None (Some [ Number ]);
    row ~written:(Only_called { strip_pieces = [ "("; ").indexOf("; ","; ")" ] }) g "index_of_starting_at" None (Some [ Text; Text; Index ]);
    row ~answer:Text g "string_from_char_code" None (Some [ Index ]);
    row ~answer:(Array_of (Whole I64)) ~written:(Only_called { strip_pieces = [ "Array.from({ length: "; " }, (_, i) => i)" ] }) g "range" None (Some [ Index ]);
    row ~written:(Only_called { strip_pieces = [ "console.log("; ")" ] }) g "print_line" None (Some [ Text ]);
    canvas "background" [ Text ];
    canvas "fill" [ Text ];
    canvas "noFill" [];
    canvas ~optional:1 "stroke" [ Text; Number ];
    canvas "noStroke" [];
    canvas "line" [ Number; Number; Number; Number ];
    canvas "rect" [ Number; Number; Number; Number ];
    canvas "circle" [ Number; Number; Number ];
    canvas "ellipse" [ Number; Number; Number; Number ];
    canvas ~optional:1 "text" [ Text; Number; Number; Number ];
    canvas "forward" [ Number ];
    canvas "back" [ Number ];
    canvas "turn" [ Number ];
    canvas "penUp" [];
    canvas "penDown" [];
    canvas "goto" [ Number; Number ];
    canvas ~answer:Number "mouseX" [];
    canvas ~answer:Number "mouseY" [];
    canvas ~answer:Boolean "keyIsDown" [ Text ] ]
  |> fun listed -> Long_lists.append listed (Long_lists.append (Long_lists.map text_row text_methods) (Long_lists.map math_row Ast.math_keys))

let by_key =
  let table = Hashtbl.create 128 in
  List.iter
    (fun r ->
      let key = (r.row_owner, r.name) in
      if Hashtbl.mem table key then invalid_arg ("Builtin_table: two rows for " ^ r.name);
      Hashtbl.replace table key r)
    rows;
  table

let called_rows = List.filter_map (fun r -> if r.usage = Constant then None else Some (r.row_owner, r.name)) rows

let cost_measure owner method_name : measure option = match Hashtbl.find_opt by_key (Method_of owner, method_name) with Some r -> r.measure | None -> None

let math_rows = List.filter (fun (r : row) -> r.row_owner = Global Math) rows

let math_names = Long_lists.map (fun (r : row) -> r.name) math_rows

let math_spelling key = family_name Math key

let math_table =
  let table = Hashtbl.create 16 in
  List.iter (fun (r : row) -> Hashtbl.replace table r.name r) math_rows;
  table

let math_key name = match Hashtbl.find_opt math_table name with Some (r : row) -> Some r.key | None -> None

let is_math_function name : bool = match Hashtbl.find_opt math_table name with Some { usage = Called _; _ } -> true | Some { usage = Constant | Unlisted; _ } | None -> false

let owner_name (owner : owner) = match owner with Array -> "Array" | String -> "String" | Map -> "Map" | Set -> "Set"

let builtin_globals =
  let table = Hashtbl.create 32 in
  List.iter
    (fun r -> match r.row_owner with Method_of owner -> Hashtbl.replace table (owner_name owner) () | Global _ -> Hashtbl.replace table r.name () | Canvas_host -> ())
    rows;
  table

let is_builtin_global name : bool = Hashtbl.mem builtin_globals name

let free_rows =
  let table = Hashtbl.create 64 in
  List.iter (fun r -> match r.row_owner with Global _ | Canvas_host -> Hashtbl.replace table r.name r | Method_of _ -> ()) rows;
  table

let row_found builtin =
  match builtin with
  | Of_array name -> Hashtbl.find_opt by_key (Method_of Array, name)
  | Of_text name -> Hashtbl.find_opt by_key (Method_of String, name)
  | Of_global name -> Hashtbl.find_opt free_rows name

let signature builtin =
  match (row_found builtin, builtin) with
  | Some { usage = Called parameters; _ }, _ -> Some parameters
  | Some { usage = Constant; _ }, _ -> None
  | (Some { usage = Unlisted; _ } | None), _ -> None

let optional_count builtin = match row_found builtin with Some r -> r.optional | None -> 0

let answer builtin = match row_found builtin with Some r -> r.answer | None -> None

let written builtin = match row_found builtin with Some r -> r.written | None -> As_value

let is_only_called name : bool = match written (Of_global name) with Only_called _ -> true | As_value -> false

let method_names =
  List.sort_uniq compare (List.filter_map (fun r -> match r.row_owner with Method_of (Array | String | Map | Set) -> Some r.name | _ -> None) rows)

let is_method_name name : bool = List.mem name method_names

let global_names = List.filter_map (fun r -> match r.row_owner with Global _ -> Some r.name | Method_of _ | Canvas_host -> None) rows

let is_canvas_host builtin : bool = match row_found builtin with Some { row_owner = Canvas_host; _ } -> true | Some _ | None -> false

let canvas_host_names = List.filter_map (fun r -> if r.row_owner = Canvas_host then Some r.name else None) rows

let is_constant builtin : bool = match row_found builtin with Some { usage = Constant; _ } -> true | Some { usage = Called _ | Unlisted; _ } | None -> false
