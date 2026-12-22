type owner = Array | String | Map | Set

type measure = Receiver_length | Receiver_and_argument_lengths | Receiver_and_argument_count | Receiver_sorted | Result_length | One

type argument_rule = Index | Text | Number | Scalar | Convertible | Passed

type builtin = Of_array of string | Of_text of string | Of_global of string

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

val text_methods : text_method list

val text_facts : text_method -> text_facts

val longest_text : int

val text_answer_shape : text_answer -> Kava_types.shape

val text_answer_range : text_answer -> (int * int) option

val text_method_named : string -> text_method option

type family = Unprefixed | Math

type row_owner = Method_of of owner | Global of family | Canvas_host

val owner_name : owner -> string

val called_rows : (row_owner * string) list

val cost_measure : owner -> string -> measure option


val math_names : string list

val math_spelling : string -> string

val math_key : string -> string option

val is_math_function : string -> bool

val is_builtin_global : string -> bool

val signature : builtin -> argument_rule list option

val optional_count : builtin -> int

val answer : builtin -> Kava_types.shape option

type written = As_value | Only_called of { strip_pieces : string list }

val written : builtin -> written

val is_only_called : string -> bool

val method_names : string list
val is_method_name : string -> bool
val global_names : string list
val is_canvas_host : builtin -> bool

val canvas_host_names : string list

val is_constant : builtin -> bool
