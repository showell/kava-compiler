type owner = Array | String | Map | Set | Math | Object

type measure = Receiver_length | Receiver_and_argument_lengths | Receiver_and_argument_count | Receiver_sorted | Result_length | One

type argument_rule = Index | Text | Number | Scalar | Convertible | Passed

type builtin = Of_array of string | Of_text of string | Of_global of string | Of_math of string | Of_object of string

val cost_measure : owner -> string -> measure option

val is_costed_method : string -> bool

val math_members : string list

val is_builtin_global : string -> bool

val object_members : string list

val signature : builtin -> argument_rule list option

val optional_count : builtin -> int

val answer : builtin -> Kava_types.shape option

val is_canvas_host : builtin -> bool

val canvas_host_names : string list

val is_constant : builtin -> bool
