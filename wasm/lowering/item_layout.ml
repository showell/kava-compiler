type t = Doubles | Integer_doubles | Words | Bytes | Values

let of_item (shape : Kava_types.shape) : t option =
  match shape with
  | Number -> Some Doubles
  | Whole I32 -> Some Integer_doubles
  | Whole I64 -> Some Words
  | Boolean -> Some Bytes
  | Text | Array_of _ | Record _ -> Some Values
  | Big | Instance _ | Map_of _ | Set_of _ | Union _ -> None

let is_laid_out (item : Kava_types.shape) : bool =
  match Value_kind.of_shape item with Some (Map _ | Set _) | None -> false | Some _ -> true

let code = function
  | Doubles | Integer_doubles -> Arrays_runtime.numbers_code
  | Words -> Arrays_runtime.words_code
  | Bytes -> Arrays_runtime.booleans_code
  | Values -> Arrays_runtime.values_code

let shift = function
  | Doubles | Integer_doubles | Words | Values -> Arrays_runtime.value_shift
  | Bytes -> Arrays_runtime.byte_shift

let push_routine = function
  | Doubles | Integer_doubles -> Runtime.push_routine
  | Words -> Runtime.word_push_routine
  | Bytes -> Runtime.byte_push_routine
  | Values -> Runtime.value_push_routine

let load layout ~offset =
  match layout with
  | Doubles | Integer_doubles -> Memory_access.load Memory_access.F64_load ~align:3 ~offset
  | Words | Values -> Memory_access.load Memory_access.I64_load ~align:3 ~offset
  | Bytes -> Memory_access.load Memory_access.I32_load8_u ~align:0 ~offset

let store layout ~offset =
  match layout with
  | Doubles | Integer_doubles -> Memory_access.store Memory_access.F64_store ~align:3 ~offset
  | Words | Values -> Memory_access.store Memory_access.I64_store ~align:3 ~offset
  | Bytes -> Memory_access.store Memory_access.I32_store8 ~align:0 ~offset
