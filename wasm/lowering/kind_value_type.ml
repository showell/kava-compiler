let of_kind : Value_kind.t -> Value_type.t = function
  | Number -> Value_type.F64
  | Integer | Text | Array _ | Object _ | Map _ | Set _ -> Value_type.I64
  | Boolean -> Value_type.I32
