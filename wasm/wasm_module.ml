type function_type = { parameters : Value_type.t list; results : Value_type.t list }

type function_import = { module_name : string; name : string; type_index : Type_index.t }

type mutability = Constant | Mutable

type initial_value = Initial_i32 of Wasm_i32.t | Initial_i64 of Wasm_i64.t | Initial_f64 of Wasm_f64.t

type global = { mutability : mutability; initial_value : initial_value }

type export_target =
  | Function of Func_index.t
  | Memory of Memory_index.t
  | Global of Global_index.t

type export = { export_name : string; target : export_target }

type element_segment = { element_offset : Wasm_i32.t; functions : Func_index.t list }

type code = {
  code_type_index : Type_index.t;
  locals : Value_type.t list;
  body : Wasm_instr.t array;
  code_name : string option;
}

type data_segment = { data_offset : Wasm_i32.t; bytes : string }

type t = {
  types : function_type list;
  function_imports : function_import list;
  codes : code list;
  tables : Limits.table list;
  memories : Limits.memory list;
  globals : global list;
  exports : export list;
  element_segments : element_segment list;
  data_segments : data_segment list;
}

let empty = {
  types = [];
  function_imports = [];
  codes = [];
  tables = [];
  memories = [];
  globals = [];
  exports = [];
  element_segments = [];
  data_segments = [];
}
