(* A module's description, plain data, which Encode writes. The imports are
   functions alone, a table holds function references, a data segment is
   active in memory 0 and an element segment in table 0: what a module that
   prints from its memory and calls through a table needs. Function indices
   count the imports first, so a module's first own function is the index
   after its last import. Limits give a minimum alone, never a maximum. *)

(* A function's parameters and results, in order. *)
type function_type = { parameters : Value_type.t list; results : Value_type.t list }

(* A function the host supplies as [module_name].[name]. *)
type function_import = { module_name : string; name : string; type_index : Type_index.t }

(* A table of function references of at least [min_size] entries. *)
type table = { min_size : int }

(* A memory of at least [min_pages] pages of 64 KiB. *)
type memory = { min_pages : int }

type mutability = Constant | Mutable

(* A global's initial value, a constant; its value type is the
   constant's. *)
type initial_value = Initial_i32 of Wasm_i32.t | Initial_i64 of Wasm_i64.t | Initial_f64 of Wasm_f64.t

type global = { mutability : mutability; initial_value : initial_value }

type export_target =
  | Function of Func_index.t
  | Memory of Memory_index.t
  | Global of Global_index.t

type export = { export_name : string; target : export_target }

(* Function indices table 0 holds from [offset] when the module starts. *)
type element_segment = { element_offset : Wasm_i32.t; functions : Func_index.t list }

(* A function of the module's own: its type, its locals past its
   parameters, its body (closed blocks; the body's own end is the
   encoder's), and the name the name section gives it, if any. *)
type code = {
  code_type_index : Type_index.t;
  locals : Value_type.t list;
  body : Wasm_instr.t array;
  code_name : string option;
}

(* Bytes memory 0 holds at [data_offset] when the module starts. *)
type data_segment = { data_offset : Wasm_i32.t; bytes : string }

type t = {
  types : function_type list;
  function_imports : function_import list;
  codes : code list;
  tables : table list;
  memories : memory list;
  globals : global list;
  exports : export list;
  element_segments : element_segment list;
  data_segments : data_segment list;
}

(* A module with no sections. *)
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
