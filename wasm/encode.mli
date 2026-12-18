val module_bytes : Wasm_module.t -> string

val write_instruction : Buffer.t -> Wasm_instr.t -> unit

val write_code_entry : Buffer.t -> Wasm_module.code -> unit

val write_name : Buffer.t -> string -> unit
