(* A module's binary, in the format of the WebAssembly core specification:
   the magic and version 1, then each section that has something in it, in
   the order the specification fixes (type, import, function, table,
   memory, global, export, element, code, data), each its id byte, its size
   in bytes and its contents; then, when any code is named, the custom
   section `name` with its function names. A section's contents are a
   vector: a count, then each entry. The one home of every opcode, section
   id and type byte. Roc oracle: roc-js-interpreter wasm/roc/Wasm.roc
   (module_bytes) and Names.roc (section).

   Linear: the module is written into one Buffer.t; a section, and a code
   entry inside the code section, is written into a scratch buffer reused
   for the next, then its size and one copy. A body is checked as it is
   written: its blocks balanced, an else inside a block, each branch's
   depth inside the body; a name must be UTF-8. A body that breaks one is
   an invalid_arg, a bug in its builder. *)

val module_bytes : Wasm_module.t -> string

(* One instruction's bytes, appended: its opcode, then its immediate. *)
val write_instruction : Buffer.t -> Wasm_instr.t -> unit

(* A code entry, appended: the size of what follows, its locals (each run
   of one type a group: its length and the type), its body and the body's
   end. *)
val write_code_entry : Buffer.t -> Wasm_module.code -> unit

(* A name, appended: its UTF-8 bytes' count, then the bytes. *)
val write_name : Buffer.t -> string -> unit
