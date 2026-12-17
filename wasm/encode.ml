open Wasm_module

let magic_and_version = "\x00asm\x01\x00\x00\x00"

let custom_section_id = '\x00'
let type_section_id = '\x01'
let import_section_id = '\x02'
let function_section_id = '\x03'
let table_section_id = '\x04'
let memory_section_id = '\x05'
let global_section_id = '\x06'
let export_section_id = '\x07'
let element_section_id = '\x09'
let code_section_id = '\x0A'
let data_section_id = '\x0B'

let function_type_form = '\x60'

(* The reference type of a table of functions. *)
let function_reference_type = '\x70'

(* The block type of a block that takes and leaves nothing. *)
let empty_block_type = '\x40'

(* A memory's or table's limits flag when only the minimum is given. *)
let minimum_only_flag = '\x00'

(* The flag of a data segment active in memory 0, and of an element
   segment active in table 0 holding function indices. *)
let active_in_index_zero = '\x00'

(* The kind byte of a function import, and of an export's target. *)
let function_kind = '\x00'
let memory_kind = '\x02'
let global_kind = '\x03'

(* The prefix of the saturating truncations and the bulk memory
   instructions, added after version 1.0 of the specification. *)
let extension_prefix = '\xFC'

let end_opcode = '\x0B'

(* The custom section of names, and its subsection of function names. *)
let name_section_name = "name"
let function_names_subsection = '\x01'

let add_byte buffer byte = Buffer.add_char buffer (Char.unsafe_chr byte)

let value_type_byte (value_type : Value_type.t) =
  match value_type with
  | I32 -> '\x7F'
  | I64 -> '\x7E'
  | F32 -> '\x7D'
  | F64 -> '\x7C'

let write_func_index buffer (index : Func_index.t) = Leb.write_u32 buffer (index :> int)
let write_type_index buffer (index : Type_index.t) = Leb.write_u32 buffer (index :> int)

(* A block type: 0x40 for none, a value type's byte, or a type's index as
   a signed 33-bit LEB128, which is never negative. *)
let write_block_type buffer (block_type : Block_type.t) =
  match block_type with
  | Empty -> Buffer.add_char buffer empty_block_type
  | Value value_type -> Buffer.add_char buffer (value_type_byte value_type)
  | Type_index index -> Leb.write_signed buffer (Int64.of_int (index :> int))

let write_memory_instruction buffer opcode ~align ~offset =
  add_byte buffer opcode;
  Leb.write_u32 buffer align;
  Leb.write_u32 buffer offset

let load_opcode (load : Memory_access.load_op) =
  match load with
  | I32_load -> 0x28
  | I64_load -> 0x29
  | F64_load -> 0x2B
  | I32_load8_u -> 0x2D
  | I64_load32_u -> 0x35

let store_opcode (store : Memory_access.store_op) =
  match store with
  | I32_store -> 0x36
  | I64_store -> 0x37
  | F64_store -> 0x39
  | I32_store8 -> 0x3A

(* A numeric instruction's opcode; under the extension prefix, its
   operation's number. *)
type numeric_opcode = Single of int | Extended of int

let numeric_opcode (op : Numeric_op.t) =
  match op with
  | I32_eqz -> Single 0x45 | I32_eq -> Single 0x46 | I32_ne -> Single 0x47
  | I32_lt_s -> Single 0x48 | I32_lt_u -> Single 0x49 | I32_gt_s -> Single 0x4A | I32_gt_u -> Single 0x4B
  | I32_le_s -> Single 0x4C | I32_le_u -> Single 0x4D | I32_ge_s -> Single 0x4E | I32_ge_u -> Single 0x4F
  | I64_eqz -> Single 0x50 | I64_eq -> Single 0x51 | I64_ne -> Single 0x52
  | I64_lt_s -> Single 0x53 | I64_lt_u -> Single 0x54 | I64_gt_s -> Single 0x55 | I64_gt_u -> Single 0x56
  | I64_le_s -> Single 0x57 | I64_le_u -> Single 0x58 | I64_ge_s -> Single 0x59 | I64_ge_u -> Single 0x5A
  | F64_eq -> Single 0x61 | F64_ne -> Single 0x62 | F64_lt -> Single 0x63
  | F64_gt -> Single 0x64 | F64_le -> Single 0x65 | F64_ge -> Single 0x66
  | I32_clz -> Single 0x67 | I32_ctz -> Single 0x68 | I32_popcnt -> Single 0x69
  | I32_add -> Single 0x6A | I32_sub -> Single 0x6B | I32_mul -> Single 0x6C
  | I32_div_s -> Single 0x6D | I32_div_u -> Single 0x6E | I32_rem_s -> Single 0x6F | I32_rem_u -> Single 0x70
  | I32_and -> Single 0x71 | I32_or -> Single 0x72 | I32_xor -> Single 0x73
  | I32_shl -> Single 0x74 | I32_shr_s -> Single 0x75 | I32_shr_u -> Single 0x76
  | I32_rotl -> Single 0x77 | I32_rotr -> Single 0x78
  | I64_clz -> Single 0x79 | I64_ctz -> Single 0x7A | I64_popcnt -> Single 0x7B
  | I64_add -> Single 0x7C | I64_sub -> Single 0x7D | I64_mul -> Single 0x7E
  | I64_div_s -> Single 0x7F | I64_div_u -> Single 0x80 | I64_rem_s -> Single 0x81 | I64_rem_u -> Single 0x82
  | I64_and -> Single 0x83 | I64_or -> Single 0x84 | I64_xor -> Single 0x85
  | I64_shl -> Single 0x86 | I64_shr_s -> Single 0x87 | I64_shr_u -> Single 0x88
  | I64_rotl -> Single 0x89 | I64_rotr -> Single 0x8A
  | F64_abs -> Single 0x99 | F64_neg -> Single 0x9A | F64_ceil -> Single 0x9B | F64_floor -> Single 0x9C
  | F64_trunc -> Single 0x9D | F64_nearest -> Single 0x9E | F64_sqrt -> Single 0x9F
  | F64_add -> Single 0xA0 | F64_sub -> Single 0xA1 | F64_mul -> Single 0xA2 | F64_div -> Single 0xA3
  | F64_min -> Single 0xA4 | F64_max -> Single 0xA5 | F64_copysign -> Single 0xA6
  | I32_wrap_i64 -> Single 0xA7
  | I32_trunc_f64_s -> Single 0xAA | I32_trunc_f64_u -> Single 0xAB
  | I64_extend_i32_s -> Single 0xAC | I64_extend_i32_u -> Single 0xAD
  | I64_trunc_f64_s -> Single 0xB0 | I64_trunc_f64_u -> Single 0xB1
  | F32_demote_f64 -> Single 0xB6
  | F64_convert_i32_s -> Single 0xB7 | F64_convert_i32_u -> Single 0xB8
  | F64_convert_i64_s -> Single 0xB9 | F64_convert_i64_u -> Single 0xBA
  | F64_promote_f32 -> Single 0xBB
  | I64_reinterpret_f64 -> Single 0xBD | F64_reinterpret_i64 -> Single 0xBF
  | I32_trunc_sat_f64_s -> Extended 2 | I32_trunc_sat_f64_u -> Extended 3
  | I64_trunc_sat_f64_s -> Extended 6 | I64_trunc_sat_f64_u -> Extended 7

(* memory.copy's operation number under the extension prefix. *)
let memory_copy_operation = 10

let write_instruction buffer (instruction : Wasm_instr.t) =
  match instruction with
  | Unreachable -> add_byte buffer 0x00
  | Nop -> add_byte buffer 0x01
  | Block block_type -> add_byte buffer 0x02; write_block_type buffer block_type
  | Loop block_type -> add_byte buffer 0x03; write_block_type buffer block_type
  | If block_type -> add_byte buffer 0x04; write_block_type buffer block_type
  | Else -> add_byte buffer 0x05
  | End -> Buffer.add_char buffer end_opcode
  | Br depth -> add_byte buffer 0x0C; Leb.write_u32 buffer depth
  | Br_if depth -> add_byte buffer 0x0D; Leb.write_u32 buffer depth
  | Br_table (depths, default) ->
    add_byte buffer 0x0E;
    Leb.write_u32 buffer (Array.length depths);
    Array.iter (Leb.write_u32 buffer) depths;
    Leb.write_u32 buffer default
  | Return -> add_byte buffer 0x0F
  | Call index -> add_byte buffer 0x10; write_func_index buffer index
  | Call_indirect (type_index, table_index) ->
    add_byte buffer 0x11;
    write_type_index buffer type_index;
    Leb.write_u32 buffer (table_index :> int)
  | Drop -> add_byte buffer 0x1A
  | Select -> add_byte buffer 0x1B
  | Local_get index -> add_byte buffer 0x20; Leb.write_u32 buffer (index :> int)
  | Local_set index -> add_byte buffer 0x21; Leb.write_u32 buffer (index :> int)
  | Local_tee index -> add_byte buffer 0x22; Leb.write_u32 buffer (index :> int)
  | Global_get index -> add_byte buffer 0x23; Leb.write_u32 buffer (index :> int)
  | Global_set index -> add_byte buffer 0x24; Leb.write_u32 buffer (index :> int)
  | Load { load_op; align; offset } -> write_memory_instruction buffer (load_opcode load_op) ~align ~offset
  | Store { store_op; align; offset } -> write_memory_instruction buffer (store_opcode store_op) ~align ~offset
  (* The memory's index, 0, follows each memory instruction. *)
  | Memory_size -> add_byte buffer 0x3F; add_byte buffer 0x00
  | Memory_grow -> add_byte buffer 0x40; add_byte buffer 0x00
  | Memory_copy ->
    Buffer.add_char buffer extension_prefix;
    Leb.write_u32 buffer memory_copy_operation;
    add_byte buffer 0x00;
    add_byte buffer 0x00
  | I32_const value -> add_byte buffer 0x41; Wasm_i32.write buffer value
  | I64_const value -> add_byte buffer 0x42; Wasm_i64.write buffer value
  | F64_const value -> add_byte buffer 0x44; Wasm_f64.write buffer value
  | Numeric op ->
    (match numeric_opcode op with
     | Single opcode -> add_byte buffer opcode
     | Extended operation ->
       Buffer.add_char buffer extension_prefix;
       Leb.write_u32 buffer operation)

let write_name buffer name =
  if not (String.is_valid_utf_8 name) then invalid_arg (Printf.sprintf "Encode.write_name: %S is not UTF-8" name);
  Leb.write_u32 buffer (String.length name);
  Buffer.add_string buffer name

(* A body's instructions, checked as they are written: each block, loop or
   if closed, an else directly inside an if, a branch's depth inside the
   body (the body itself is depth [open count]). *)
type opened = Opened_if | Opened_other

let write_body buffer (body : Wasm_instr.t array) =
  let opened = ref [] in
  let depth = ref 0 in
  let check_depth what label =
    if label < 0 || label > !depth then
      invalid_arg (Printf.sprintf "Encode: a %s to depth %d with %d blocks open" what label !depth)
  in
  Array.iter (fun (instruction : Wasm_instr.t) ->
      (match instruction with
       | Block _ | Loop _ -> opened := Opened_other :: !opened; incr depth
       | If _ -> opened := Opened_if :: !opened; incr depth
       | Else ->
         (match !opened with
          | Opened_if :: outer -> opened := Opened_other :: outer
          | _ -> invalid_arg "Encode: an else not directly inside an if")
       | End ->
         (match !opened with
          | _ :: outer -> opened := outer; decr depth
          | [] -> invalid_arg "Encode: an end with no block open (the body's own end is the encoder's)")
       | Br label -> check_depth "br" label
       | Br_if label -> check_depth "br_if" label
       | Br_table (labels, default) -> Array.iter (check_depth "br_table") labels; check_depth "br_table" default
       | _ -> ());
      write_instruction buffer instruction)
    body;
  if !depth > 0 then invalid_arg (Printf.sprintf "Encode: a body ends with %d blocks open" !depth);
  Buffer.add_char buffer end_opcode

(* A body's locals as the format groups them: the count of groups, then
   each run of one type as its length and the type's byte. Two walks of the
   list, one to count the runs and one to write them. *)
let write_local_groups buffer (locals : Value_type.t list) =
  let groups = ref 0 in
  let previous = ref None in
  List.iter (fun local ->
      if !previous <> Some local then incr groups;
      previous := Some local)
    locals;
  Leb.write_u32 buffer !groups;
  let run_type = ref None in
  let run_length = ref 0 in
  let close_run () =
    match !run_type with
    | Some value_type ->
      Leb.write_u32 buffer !run_length;
      Buffer.add_char buffer (value_type_byte value_type)
    | None -> ()
  in
  List.iter (fun local ->
      if !run_type = Some local then incr run_length
      else begin
        close_run ();
        run_type := Some local;
        run_length := 1
      end)
    locals;
  close_run ()

(* [code]'s entry, written into [scratch] (cleared first) and then
   appended to [buffer] after its size. *)
let write_staged_code_entry scratch buffer (code : code) =
  Buffer.clear scratch;
  write_local_groups scratch code.locals;
  write_body scratch code.body;
  Leb.write_u32 buffer (Buffer.length scratch);
  Buffer.add_buffer buffer scratch

let write_code_entry buffer code = write_staged_code_entry (Buffer.create 64) buffer code

let write_value_types buffer value_types =
  Leb.write_u32 buffer (List.length value_types);
  List.iter (fun value_type -> Buffer.add_char buffer (value_type_byte value_type)) value_types

let write_function_type buffer function_type =
  Buffer.add_char buffer function_type_form;
  write_value_types buffer function_type.parameters;
  write_value_types buffer function_type.results

let write_import buffer function_import =
  write_name buffer function_import.module_name;
  write_name buffer function_import.name;
  Buffer.add_char buffer function_kind;
  write_type_index buffer function_import.type_index

let write_table buffer (table : Limits.table) =
  Buffer.add_char buffer function_reference_type;
  Buffer.add_char buffer minimum_only_flag;
  Leb.write_u32 buffer table.min_size

let write_memory buffer (memory : Limits.memory) =
  Buffer.add_char buffer minimum_only_flag;
  Leb.write_u32 buffer memory.min_pages

(* A global: its value type, 0x00 for a constant or 0x01 for a mutable
   one, then its initial value as a constant expression. *)
let write_global buffer global =
  let value_type : Value_type.t =
    match global.initial_value with
    | Initial_i32 _ -> I32
    | Initial_i64 _ -> I64
    | Initial_f64 _ -> F64
  in
  Buffer.add_char buffer (value_type_byte value_type);
  add_byte buffer (match global.mutability with Constant -> 0x00 | Mutable -> 0x01);
  (match global.initial_value with
   | Initial_i32 value -> write_instruction buffer (I32_const value)
   | Initial_i64 value -> write_instruction buffer (I64_const value)
   | Initial_f64 value -> write_instruction buffer (F64_const value));
  Buffer.add_char buffer end_opcode

let write_export buffer export =
  write_name buffer export.export_name;
  match export.target with
  | Function index -> Buffer.add_char buffer function_kind; write_func_index buffer index
  | Memory index -> Buffer.add_char buffer memory_kind; Leb.write_u32 buffer (index :> int)
  | Global index -> Buffer.add_char buffer global_kind; Leb.write_u32 buffer (index :> int)

(* An offset as a constant expression: i32.const, then end. *)
let write_offset buffer offset =
  write_instruction buffer (I32_const offset);
  Buffer.add_char buffer end_opcode

let write_element_segment buffer segment =
  Buffer.add_char buffer active_in_index_zero;
  write_offset buffer segment.element_offset;
  Leb.write_u32 buffer (List.length segment.functions);
  List.iter (write_func_index buffer) segment.functions

let write_data_segment buffer segment =
  Buffer.add_char buffer active_in_index_zero;
  write_offset buffer segment.data_offset;
  Leb.write_u32 buffer (String.length segment.bytes);
  Buffer.add_string buffer segment.bytes

(* The buffers a module is written through: the module, a section's
   contents, and a code entry's or a subsection's. *)
type buffers = { out : Buffer.t; section : Buffer.t; entry : Buffer.t }

(* The section [id] holding [entries], each written by [write_entry];
   nothing when there are none, as the format allows. *)
let write_section buffers id entries write_entry =
  match entries with
  | [] -> ()
  | _ ->
    let section = buffers.section in
    Buffer.clear section;
    Leb.write_u32 section (List.length entries);
    List.iter (write_entry section) entries;
    Buffer.add_char buffers.out id;
    Leb.write_u32 buffers.out (Buffer.length section);
    Buffer.add_buffer buffers.out section

(* The custom section `name`: its name, then the subsection of function
   names, each named code's index (after the imports) and name, in index
   order. Nothing when no code is named. *)
let write_name_section buffers wasm =
  let entries = buffers.entry in
  Buffer.clear entries;
  let named = ref 0 in
  let index = ref (List.length wasm.function_imports) in
  List.iter (fun code ->
      (match code.code_name with
       | Some name ->
         incr named;
         Leb.write_u32 entries !index;
         write_name entries name
       | None -> ());
      incr index)
    wasm.codes;
  if !named > 0 then begin
    let section = buffers.section in
    Buffer.clear section;
    write_name section name_section_name;
    Buffer.add_char section function_names_subsection;
    let count = Buffer.create 5 in
    Leb.write_u32 count !named;
    Leb.write_u32 section (Buffer.length count + Buffer.length entries);
    Buffer.add_buffer section count;
    Buffer.add_buffer section entries;
    Buffer.add_char buffers.out custom_section_id;
    Leb.write_u32 buffers.out (Buffer.length section);
    Buffer.add_buffer buffers.out section
  end

let module_bytes wasm =
  let buffers = { out = Buffer.create 4096; section = Buffer.create 4096; entry = Buffer.create 1024 } in
  Buffer.add_string buffers.out magic_and_version;
  write_section buffers type_section_id wasm.types write_function_type;
  write_section buffers import_section_id wasm.function_imports write_import;
  write_section buffers function_section_id wasm.codes (fun buffer code -> write_type_index buffer code.code_type_index);
  write_section buffers table_section_id wasm.tables write_table;
  write_section buffers memory_section_id wasm.memories write_memory;
  write_section buffers global_section_id wasm.globals write_global;
  write_section buffers export_section_id wasm.exports write_export;
  write_section buffers element_section_id wasm.element_segments write_element_segment;
  write_section buffers code_section_id wasm.codes (write_staged_code_entry buffers.entry);
  write_section buffers data_section_id wasm.data_segments write_data_segment;
  write_name_section buffers wasm;
  Buffer.contents buffers.out
