(* A static Linux x86-64 executable (ELF64) around one block of code: the
   ELF header; the program headers: a loadable segment that is read and
   execute, mapped at [base] with the headers, its code from
   [code_offset]; when the block has zeroed words (Assembly's Bss), a
   read-write segment of them, nothing from the file, from the first page
   past the code; and PT_GNU_STACK, read-write, so the stack is never
   executable (the X0/X1 review's finding 8); then the sections a reader needs to name the code: .text,
   .symtab and .strtab (each function a symbol, [entry] the one global,
   so perf and gdb name what runs) and .shstrtab. No libc, no
   interpreter, no linker: the kernel maps it and jumps to [entry]. *)

(* The entry's symbol: it holds a `.`, as every label of the runtime's does
   (Assembly's names), so no kava function's name meets it (a kava
   `function _start` is its own symbol; the x22 review's L1). *)
let entry = "kava.start"

let base = 0x400000

let header_size = 64
let program_header_size = 56
let section_header_size = 64
let symbol_size = 24

(* Where the code starts in the file and in memory, past the ELF header and
   room for three program headers (64 + 3 x 56 = 232, rounded up to 16). *)
let code_offset = 0xF0

let () = assert (code_offset >= header_size + (3 * program_header_size))

(* [items] placed as this writer maps them: the code at [code_offset] into
   its page, so Assembly puts the zeroed words on the next page boundary. *)
let assembled items = Assembly.assembled ~code_at:code_offset items

let align n a = (n + a - 1) / a * a

(* The string table [names] make, each name's offset in it. *)
let string_table names =
  let b = Buffer.create 64 in
  Buffer.add_char b '\000';
  let offsets =
    List.rev
      (List.rev_map
         (fun name ->
           let at = Buffer.length b in
           Buffer.add_string b name;
           Buffer.add_char b '\000';
           at)
         names)
  in
  (Buffer.contents b, offsets)

let zeros_until b n = while Buffer.length b < n do Buffer.add_char b '\000' done

let add_u16 b n = Buffer.add_uint16_le b n
let add_u32 b n = Buffer.add_int32_le b (Int32.of_int n)
let add_u64 b n = Buffer.add_int64_le b (Int64.of_int n)

(* The executable of [code] (Assembly's block), entered at its function
   [entry]. *)
let executable (code : Assembly.assembled) : string =
  let start =
    match Hashtbl.find_opt code.labels entry with Some at -> at | None -> failwith ("x86 bug: no " ^ entry)
  in
  let address at = base + code_offset + at in
  let code_end = code_offset + String.length code.bytes in
  (* The symbols: the null symbol, every function but the entry (local), then the entry (global). *)
  let locals = List.filter (fun (name, _, _) -> name <> entry) code.functions in
  let started = List.filter (fun (name, _, _) -> name = entry) code.functions in
  let symbols = List.rev_append (List.rev locals) started in
  let strtab, name_offsets = string_table (List.rev (List.rev_map (fun (name, _, _) -> name) symbols)) in
  let symtab = Buffer.create 256 in
  Buffer.add_string symtab (String.make symbol_size '\000');
  List.iter2
    (fun (name, at, size) name_at ->
      add_u32 symtab name_at;
      Buffer.add_char symtab (Char.chr (if name = entry then 0x12 else 0x02));  (* STB_GLOBAL or STB_LOCAL, STT_FUNC *)
      Buffer.add_char symtab '\000';
      add_u16 symtab 1;  (* .text *)
      add_u64 symtab (address at);
      add_u64 symtab size)
    symbols name_offsets;
  let shstrtab, section_names = string_table [ ".text"; ".symtab"; ".strtab"; ".shstrtab" ] in
  let symtab_at = align code_end 8 in
  let strtab_at = symtab_at + Buffer.length symtab in
  let shstrtab_at = strtab_at + String.length strtab in
  let sections_at = align (shstrtab_at + String.length shstrtab) 8 in
  let program_headers = if code.bss_size > 0 then 3 else 2 in
  let b = Buffer.create (sections_at + (5 * section_header_size)) in
  (* The ELF header. *)
  Buffer.add_string b "\x7FELF";
  Buffer.add_string b "\002\001\001";  (* 64-bit, little-endian, version 1 *)
  zeros_until b 16;
  add_u16 b 2;  (* ET_EXEC *)
  add_u16 b 0x3E;  (* x86-64 *)
  add_u32 b 1;
  add_u64 b (address start);
  add_u64 b header_size;  (* the program headers' offset *)
  add_u64 b sections_at;
  add_u32 b 0;
  add_u16 b header_size;
  add_u16 b program_header_size;
  add_u16 b program_headers;
  add_u16 b section_header_size;
  add_u16 b 5;
  add_u16 b 4;  (* .shstrtab's index *)
  (* The first program header: the headers and the code, read and execute. *)
  add_u32 b 1;  (* PT_LOAD *)
  add_u32 b 5;  (* PF_R | PF_X *)
  add_u64 b 0;
  add_u64 b base;
  add_u64 b base;
  add_u64 b code_end;
  add_u64 b code_end;
  add_u64 b 0x1000;
  (* The zeroed words: read and write, no file bytes (its offset 0, page-congruent with its address). *)
  if code.bss_size > 0 then begin
    add_u32 b 1;  (* PT_LOAD *)
    add_u32 b 6;  (* PF_R | PF_W *)
    add_u64 b 0;
    add_u64 b (address code.bss_at);
    add_u64 b (address code.bss_at);
    add_u64 b 0;
    add_u64 b code.bss_size;
    add_u64 b 0x1000
  end;
  (* PT_GNU_STACK: the stack read and write, never execute. *)
  add_u32 b 0x6474E551;
  add_u32 b 6;
  add_u64 b 0; add_u64 b 0; add_u64 b 0; add_u64 b 0; add_u64 b 0;
  add_u64 b 16;
  zeros_until b code_offset;
  Buffer.add_string b code.bytes;
  zeros_until b symtab_at;
  Buffer.add_buffer b symtab;
  Buffer.add_string b strtab;
  Buffer.add_string b shstrtab;
  zeros_until b sections_at;
  let section ~name ~kind ~flags ~addr ~offset ~size ~link ~info ~alignment ~entry =
    add_u32 b name; add_u32 b kind; add_u64 b flags; add_u64 b addr; add_u64 b offset; add_u64 b size;
    add_u32 b link; add_u32 b info; add_u64 b alignment; add_u64 b entry
  in
  let name i = List.nth section_names i in
  Buffer.add_string b (String.make section_header_size '\000');
  section ~name:(name 0) ~kind:1 ~flags:6 ~addr:(address 0) ~offset:code_offset ~size:(String.length code.bytes) ~link:0 ~info:0 ~alignment:16 ~entry:0;
  section ~name:(name 1) ~kind:2 ~flags:0 ~addr:0 ~offset:symtab_at ~size:(Buffer.length symtab) ~link:3 ~info:(1 + List.length locals) ~alignment:8 ~entry:symbol_size;
  section ~name:(name 2) ~kind:3 ~flags:0 ~addr:0 ~offset:strtab_at ~size:(String.length strtab) ~link:0 ~info:0 ~alignment:1 ~entry:0;
  section ~name:(name 3) ~kind:3 ~flags:0 ~addr:0 ~offset:shstrtab_at ~size:(String.length shstrtab) ~link:0 ~info:0 ~alignment:1 ~entry:0;
  Buffer.contents b
