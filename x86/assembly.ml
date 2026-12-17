(* Instructions, labels and data placed one after another into one block
   of code, each rel32 patched once every label's place is known. Every
   jump, call and rip-relative address is a rel32 (X86_instr), so each
   item's size is known when it is met: one pass places, one patches.

   A function starts at its Function item, which is also a label, and ends
   at the next Function, Data or Align item or the block's end: the symbols
   the ELF writer gives perf and gdb (Elf.executable).

   Names (the X0/X1 review's finding 11): a Label holds a `.`
   (`rt.write_all.loop`, `f.loop3`), which no kava name can, so a label
   never meets a kava function's name; a Function keeps its name, kava's
   (perf reads it), the runtime's (`rt.`) or the entry's (Elf.entry, `kava.start`).

   Bss items are zeroed read-write words, placed after the code from the
   first page boundary past it (the code starting [code_at] bytes into its
   page: Elf.code_offset), so the ELF writer maps them as a second
   segment and a rip-relative rel32 reaches each. *)

type item =
  | Function of string
  | Label of string
  | Instruction of X86_instr.t
  | Data of string  (* bytes, read-only, beside the code *)
  | Align of int  (* zeros up to the next multiple of [n] *)
  | Bss of string * int  (* a label and its bytes (a multiple of 8), zeroed, read-write *)

(* The block: its bytes, each label's offset, and each function's start and
   size, in order; then the zeroed words, from [bss_at] (an offset from the
   block's start, past its end), [bss_size] bytes. *)
type assembled = { bytes : string; labels : (string, int) Hashtbl.t; functions : (string * int * int) list; bss_at : int; bss_size : int }

let page = 0x1000

let assembled ?(code_at = 0) (items : item list) : assembled =
  let b = Buffer.create 4096 in
  let labels = Hashtbl.create 64 in
  let define label at =
    if Hashtbl.mem labels label then failwith ("x86 bug: the label " ^ label ^ " placed twice");
    Hashtbl.replace labels label at
  in
  (* Each rel32's place in the block and the end of its instruction. *)
  let patches = ref [] in
  let functions = ref [] and open_function = ref None and bss = ref [] in
  let close_function () =
    match !open_function with
    | Some (name, start) -> functions := (name, start, Buffer.length b - start) :: !functions; open_function := None
    | None -> ()
  in
  List.iter
    (fun item ->
      match item with
      | Function name -> close_function (); define name (Buffer.length b); open_function := Some (name, Buffer.length b)
      | Label label ->
          if not (String.contains label '.') then failwith ("x86 bug: the label " ^ label ^ " holds no . (a kava name could meet it)");
          define label (Buffer.length b)
      | Instruction i ->
          let start = Buffer.length b in
          let encoded = Encode.instruction i in
          Buffer.add_string b encoded.bytes;
          List.iter (fun (f : Encode.fixup) -> patches := (start + f.at, Buffer.length b, f.label) :: !patches) encoded.fixups
      | Data bytes -> close_function (); Buffer.add_string b bytes
      | Align n -> close_function (); while Buffer.length b mod n <> 0 do Buffer.add_char b '\000' done
      | Bss (label, size) ->
          if size <= 0 || size mod 8 <> 0 then failwith (Printf.sprintf "x86 bug: %s's %d bytes (a positive multiple of 8)" label size);
          bss := (label, size) :: !bss)
    items;
  close_function ();
  let ends = Buffer.length b in
  let bss_at = ((code_at + ends + page - 1) / page * page) - code_at in
  let bss_size =
    List.fold_left
      (fun at (label, size) ->
        if not (String.contains label '.') then failwith ("x86 bug: the label " ^ label ^ " holds no . (a kava name could meet it)");
        define label (bss_at + at);
        at + size)
      0 (List.rev !bss)
  in
  let bytes = Buffer.to_bytes b in
  List.iter
    (fun (at, ends, label) ->
      match Hashtbl.find_opt labels label with
      | Some target -> Bytes.set_int32_le bytes at (Int32.of_int (target - ends))
      | None -> failwith ("x86 bug: no label " ^ label))
    !patches;
  { bytes = Bytes.to_string bytes; labels; functions = List.rev !functions; bss_at; bss_size }
