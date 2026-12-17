(* Instructions, labels and data placed one after another into one block
   of code, each rel32 patched once every label's place is known. Every
   jump, call and rip-relative address is a rel32 (X86_instr), so each
   item's size is known when it is met: one pass places, one patches.

   A function starts at its Function item, which is also a label, and ends
   at the next Function or Data item or the block's end: the symbols the
   ELF writer gives perf and gdb (Elf.executable). *)

type item =
  | Function of string
  | Label of string
  | Instruction of X86_instr.t
  | Data of string  (* bytes, read-only, beside the code *)
  | Align of int  (* zeros up to the next multiple of [n] *)

(* The block: its bytes, each label's offset, and each function's start and
   size, in order. *)
type assembled = { bytes : string; labels : (string, int) Hashtbl.t; functions : (string * int * int) list }

let assembled (items : item list) : assembled =
  let b = Buffer.create 4096 in
  let labels = Hashtbl.create 64 in
  let define label =
    if Hashtbl.mem labels label then failwith ("x86 bug: the label " ^ label ^ " placed twice");
    Hashtbl.replace labels label (Buffer.length b)
  in
  (* Each rel32's place in the block and the end of its instruction. *)
  let patches = ref [] in
  let functions = ref [] and open_function = ref None in
  let close_function () =
    match !open_function with
    | Some (name, start) -> functions := (name, start, Buffer.length b - start) :: !functions; open_function := None
    | None -> ()
  in
  List.iter
    (fun item ->
      match item with
      | Function name -> close_function (); define name; open_function := Some (name, Buffer.length b)
      | Label label -> define label
      | Instruction i ->
          let start = Buffer.length b in
          let encoded = Encode.instruction i in
          Buffer.add_string b encoded.bytes;
          List.iter (fun (f : Encode.fixup) -> patches := (start + f.at, Buffer.length b, f.label) :: !patches) encoded.fixups
      | Data bytes -> close_function (); Buffer.add_string b bytes
      | Align n -> while Buffer.length b mod n <> 0 do Buffer.add_char b '\000' done)
    items;
  close_function ();
  let bytes = Buffer.to_bytes b in
  List.iter
    (fun (at, ends, label) ->
      match Hashtbl.find_opt labels label with
      | Some target -> Bytes.set_int32_le bytes at (Int32.of_int (target - ends))
      | None -> failwith ("x86 bug: no label " ^ label))
    !patches;
  { bytes = Bytes.to_string bytes; labels; functions = List.rev !functions }
