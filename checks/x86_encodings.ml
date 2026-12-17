(* The x86 encoder's check (scripts/x86_encodings.shale), both ways, with
   GNU binutils as the oracle, never in the product: each case is an
   instruction of X86_instr, the text GNU as assembles for it (Intel
   syntax), and the text objdump gives for its bytes. Forward: as
   assembles every case with an as text, and objdump's listing of that
   object must hold our bytes for each, in order. Backward: objdump
   disassembles our bytes for every case (the ones reaching a label too,
   whose rel32 as would leave to a relocation), and each instruction's text
   must be the case's. The cases sweep the encoding's corners: every
   register in each form, bases needing a SIB (rsp, r12) or a disp8 of 0
   (rbp, r13), displacements at the edges of 8 and 32 bits, every scale,
   an index with no base, immediates at the edges of a byte, the
   accumulator's short forms, and every condition.

   Usage: x86_encodings write <folder> (cases.s, cases.bin, forward.txt),
   then, with objdump's listings of as's object (as.dump) and of
   cases.bin (ours.dump) in the folder, x86_encodings compare <folder>,
   which prints `X86 ENCODINGS: f of F assembled by as to our bytes; b of
   B disassembled by objdump to their text` and exits 1 on any
   difference. *)

open X86_backend
open X86_instr

type case = { instruction : X86_instr.t; as_text : string option; objdump_text : string }

let hex n = Printf.sprintf "0x%x" n
let hex64 (n : int64) = Printf.sprintf "0x%Lx" n

(* An immediate as objdump writes it for a 64-bit operation: sign-extended to 64 bits. *)
let immediate64 (n : int32) = hex64 (Int64.of_int32 n)

let r64 = Register.name64
let r32 = Register.name32

(* A memory operand's text: as's ([+8], [-8]) and objdump's ([+0x8], [-0x8], and [rbp+0x0]). *)
let memory_texts ({ base; index; displacement } : memory) =
  let d = Int32.to_int displacement in
  let index_part = match index with Some (i, s) -> Printf.sprintf "%s*%d" (r64 i) s | None -> "" in
  let parts = match base, index with Some b, Some _ -> r64 b ^ "+" ^ index_part | Some b, None -> r64 b | None, Some _ -> index_part | None, None -> "" in
  let as_text = if d = 0 then Printf.sprintf "[%s]" parts else if d > 0 then Printf.sprintf "[%s+%d]" parts d else Printf.sprintf "[%s%d]" parts d in
  let forced_zero : bool =
    match base with None -> true | Some b -> Register.low_bits b = 5
  in
  let objdump_text =
    if d = 0 && not forced_zero then Printf.sprintf "[%s]" parts
    else if d >= 0 then Printf.sprintf "[%s+%s]" parts (hex d)
    else Printf.sprintf "[%s-%s]" parts (hex (-d))
  in
  (as_text, objdump_text)

let registers = Register.all

let memories =
  let bases = registers in
  let displacements = [ 0l; 8l; -8l; 127l; 128l; -128l; -129l; 0x12345l ] in
  let plain = Long_lists.concat_map (fun b -> Long_lists.map (fun d -> { base = Some b; index = None; displacement = d }) displacements) bases in
  let indexed =
    Long_lists.concat_map
      (fun b ->
        Long_lists.concat_map
          (fun i -> Long_lists.concat_map (fun s -> Long_lists.map (fun d -> { base = Some b; index = Some (i, s); displacement = d }) [ 0l; 16l ]) [ 1; 2; 4; 8 ])
          Register.[ Rcx; R9; Rbp ])
      Register.[ Rax; Rbp; Rsp; R12; R13 ]
  in
  let baseless = Long_lists.map (fun (i, d) -> { base = None; index = Some (i, 8); displacement = d }) Register.[ (R10, 16l); (Rcx, 0l); (R13, -8l) ] in
  Long_lists.concat_map Fun.id [ plain; indexed; baseless ]

let alus = [ (Add, "add"); (Or, "or"); (And, "and"); (Sub, "sub"); (Xor, "xor"); (Cmp, "cmp") ]

let conditions =
  [ (O, "jo"); (No, "jno"); (B, "jb"); (Ae, "jae"); (E, "je"); (Ne, "jne"); (Be, "jbe"); (A, "ja");
    (S, "js"); (Ns, "jns"); (P, "jp"); (Np, "jnp"); (L, "jl"); (Ge, "jge"); (Le, "jle"); (G, "jg") ]

let case ?as_text instruction objdump_text = { instruction; as_text; objdump_text }
let both instruction as_text objdump_text = case ~as_text instruction objdump_text

let cases : case list =
  let per_register =
    Long_lists.concat_map
      (fun r ->
        [
          both (Mov_r32_imm (r, 1l)) (Printf.sprintf "mov %s, 1" (r32 r)) (Printf.sprintf "mov %s,0x1" (r32 r));
          both (Mov_r64_simm (r, -1l)) (Printf.sprintf "mov %s, -1" (r64 r)) (Printf.sprintf "mov %s,0xffffffffffffffff" (r64 r));
          both (Movabs (r, 0x123456789AL)) (Printf.sprintf "movabs %s, 0x123456789a" (r64 r)) (Printf.sprintf "movabs %s,0x123456789a" (r64 r));
          both (Push r) (Printf.sprintf "push %s" (r64 r)) (Printf.sprintf "push %s" (r64 r));
          both (Pop r) (Printf.sprintf "pop %s" (r64 r)) (Printf.sprintf "pop %s" (r64 r));
        ])
      registers
  in
  let pairs = Register.[ (Rax, Rbx); (R8, Rax); (Rax, R15); (R12, R13); (Rsp, Rbp); (Rdi, Rsi) ] in
  let moves = Long_lists.map (fun (d, s) -> both (Mov_rr (d, s)) (Printf.sprintf "mov %s, %s" (r64 d) (r64 s)) (Printf.sprintf "mov %s,%s" (r64 d) (r64 s))) pairs in
  let memory_cases =
    Long_lists.concat_map
      (fun m ->
        let as_m, dump_m = memory_texts m in
        Long_lists.concat_map
          (fun r ->
            [
              both (Load (r, Memory m)) (Printf.sprintf "mov %s, QWORD PTR %s" (r64 r) as_m) (Printf.sprintf "mov %s,QWORD PTR %s" (r64 r) dump_m);
              both (Store (Memory m, r)) (Printf.sprintf "mov QWORD PTR %s, %s" as_m (r64 r)) (Printf.sprintf "mov QWORD PTR %s,%s" dump_m (r64 r));
              both (Lea (r, Memory m)) (Printf.sprintf "lea %s, %s" (r64 r) as_m) (Printf.sprintf "lea %s,%s" (r64 r) dump_m);
            ])
          Register.[ Rax; R9 ])
      memories
  in
  let alu_cases =
    Long_lists.concat_map
      (fun (op, name) ->
        Long_lists.append
          (Long_lists.map (fun (d, s) -> both (Alu_rr (op, d, s)) (Printf.sprintf "%s %s, %s" name (r64 d) (r64 s)) (Printf.sprintf "%s %s,%s" name (r64 d) (r64 s))) pairs)
          (Long_lists.concat_map
            (fun r ->
              Long_lists.map
                (fun n -> both (Alu_ri (op, r, n)) (Printf.sprintf "%s %s, %ld" name (r64 r) n) (Printf.sprintf "%s %s,%s" name (r64 r) (immediate64 n)))
                [ 1l; -1l; 127l; 128l; -128l; -129l; 100000l; -100000l ])
            Register.[ Rax; Rcx; R11 ]))
      alus
  in
  let multiplies = Long_lists.map (fun (d, s) -> both (Imul_rr (d, s)) (Printf.sprintf "imul %s, %s" (r64 d) (r64 s)) (Printf.sprintf "imul %s,%s" (r64 d) (r64 s))) pairs in
  let plain = [ both Ret "ret" "ret"; both Syscall "syscall" "syscall" ] in
  (* Reaching the label "here", the block's first byte: backward only. *)
  let labelled =
    Long_lists.concat_map Fun.id
      [
        [ case (Call "here") "call 0x0"; case (Jmp "here") "jmp 0x0" ];
        Long_lists.map (fun (c, name) -> case (Jcc (c, "here")) (name ^ " 0x0")) conditions;
        [ case (Lea (Register.Rsi, Rip_label "here")) "lea rsi,[rip+REL]"; case (Load (Register.R9, Rip_label "here")) "mov r9,QWORD PTR [rip+REL]";
          case (Store (Rip_label "here", Register.Rax)) "mov QWORD PTR [rip+REL],rax" ];
      ]
  in
  Long_lists.concat_map Fun.id [ per_register; moves; memory_cases; alu_cases; multiplies; plain; labelled ]

(* Where [needle] first starts in [s], or None. *)
let substring_at s needle =
  let n = String.length needle and m = String.length s in
  let rec look i = if i + n > m then None else if String.sub s i n = needle then Some i else look (i + 1) in
  look 0

let to_hex s = String.concat " " (List.init (String.length s) (fun i -> Printf.sprintf "%02x" (Char.code s.[i])))

(* Whitespace run to one space, objdump's comment (# ...) left out. *)
let normalized text =
  let text = match String.index_opt text '#' with Some i -> String.sub text 0 i | None -> text in
  String.concat " " (List.filter (( <> ) "") (String.split_on_char ' ' (String.map (fun c -> if c = '\t' then ' ' else c) text)))

(* objdump -d's instruction lines: (bytes as hex, text). *)
let listing path =
  In_channel.with_open_bin path In_channel.input_all |> String.split_on_char '\n'
  |> List.filter_map (fun line ->
         match String.split_on_char '\t' line with
         | address :: bytes :: text :: rest when String.length (String.trim address) > 1 && String.ends_with ~suffix:":" (String.trim address) ->
             Some (String.trim bytes, normalized (String.concat " " (text :: rest)))
         | _ -> None)

let () =
  match Sys.argv with
  | [| _; "write"; folder |] ->
      let s = Buffer.create 4096 and forward = Buffer.create 4096 in
      Buffer.add_string s ".intel_syntax noprefix\n";
      List.iter
        (fun c ->
          match c.as_text with
          | Some text ->
              Buffer.add_string s (text ^ "\n");
              Buffer.add_string forward (to_hex (Encode.instruction c.instruction).bytes ^ "\n")
          | None -> ())
        cases;
      let block = Assembly.assembled (Assembly.Label "here" :: Long_lists.map (fun c -> Assembly.Instruction c.instruction) cases) in
      Out_channel.with_open_bin (Filename.concat folder "cases.s") (fun o -> Buffer.output_buffer o s);
      Out_channel.with_open_bin (Filename.concat folder "forward.txt") (fun o -> Buffer.output_buffer o forward);
      Out_channel.with_open_bin (Filename.concat folder "cases.bin") (fun o -> output_string o block.bytes)
  | [| _; "compare"; folder |] ->
      let failures = ref 0 in
      let ours_forward = List.filter (( <> ) "") (String.split_on_char '\n' (In_channel.with_open_bin (Filename.concat folder "forward.txt") In_channel.input_all)) in
      let as_listing = listing (Filename.concat folder "as.dump") in
      let forward_cases = List.filter (fun c -> c.as_text <> None) cases in
      if List.length as_listing <> List.length ours_forward then begin
        incr failures;
        Printf.printf "DIFFER as's listing has %d instructions, ours %d\n" (List.length as_listing) (List.length ours_forward)
      end;
      let forward_matched = ref 0 in
      List.iteri
        (fun i c ->
          match List.nth_opt as_listing i, List.nth_opt ours_forward i with
          | Some (bytes, _), Some ours when bytes = ours -> incr forward_matched
          | Some (bytes, _), Some ours -> incr failures; Printf.printf "DIFFER as %s: as %s, ours %s\n" (Option.get c.as_text) bytes ours
          | _ -> ())
        forward_cases;
      (* Backward: our block's listing, after the label at 0; a rip case's REL is its rel32, as objdump writes it. *)
      let ours_listing = listing (Filename.concat folder "ours.dump") in
      let backward_matched = ref 0 in
      if List.length ours_listing <> List.length cases then begin
        incr failures;
        Printf.printf "DIFFER objdump found %d instructions in our block, %d cases\n" (List.length ours_listing) (List.length cases)
      end;
      let offset = ref 0 in
      List.iteri
        (fun i c ->
          let size = String.length (Encode.instruction c.instruction).bytes in
          let ends = !offset + size in
          offset := ends;
          let expected =
            let marker = "+REL]" in
            match substring_at c.objdump_text marker with
            | Some at ->
                let rel = -ends in
                (* objdump writes a rip displacement as its 64 bits, a negative one as two's complement. *)
                let shown = Printf.sprintf "+0x%Lx]" (Int64.of_int rel) in
                String.sub c.objdump_text 0 at ^ shown ^ String.sub c.objdump_text (at + String.length marker) (String.length c.objdump_text - at - String.length marker)
            | None -> c.objdump_text
          in
          match List.nth_opt ours_listing i with
          | Some (_, text) when text = expected -> incr backward_matched
          | Some (bytes, text) -> incr failures; Printf.printf "DIFFER objdump of %s: %s, expected %s\n" bytes text expected
          | None -> ())
        cases;
      Printf.printf "X86 ENCODINGS: %d of %d assembled by as to our bytes; %d of %d disassembled by objdump to their text\n" !forward_matched
        (List.length forward_cases) !backward_matched (List.length cases);
      if !failures > 0 then exit 1
  | _ -> prerr_endline "usage: x86_encodings write|compare <folder>"; exit 2
