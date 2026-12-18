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

(* An immediate as objdump writes it for a 32-bit operation: its 32 bits, unsigned. *)
let immediate32 (n : int32) = Printf.sprintf "0x%lx" n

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
          (fun i -> Long_lists.concat_map (fun s -> Long_lists.map (fun d -> { base = Some b; index = Some (i, s); displacement = d }) [ 0l; 16l; 0x12345l ]) [ 1; 2; 4; 8 ])
          Register.[ Rcx; R9; Rbp; R12 ])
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
  let plain = [ both Ret "ret" "ret"; both Syscall "syscall" "syscall"; both Cqo "cqo" "cqo" ] in
  (* X2's forms: each one-register form over all 16 registers; setcc and
     movzx's byte register over all 16 (spl to dil need a REX prefix, or
     they are ah to bh). *)
  let shifts = [ (Shl, "shl"); (Shr, "shr"); (Sar, "sar") ] in
  let one_register =
    Long_lists.concat_map
      (fun r ->
        let q = r64 r and d = r32 r in
        Long_lists.concat_map Fun.id
          [
            [ both (Neg r) ("neg " ^ q) ("neg " ^ q); both (Neg32 r) ("neg " ^ d) ("neg " ^ d); both (Not32 r) ("not " ^ d) ("not " ^ d);
              both (Idiv r) ("idiv " ^ q) ("idiv " ^ q);
              both (Mul r) ("mul " ^ q) ("mul " ^ q);
              both (Setcc (E, r)) ("sete " ^ Register.name8 r) ("sete " ^ Register.name8 r);
              both (Movzx_r32_r8 (Register.Rax, r)) ("movzx eax, " ^ Register.name8 r) ("movzx eax," ^ Register.name8 r);
              both (Movzx_r32_r8 (r, Register.Rcx)) ("movzx " ^ d ^ ", cl") ("movzx " ^ d ^ ",cl");
              both (Movzx_r32_r8 (r, r)) (Printf.sprintf "movzx %s, %s" d (Register.name8 r)) (Printf.sprintf "movzx %s,%s" d (Register.name8 r)) ];
            Long_lists.concat_map
              (fun (s, name) ->
                [ both (Shift_cl (s, r)) (Printf.sprintf "%s %s, cl" name q) (Printf.sprintf "%s %s,cl" name q);
                  both (Shift32_cl (s, r)) (Printf.sprintf "%s %s, cl" name d) (Printf.sprintf "%s %s,cl" name d);
                  both (Shift_ri (s, r, 1)) (Printf.sprintf "%s %s, 1" name q) (Printf.sprintf "%s %s,1" name q);
                  both (Shift_ri (s, r, 63)) (Printf.sprintf "%s %s, 63" name q) (Printf.sprintf "%s %s,0x3f" name q);
                  both (Shift32_ri (s, r, 5)) (Printf.sprintf "%s %s, 5" name d) (Printf.sprintf "%s %s,0x5" name d) ])
              shifts;
          ])
      registers
  in
  let two_register =
    Long_lists.concat_map
      (fun (dst, src) ->
        let qd = r64 dst and qs = r64 src and dd = r32 dst and ds = r32 src in
        Long_lists.append
          [
            both (Movsxd (dst, src)) (Printf.sprintf "movsxd %s, %s" qd ds) (Printf.sprintf "movsxd %s,%s" qd ds);
            both (Mov32_rr (dst, src)) (Printf.sprintf "mov %s, %s" dd ds) (Printf.sprintf "mov %s,%s" dd ds);
            both (Test_rr (dst, src)) (Printf.sprintf "test %s, %s" qd qs) (Printf.sprintf "test %s,%s" qd qs);
            both (Imul32_rr (dst, src)) (Printf.sprintf "imul %s, %s" dd ds) (Printf.sprintf "imul %s,%s" dd ds);
            both (Cmov (E, dst, src)) (Printf.sprintf "cmove %s, %s" qd qs) (Printf.sprintf "cmove %s,%s" qd qs);
          ]
          (Long_lists.concat_map
             (fun n ->
               [ both (Imul_rri (dst, src, n)) (Printf.sprintf "imul %s, %s, %ld" qd qs n) (Printf.sprintf "imul %s,%s,%s" qd qs (immediate64 n));
                 both (Imul32_rri (dst, src, n)) (Printf.sprintf "imul %s, %s, %ld" dd ds n) (Printf.sprintf "imul %s,%s,%s" dd ds (immediate32 n)) ])
             [ 3l; -1l; 127l; 128l; -128l; -129l; 10000000l ]))
      pairs
  in
  let alu32_cases =
    Long_lists.concat_map
      (fun (op, name) ->
        Long_lists.append
          (Long_lists.map (fun (d, s) -> both (Alu32_rr (op, d, s)) (Printf.sprintf "%s %s, %s" name (r32 d) (r32 s)) (Printf.sprintf "%s %s,%s" name (r32 d) (r32 s))) pairs)
          (Long_lists.concat_map
             (fun r ->
               Long_lists.map
                 (fun n -> both (Alu32_ri (op, r, n)) (Printf.sprintf "%s %s, %ld" name (r32 r) n) (Printf.sprintf "%s %s,%s" name (r32 r) (immediate32 n)))
                 [ 1l; -1l; 128l; -129l; 2147483647l; -2147483648l ])
             Register.[ Rax; Rcx; R11 ]))
      alus
  in
  let per_condition =
    Long_lists.concat_map
      (fun (c, jname) ->
        let name = String.sub jname 1 (String.length jname - 1) in
        [ both (Setcc (c, Register.Rsi)) ("set" ^ name ^ " sil") ("set" ^ name ^ " sil");
          both (Cmov (c, Register.R9, Register.Rdx)) ("cmov" ^ name ^ " r9, rdx") ("cmov" ^ name ^ " r9,rdx") ])
      conditions
  in
  (* The review's edges: immediates at int32's edges and 0xffffffff. *)
  let bytes_moved =
    Long_lists.concat_map
      (fun r ->
        Long_lists.concat_map
          (fun m ->
            let as_m, dump_m = memory_texts m in
            [ both (Store_byte (Memory m, r)) (Printf.sprintf "mov BYTE PTR %s, %s" as_m (Register.name8 r)) (Printf.sprintf "mov BYTE PTR %s,%s" dump_m (Register.name8 r));
              both (Load_byte (r, Memory m)) (Printf.sprintf "movzx %s, BYTE PTR %s" (r32 r) as_m) (Printf.sprintf "movzx %s,BYTE PTR %s" (r32 r) dump_m) ])
          [ { base = Some Register.Rdi; index = Some (Register.Rax, 1); displacement = 0l }; { base = Some Register.Rsi; index = None; displacement = 0l };
            { base = Some Register.R13; index = None; displacement = -1l }; { base = Some Register.Rsp; index = None; displacement = 8l } ])
      registers
  in
  let edges =
    [
      both (Alu_ri (Add, Register.Rcx, 2147483647l)) "add rcx, 2147483647" "add rcx,0x7fffffff";
      both (Alu_ri (Sub, Register.Rcx, -2147483648l)) "sub rcx, -2147483648" "sub rcx,0xffffffff80000000";
      both (Alu_ri (Cmp, Register.Rax, -2147483648l)) "cmp rax, -2147483648" "cmp rax,0xffffffff80000000";
      both (Mov_r64_simm (Register.R12, 2147483647l)) "mov r12, 2147483647" "mov r12,0x7fffffff";
      both (Mov_r64_simm (Register.R12, -2147483648l)) "mov r12, -2147483648" "mov r12,0xffffffff80000000";
      both (Mov_r32_imm (Register.R13, -1l)) "mov r13d, 0xffffffff" "mov r13d,0xffffffff";
      both (Mov_r32_imm (Register.Rax, -2147483648l)) "mov eax, 0x80000000" "mov eax,0x80000000";
      both (Movabs (Register.Rbx, Int64.max_int)) "movabs rbx, 0x7fffffffffffffff" "movabs rbx,0x7fffffffffffffff";
    ]
  in
  (* Reaching the label check.there, the block's last byte: backward
     only, THERE its offset. *)
  let forward = [ case (Jmp "check.there") "jmp THERE"; case (Jcc (Ne, "check.there")) "jne THERE"; case (Call "check.there") "call THERE" ] in
  (* Reaching the label "check.here", the block's first byte: backward only. *)
  let labelled =
    Long_lists.concat_map Fun.id
      [
        [ case (Call "check.here") "call 0x0"; case (Jmp "check.here") "jmp 0x0" ];
        Long_lists.map (fun (c, name) -> case (Jcc (c, "check.here")) (name ^ " 0x0")) conditions;
        [ case (Lea (Register.Rsi, Rip_label "check.here")) "lea rsi,[rip+REL]"; case (Load (Register.R9, Rip_label "check.here")) "mov r9,QWORD PTR [rip+REL]";
          case (Store (Rip_label "check.here", Register.Rax)) "mov QWORD PTR [rip+REL],rax" ];
      ]
  in
  (* X3's float class: each SSE2 form over every xmm register (xmm8 to
     xmm15 need REX.R or REX.B, after the mandatory prefix), movsd through
     the memory operands' corners, and the moves between the classes over
     every general register. *)
  let x = Register.xmm_name in
  let floats =
    let xmm_pairs = Long_lists.map (fun r -> (r, List.nth Register.xmms ((Register.number r + 5) mod 16))) Register.xmms in
    let ops = [ Addsd; Subsd; Mulsd; Divsd; Sqrtsd; Ucomisd; Xorpd; Andpd ] in
    Long_lists.concat_map Fun.id
      [
        Long_lists.concat_map
          (fun (d, s) ->
            both (Movapd_rr (d, s)) (Printf.sprintf "movapd %s, %s" (x d) (x s)) (Printf.sprintf "movapd %s,%s" (x d) (x s))
            :: Long_lists.map
                 (fun op -> let n = float_op_name op in both (Float_rr (op, d, s)) (Printf.sprintf "%s %s, %s" n (x d) (x s)) (Printf.sprintf "%s %s,%s" n (x d) (x s)))
                 ops)
          xmm_pairs;
        Long_lists.concat_map
          (fun m ->
            let as_m, dump_m = memory_texts m in
            Long_lists.concat_map
              (fun r ->
                [ both (Movsd_load (r, Memory m)) (Printf.sprintf "movsd %s, QWORD PTR %s" (x r) as_m) (Printf.sprintf "movsd %s,QWORD PTR %s" (x r) dump_m);
                  both (Movsd_store (Memory m, r)) (Printf.sprintf "movsd QWORD PTR %s, %s" as_m (x r)) (Printf.sprintf "movsd QWORD PTR %s,%s" dump_m (x r)) ])
              Register.[ Xmm0; Xmm9 ])
          memories;
        Long_lists.concat_map
          (fun r ->
            let xr = List.nth Register.xmms ((Register.number r * 7) mod 16) in
            [ both (Cvtsi2sd (xr, r)) (Printf.sprintf "cvtsi2sd %s, %s" (x xr) (r64 r)) (Printf.sprintf "cvtsi2sd %s,%s" (x xr) (r64 r));
              both (Cvttsd2si (r, xr)) (Printf.sprintf "cvttsd2si %s, %s" (r64 r) (x xr)) (Printf.sprintf "cvttsd2si %s,%s" (r64 r) (x xr));
              both (Movq_to_xmm (xr, r)) (Printf.sprintf "movq %s, %s" (x xr) (r64 r)) (Printf.sprintf "movq %s,%s" (x xr) (r64 r));
              both (Movq_of_xmm (r, xr)) (Printf.sprintf "movq %s, %s" (r64 r) (x xr)) (Printf.sprintf "movq %s,%s" (r64 r) (x xr)) ])
          registers;
        [ case (Movsd_load (Register.Xmm12, Rip_label "check.here")) "movsd xmm12,QWORD PTR [rip+REL]" ];
        (* rt.remainder's x87 forms. *)
        [ both Fstp_top "fstp st(0)" "fstp st(0)"; both Fprem "fprem" "fprem"; both Fnstsw_ax "fnstsw ax" "fnstsw ax" ];
        Long_lists.concat_map
          (fun m ->
            let as_m, dump_m = memory_texts m in
            [ both (Fld_m64 (Memory m)) ("fld QWORD PTR " ^ as_m) ("fld QWORD PTR " ^ dump_m);
              both (Fstp_m64 (Memory m)) ("fstp QWORD PTR " ^ as_m) ("fstp QWORD PTR " ^ dump_m) ])
          memories;
      ]
  in
  Long_lists.concat_map Fun.id [ per_register; moves; memory_cases; alu_cases; multiplies; plain; one_register; two_register; alu32_cases; per_condition; bytes_moved; edges; labelled; forward; floats ]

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
      let block =
        Assembly.assembled
          (Long_lists.concat_map Fun.id [ [ Assembly.Label "check.here" ]; Long_lists.map (fun c -> Assembly.Instruction c.instruction) cases; [ Assembly.Label "check.there" ] ])
      in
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
      let block_size = List.fold_left (fun n c -> n + String.length (Encode.instruction c.instruction).bytes) 0 cases in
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
            | None -> (
                (* A forward case's THERE is the block's end, check.there. *)
                match substring_at c.objdump_text "THERE" with
                | Some at -> String.sub c.objdump_text 0 at ^ hex block_size
                | None -> c.objdump_text)
          in
          match List.nth_opt ours_listing i with
          | Some (_, text) when text = expected -> incr backward_matched
          | Some (bytes, text) -> incr failures; Printf.printf "DIFFER objdump of %s: %s, expected %s\n" bytes text expected
          | None -> ())
        cases;
      (* The refused forms: Encode refuses each (rsp is no index). *)
      List.iter
        (fun (what, i) ->
          match Encode.instruction i with
          | _ -> incr failures; Printf.printf "DIFFER %s: encoded, but it must be refused\n" what
          | exception Invalid_argument _ -> ())
        [
          ("rsp as an index", Load (Register.Rax, Memory { base = Some Register.Rbx; index = Some (Register.Rsp, 1); displacement = 0l }));
          ("rsp as an index with no base", Lea (Register.Rax, Memory { base = None; index = Some (Register.Rsp, 8); displacement = 0l }));
          ("a shift by 64", Shift_ri (Shl, Register.Rax, 64));
          ("a 32-bit shift by 32", Shift32_ri (Sar, Register.Rax, 32));
          ("an xmm register in a general form", Mov_rr (Register.Rax, Register.Xmm1));
          ("a general register in an SSE form", Float_rr (Addsd, Register.Xmm0, Register.Rcx));
          ("an xmm register as a memory base", Movsd_load (Register.Xmm0, Memory { base = Some Register.Xmm3; index = None; displacement = 0l }));
          ("cvtsi2sd's operands swapped", Cvtsi2sd (Register.Rax, Register.Xmm2));
        ];
      Printf.printf "X86 ENCODINGS: %d of %d assembled by as to our bytes; %d of %d disassembled by objdump to their text\n" !forward_matched
        (List.length forward_cases) !backward_matched (List.length cases);
      if !failures > 0 then exit 1
  | _ -> prerr_endline "usage: x86_encodings write|compare <folder>"; exit 2
