module Label = struct
  (* [builder] is its builder's own token, compared physically, so a label
     is good only in the builder that made it; [serial] tells it from every
     other label that builder made; [level] is how many blocks were open
     outside it. *)
  type t = { builder : unit ref; serial : int; level : int }
end

type opened = Opened_block | Opened_loop | Opened_if | Opened_else

type t = {
  (* This builder's token, a fresh allocation each, which its labels
     carry. *)
  token : unit ref;
  mutable instructions : Wasm_instr.t array;
  mutable count : int;
  (* The open blocks, outermost first: each one's label serial and kind. *)
  mutable serials : int array;
  mutable kinds : opened array;
  mutable depth : int;
  mutable next_serial : int;
}

let create () = {
  token = ref ();
  instructions = Array.make 16 Wasm_instr.Nop;
  count = 0;
  serials = Array.make 8 0;
  kinds = Array.make 8 Opened_block;
  depth = 0;
  next_serial = 0;
}

let push code instruction =
  if code.count = Array.length code.instructions then begin
    let grown = Array.make (2 * code.count) Wasm_instr.Nop in
    Array.blit code.instructions 0 grown 0 code.count;
    code.instructions <- grown
  end;
  code.instructions.(code.count) <- instruction;
  code.count <- code.count + 1

let add code (instruction : Wasm_instr.t) =
  match instruction with
  | Block _ | Loop _ | If _ | Else | End | Br _ | Br_if _ | Br_table _ ->
    invalid_arg "Code.add: a structured instruction or a branch goes through its own function"
  | _ -> push code instruction

let open_label code opened instruction =
  if code.depth = Array.length code.serials then begin
    let serials = Array.make (2 * code.depth) 0 in
    let kinds = Array.make (2 * code.depth) Opened_block in
    Array.blit code.serials 0 serials 0 code.depth;
    Array.blit code.kinds 0 kinds 0 code.depth;
    code.serials <- serials;
    code.kinds <- kinds
  end;
  let label = { Label.builder = code.token; serial = code.next_serial; level = code.depth } in
  code.next_serial <- code.next_serial + 1;
  code.serials.(code.depth) <- label.serial;
  code.kinds.(code.depth) <- opened;
  code.depth <- code.depth + 1;
  push code instruction;
  label

let block code block_type = open_label code Opened_block (Wasm_instr.Block block_type)
let loop code block_type = open_label code Opened_loop (Wasm_instr.Loop block_type)
let if_ code block_type = open_label code Opened_if (Wasm_instr.If block_type)

let is_open code (label : Label.t) : bool =
  label.builder == code.token && label.level < code.depth && code.serials.(label.level) = label.serial

(* The depth a branch to [label] has now: 0 for the innermost open block. *)
let branch_depth code what (label : Label.t) =
  if not (is_open code label) then
    invalid_arg (Printf.sprintf "Code.%s: the label's block is closed, or the label is another builder's" what);
  code.depth - 1 - label.level

let is_innermost code (label : Label.t) : bool = is_open code label && label.level = code.depth - 1

let else_ code label =
  if not (is_innermost code label && code.kinds.(code.depth - 1) = Opened_if) then
    invalid_arg "Code.else_: the label is not the innermost open if";
  code.kinds.(code.depth - 1) <- Opened_else;
  push code Wasm_instr.Else

let end_ code label =
  if not (is_innermost code label) then invalid_arg "Code.end_: the label is not the innermost open block";
  code.depth <- code.depth - 1;
  push code Wasm_instr.End

let br code label = push code (Wasm_instr.Br (branch_depth code "br" label))
let br_if code label = push code (Wasm_instr.Br_if (branch_depth code "br_if" label))

let br_table code labels default =
  let depths = Array.map (branch_depth code "br_table") labels in
  push code (Wasm_instr.Br_table (depths, branch_depth code "br_table" default))

(* Spans (code.mli). A rewind may not drop a block's opening or closing:
   the open blocks' records would no longer match the code. *)
let length code = code.count

let span code ~start ~stop =
  if start < 0 || stop < start || stop > code.count then invalid_arg "Code.span: not a span of the code";
  Array.sub code.instructions start (stop - start)

let rewind code start =
  if start < 0 || start > code.count then invalid_arg "Code.rewind: not a place in the code";
  for i = start to code.count - 1 do
    match code.instructions.(i) with
    | Block _ | Loop _ | If _ | Else | End -> invalid_arg "Code.rewind: the span opens or closes a block"
    | _ -> ()
  done;
  code.count <- start

let instructions code =
  if code.depth > 0 then invalid_arg (Printf.sprintf "Code.instructions: %d blocks are still open" code.depth);
  Array.sub code.instructions 0 code.count
