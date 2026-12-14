(* The ops rope (vm/emitted_ops.ml): a long rope leaning either way finishes
   without the stack, in order; breaks, continues and optional links
   resolve to the jumps the eager patching gave, the innermost breakable of
   a target and the innermost chain winning. *)

open Roc
open Emitted_ops

let failures = ref 0
let passed = ref 0

let check what ok =
  if ok then incr passed
  else begin
    incr failures;
    Printf.printf "FAIL %s\n" what
  end

let finished_list rope = Rlist.to_list (finished rope)

let pushed k = Do (Bytecode.Push_number (float_of_int k))

let () =
  let n = 300_000 in
  let left = ref empty in
  for k = 0 to n - 1 do left := append !left (pushed k) done;
  let right = ref empty in
  for k = n - 1 downto 0 do right := concat (of_list [ pushed k ]) !right done;
  let in_order rope =
    let ops = Rlist.to_array (finished rope) in
    let ok = ref (Array.length ops = n) in
    Array.iteri (fun k op -> if op <> Bytecode.Push_number (float_of_int k) then ok := false) ops;
    !ok
  in
  check "a left-leaning rope of 300000 finishes in order" (len !left = n && in_order !left);
  check "a right-leaning rope of 300000 finishes in order" (len !right = n && in_order !right);
  check "first_items reads the first two of a long rope" (first_items !right 2 = [ pushed 0; pushed 1 ]);
  (* A loop body at offset 1 of a frame whose exit is 4 and next 0: the
     break at position 2 jumps forward 1, the continue at 3 loops back 4. *)
  let body = of_list [ pushed 0; Exit 7; Next 7 ] in
  let framed = concat (of_list [ pushed 9 ]) (resolved_breakable body ~offset:1 ~exit:4 ~next:(Some 0) ~target:7) in
  check "a break jumps forward and a continue loops back" (finished_list framed = [ Bytecode.Push_number 9.0; Bytecode.Push_number 0.0; Bytecode.Jump 1; Bytecode.Loop 4 ]);
  (* An inner breakable of the same target wins inside it; the outer one
     resolves the break after it. *)
  let inner = resolved_breakable (of_list [ Exit 3 ]) ~offset:0 ~exit:1 ~next:None ~target:3 in
  let outer = resolved_breakable (append inner (Exit 3)) ~offset:0 ~exit:3 ~next:None ~target:3 in
  check "the innermost breakable of a target wins" (finished_list outer = [ Bytecode.Jump 0; Bytecode.Jump 1 ]);
  (* A chain's short jumps to the chain's end; an inner chain's to its own. *)
  let inner_chain = resolved_chain (of_list [ Short; pushed 1 ]) in
  let chain = resolved_chain (concat (of_list [ Short ]) (append inner_chain (pushed 2))) in
  check "each short jumps to its own chain's end" (finished_list chain = [ Bytecode.Short_if_nullish 3; Bytecode.Short_if_nullish 1; Bytecode.Push_number 1.0; Bytecode.Push_number 2.0 ]);
  Printf.printf "%d of %d checks passed\n" !passed (!passed + !failures);
  if !failures > 0 then exit 1
