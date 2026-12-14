(* Heap.Properties (vm/heap.ml), an object's own properties: each rule
   beside its near miss, and a random walk of writes held to a model, a
   plain list in first-write order, across the size where the index is
   built. *)

module P = Heap.Properties

let failures = ref 0
let checks = ref 0

let check what truth =
  incr checks;
  if not truth then begin
    incr failures;
    Printf.printf "FAIL %s\n" what
  end

let number_of (v : Heap.value) : float = match v with Heap.Number n -> n | _ -> nan

let keys_of (properties : P.t) : string list =
  List.rev (Roc.Rlist.fold_left (fun out (p : Heap.property) -> p.key :: out) [] (P.listed properties))

(* Rewriting a key keeps its place; a new key goes last. *)
let () =
  let p = P.created () in
  check "a new object is empty" (P.is_empty p);
  P.written p "b" (Heap.Number 1.0);
  P.written p "a" (Heap.Number 2.0);
  P.written p "b" (Heap.Number 3.0);
  check "not empty once written" (not (P.is_empty p));
  check "a rewrite keeps the first place" (keys_of p = [ "b"; "a" ]);
  check "a rewrite's value is read" (P.found p "b" = Some (Heap.Number 3.0));
  check "a missing key is None" (P.found p "c" = None);
  check "a key differing by a byte is missing" (P.found p "bb" = None)

(* of_list writes in order: a repeated key keeps its first place, its last
   value. *)
let () =
  let listed = Roc.Rlist.of_list [ ({ key = "x"; value = Heap.Number 1.0 } : Heap.property); { key = "y"; value = Heap.Number 2.0 }; { key = "x"; value = Heap.Number 5.0 } ] in
  let p = P.of_list listed in
  check "of_list keeps first places" (keys_of p = [ "x"; "y" ]);
  check "of_list keeps last values" (P.found p "x" = Some (Heap.Number 5.0))

(* A random walk over 60 keys, past the index's threshold, held to the
   model at every step. *)
let () =
  Random.init 2026;
  let p = P.created () in
  let model = ref [] in
  for step = 1 to 4000 do
    let key = "k" ^ string_of_int (Random.int 60) in
    if Random.int 3 = 0 then begin
      let expected = match List.assoc_opt key !model with Some n -> Some (Heap.Number n) | None -> None in
      check (Printf.sprintf "step %d reads %s" step key) (P.found p key = expected)
    end else begin
      let n = float_of_int step in
      P.written p key (Heap.Number n);
      if List.mem_assoc key !model then model := List.rev (List.rev_map (fun (k, v) -> if k = key then (k, n) else (k, v)) !model)
      else model := List.rev ((key, n) :: List.rev !model)
    end
  done;
  check "the walk's order is first-write order" (keys_of p = List.rev (List.rev_map fst !model));
  let sum = P.fold_values p 0.0 (fun acc v -> acc +. number_of v) in
  check "fold_values visits every value once" (sum = List.fold_left (fun acc (_, n) -> acc +. n) 0.0 !model)

let () =
  Printf.printf "properties: %d of %d checks pass\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
