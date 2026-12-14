(* Heap.Items (vm/heap.ml), an array's items written in place: a random
   walk of writes, pushes, pops and replacements held to a model (a plain
   OCaml array copied at each step), with listed_range held to
   Rlist.sublist's clipping, and the copies' independence. *)

module I = Heap.Items

let failures = ref 0
let checks = ref 0

let check what truth =
  incr checks;
  if not truth then begin
    incr failures;
    Printf.printf "FAIL %s\n" what
  end

let numbers (listed : Heap.value Roc.Rlist.t) : float list =
  List.rev (Roc.Rlist.fold_left (fun out (v : Heap.value) -> (match v with Heap.Number n -> n | _ -> nan) :: out) [] listed)

let rlist_of (model : float list) : Heap.value Roc.Rlist.t = Roc.Rlist.of_list (List.rev (List.rev_map (fun n -> Heap.Number n) model))

(* Copies are independent: of_list copies the list, listed copies the
   items, so a later write shows in neither. *)
let () =
  let source = rlist_of [ 1.0; 2.0 ] in
  let items = I.of_list source in
  let before = I.listed items in
  I.written items 0 (Heap.Number 9.0);
  check "the list given to of_list keeps its values" (numbers source = [ 1.0; 2.0 ]);
  check "a listed copy keeps its values" (numbers before = [ 1.0; 2.0 ]);
  check "the write is read" (I.value_at items 0 = Heap.Number 9.0);
  check "a read past the end is Undefined" (I.value_at items 2 = Heap.Undefined);
  check "a read before the start is Undefined" (I.value_at items (-1) = Heap.Undefined);
  I.last_dropped (I.of_list Roc.Rlist.empty);
  check "a write past the end crashes" (match I.written items 3 Heap.Null with () -> false | exception _ -> true)

let () =
  Random.init 2026;
  let items = I.of_list Roc.Rlist.empty in
  let model = ref [] in
  for step = 1 to 3000 do
    let n = float_of_int step in
    let count = List.length !model in
    (match Random.int 6 with
     | 0 | 1 ->
       let position = Random.int (count + 1) in
       I.written items position (Heap.Number n);
       model := if position = count then !model @ [ n ] else List.mapi (fun i x -> if i = position then n else x) !model
     | 2 ->
       let more = List.init (Random.int 4) (fun k -> n +. float_of_int k) in
       I.pushed items (rlist_of more);
       model := !model @ more
     | 3 ->
       I.last_dropped items;
       if count > 0 then model := List.filteri (fun i _ -> i < count - 1) !model
     | 4 when Random.int 20 = 0 ->
       let fresh = List.init (Random.int 50) (fun k -> n +. float_of_int k) in
       I.replaced items (rlist_of fresh);
       model := fresh
     | _ -> ());
    check (Printf.sprintf "step %d count" step) (I.count items = List.length !model);
    if step mod 50 = 0 then begin
      check (Printf.sprintf "step %d listed" step) (numbers (I.listed items) = !model);
      let start = Random.int (List.length !model + 3) - 1 in
      let len = Random.int (List.length !model + 3) - 1 in
      check (Printf.sprintf "step %d listed_range %d %d" step start len)
        (numbers (I.listed_range items ~start ~len) = numbers (Roc.Rlist.sublist (rlist_of !model) ~start:(max 0 start) ~len:(max 0 len)))
    end
  done

let () =
  Printf.printf "items: %d of %d checks pass\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
