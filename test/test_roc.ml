(* Tests for the support library: each builtin in docs/builtins.md, with its
   edge cases. *)

open Roc

let failures = ref 0
let checks = ref 0

let check name ok =
  incr checks;
  if not ok then begin
    incr failures;
    Printf.printf "FAIL: %s\n" name
  end

let crashes name f =
  incr checks;
  match f () with
  | _ ->
    incr failures;
    Printf.printf "FAIL (no crash): %s\n" name
  | exception Crash.Crash _ -> ()

let items t =
  let out = ref [] in
  Rlist.iter t (fun x -> out := x :: !out);
  List.rev !out

let ints n = List.init n (fun i -> i)

let rlist_tests () =
  let eq = Int.equal in
  (* Sizes around each boundary of the trie: the tail, one level, two. *)
  List.iter
    (fun n ->
      let t = Rlist.of_list (ints n) in
      check (Printf.sprintf "len %d" n) (Rlist.len t = n);
      check (Printf.sprintf "items %d" n) (items t = ints n);
      check (Printf.sprintf "every get %d" n)
        (List.for_all (fun i -> Rlist.get t i = Ok i) (ints n));
      check (Printf.sprintf "get at the end %d" n) (Rlist.get t n = Error `OutOfBounds))
    [ 0; 1; 31; 32; 33; 64; 1055; 1056; 1057; 1088; 32800; 32801; 33000 ];
  check "get -1" (Rlist.get (Rlist.of_list [ 1 ]) (-1) = Error `OutOfBounds);
  (* Value semantics: appending to a list leaves it as it was. *)
  let base = Rlist.of_list (ints 1056) in
  let longer = Rlist.append base 99 in
  let other = Rlist.append base 77 in
  check "the old list is unchanged" (Rlist.len base = 1056 && Rlist.get base 1055 = Ok 1055);
  check "two appends to one list" (Rlist.get longer 1056 = Ok 99 && Rlist.get other 1056 = Ok 77);
  (* The canonical shape: equal items, equal structure. *)
  let built = Rlist.concat (Rlist.sublist base ~start:0 ~len:500) (Rlist.drop_first base 500) in
  check "a rebuilt list is structurally equal" (built = base);
  check "equal ~eq" (Rlist.equal ~eq built base);
  check "equal ~eq, lengths differ" (not (Rlist.equal ~eq base longer));
  check "equal ~eq, items differ" (not (Rlist.equal ~eq longer other));
  check "equal, both empty" (Rlist.equal ~eq Rlist.empty (Rlist.of_list []));
  check "is_empty" (Rlist.is_empty Rlist.empty && not (Rlist.is_empty base));
  check "first" (Rlist.first base = Ok 0);
  check "first, empty" (Rlist.first Rlist.empty = Error `ListWasEmpty);
  check "last" (Rlist.last longer = Ok 99);
  check "last, empty" (Rlist.last Rlist.empty = Error `ListWasEmpty);
  let small = Rlist.of_list [ 1; 2; 3; 4; 5 ] in
  check "find_first" (Rlist.find_first small (fun x -> x mod 2 = 0) = Ok 2);
  check "find_first, none" (Rlist.find_first small (fun x -> x > 5) = Error `NotFound);
  check "any" (Rlist.any small (fun x -> x = 5));
  check "any, none" (not (Rlist.any small (fun x -> x = 6)));
  check "any, empty" (not (Rlist.any Rlist.empty (fun _ -> true)));
  let calls = ref 0 in
  ignore (Rlist.any small (fun x -> incr calls; x = 2));
  check "any stops at the first" (!calls = 2);
  check "contains" (Rlist.contains ~eq small 3);
  check "contains, absent" (not (Rlist.contains ~eq small 0));
  check "starts_with" (Rlist.starts_with ~eq small (Rlist.of_list [ 1; 2 ]));
  check "starts_with, whole" (Rlist.starts_with ~eq small small);
  check "starts_with, empty prefix" (Rlist.starts_with ~eq Rlist.empty Rlist.empty);
  check "starts_with, longer prefix" (not (Rlist.starts_with ~eq (Rlist.of_list [ 1 ]) (Rlist.of_list [ 1; 2 ])));
  check "starts_with, differs" (not (Rlist.starts_with ~eq small (Rlist.of_list [ 1; 3 ])));
  check "sublist" (items (Rlist.sublist small ~start:1 ~len:3) = [ 2; 3; 4 ]);
  check "sublist, length past the end" (items (Rlist.sublist small ~start:3 ~len:10) = [ 4; 5 ]);
  check "sublist, start at the end" (items (Rlist.sublist small ~start:5 ~len:2) = []);
  check "sublist, start past the end" (items (Rlist.sublist small ~start:10 ~len:2) = []);
  check "sublist, huge length" (items (Rlist.sublist small ~start:1 ~len:max_int) = [ 2; 3; 4; 5 ]);
  check "sublist, zero length" (items (Rlist.sublist small ~start:1 ~len:0) = []);
  check "drop_first" (items (Rlist.drop_first small 2) = [ 3; 4; 5 ]);
  check "drop_first, all" (items (Rlist.drop_first small 5) = []);
  check "drop_first, past" (items (Rlist.drop_first small 10) = []);
  check "drop_last" (items (Rlist.drop_last small 2) = [ 1; 2; 3 ]);
  check "drop_last, all" (items (Rlist.drop_last small 5) = []);
  check "drop_last, past" (items (Rlist.drop_last small 10) = []);
  check "drop_if" (items (Rlist.drop_if small (fun x -> x mod 2 = 0)) = [ 1; 3; 5 ]);
  check "repeat" (items (Rlist.repeat 7 3) = [ 7; 7; 7 ]);
  check "repeat 0" (items (Rlist.repeat 7 0) = []);
  check "concat" (items (Rlist.concat small (Rlist.of_list [ 6 ])) = [ 1; 2; 3; 4; 5; 6 ]);
  check "concat, empties" (items (Rlist.concat Rlist.empty Rlist.empty) = []);
  check "map" (items (Rlist.map small (fun x -> x * 10)) = [ 10; 20; 30; 40; 50 ]);
  check "map, another type" (items (Rlist.map small string_of_int) = [ "1"; "2"; "3"; "4"; "5" ])

let () =
  rlist_tests ();
  crashes "Crash.crash raises Crash" (fun () -> Crash.crash "a reason");
  check "past_63_bits names the gap"
    (match Crash.past_63_bits "U64.plus" with
     | _ -> false
     | exception Crash.Crash reason ->
       reason = "U64.plus: past 63 bits: not supported by the port yet");
  Printf.printf "%d of %d checks passed\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
