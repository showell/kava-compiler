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

(* F64.shortest as first ported (a Printf per precision from 1, each with
   up to three Printf-made read-backs): the reference the rounding rewrite
   must match on every double. *)
let reference_shortest x =
  let reads_back (mantissa, scale) =
    mantissa > 0L && float_of_string (Printf.sprintf "%Lde%d" mantissa scale) = x
  in
  let rec try_precision p =
    let text = Printf.sprintf "%.*e" (p - 1) x in
    let at_e = String.index text 'e' in
    let mantissa = Int64.of_string (String.concat "" (String.split_on_char '.' (String.sub text 0 at_e))) in
    let scale = int_of_string (String.sub text (at_e + 1) (String.length text - at_e - 1)) - (p - 1) in
    let candidates = [ (mantissa, scale); (Int64.pred mantissa, scale); (Int64.succ mantissa, scale) ] in
    match List.find_opt reads_back candidates with
    | Some found -> found
    | None -> if p < 17 then try_precision (p + 1) else (mantissa, scale)
  in
  let mantissa, scale = try_precision 1 in
  let digits = Int64.to_string mantissa in
  let rec trimmed n = if n > 1 && digits.[n - 1] = '0' then trimmed (n - 1) else n in
  let count = String.length digits in
  (String.sub digits 0 (trimmed count), scale + count - 1)

(* How a class's doubles are compared in the gate: every one, or a sample.
   The reference's Printf per precision is the cost, nearly all of it on
   doubles of 16 and 17 digits, which every path also takes often. *)
type sampling =
  | Every_double
  | Short_ones_and_every_tenth (* each that 15 digits read back, and every tenth of the rest *)

(* The doubles F64.shortest is held to the reference on, by class: each a
   name, its sampling, and its values (positive, finite, not 0; signs and
   zeros are F64.to_str's, checked apart). A fixed seed, so a failure
   repeats. The sample keeps every path through F64.shortest these
   doubles take (normal or subnormal, the precision found, the candidate
   taken, a tie or a carry met): 85 of 85, where every tenth of each class
   kept 77 (a traced copy of F64.shortest, 2026-12-14; the sample chosen
   by `%.15g` reading back is the same 62,000 doubles as by the answer's
   length).
   `test_roc.exe full` compares every double (scripts/long_inputs_full.shale). *)
let shortest_cases () =
  let state = Random.State.make [| 20261214 |] in
  let positive x = Float.abs x in
  let usable x = Float.is_finite x && x <> 0.0 in
  let make n f = List.filter usable (List.init n (fun i -> positive (f i))) in
  let random_bits () = Int64.logor (Int64.shift_left (Int64.of_int (Random.State.bits state)) 34)
      (Int64.logor (Int64.shift_left (Int64.of_int (Random.State.bits state)) 4) (Int64.of_int (Random.State.int state 16))) in
  let subnormal () = Int64.float_of_bits (Int64.add 1L (Random.State.int64 state 0xFFFFFFFFFFFFFL)) in
  let edges =
    let around x = [ x; Float.succ x; Float.pred x ] in
    List.filter usable
      (List.concat_map around [ max_float; Float.min_float; Float.pred Float.min_float; 5e-324; Float.succ 5e-324; 1.0; 0x1p53; 0x1p52 ]
       @ List.concat_map (fun e -> around (Float.ldexp 1.0 e)) (List.init 2098 (fun i -> i - 1074)))
  in
  [ ("random bit patterns", Short_ones_and_every_tenth, make 50000 (fun _ -> Int64.float_of_bits (random_bits ())));
    ("subnormals", Every_double, make 10000 (fun _ -> subnormal ()));
    ("the ends of each range and every power of two, with neighbours", Every_double, edges);
    ("random decimals", Every_double, make 20000 (fun _ ->
         float_of_string (Printf.sprintf "%de%d" (1 + Random.State.int state 99999999) (Random.State.int state 40 - 25))));
    ("integers near 2^53", Every_double, make 6000 (fun i -> if i < 3000 then 0x1p53 +. float_of_int (i - 1500) else 0x1p52 +. float_of_int (i - 4500)));
    ("ties: the dropped digits exactly 5 then zeros", Short_ones_and_every_tenth, make 20000 (fun i ->
         let odd = 2 * Random.State.int state 50000 + 1 in
         let shift = 1 + (i mod 60) in
         Float.ldexp (float_of_int odd) (-shift)));
    ("ties scaled by powers of ten", Every_double, make 5000 (fun _ ->
         float_of_string (Printf.sprintf "%d5e%d" (Random.State.int state 999999) (Random.State.int state 30 - 15)))) ]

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
      check (Printf.sprintf "get at the end %d" n) (Rlist.get t n = Error Rlist.Out_of_bounds))
    [ 0; 1; 31; 32; 33; 64; 1055; 1056; 1057; 1088; 32800; 32801; 33000 ];
  check "get -1" (Rlist.get (Rlist.of_list [ 1 ]) (-1) = Error Rlist.Out_of_bounds);
  (* Value semantics: appending to a list leaves it as it was. *)
  let base = Rlist.of_list (ints 1056) in
  let longer = Rlist.append base 99 in
  let other = Rlist.append base 77 in
  check "the old list is unchanged" (Rlist.len base = 1056 && Rlist.get base 1055 = Ok 1055);
  check "two appends to one list" (Rlist.get longer 1056 = Ok 99 && Rlist.get other 1056 = Ok 77);
  (* List.join (Builtin.roc's examples). *)
  check "join's examples"
    (Rlist.join (Rlist.of_list [ Rlist.of_list [ 1; 2 ]; Rlist.of_list [ 3 ]; Rlist.empty; Rlist.of_list [ 4; 5 ] ]) = Rlist.of_list [ 1; 2; 3; 4; 5 ]
     && Rlist.join (Rlist.of_list [ Rlist.of_list [ "a"; "b" ]; Rlist.of_list [ "c" ] ]) = Rlist.of_list [ "a"; "b"; "c" ]
     && Rlist.join Rlist.empty = (Rlist.empty : int Rlist.t));
  (* List.drop_at (Builtin.roc's examples: [10, 20, 30, 40].drop_at(1) is [10, 30, 40], [10, 20, 30].drop_at(5) unchanged). *)
  check "drop_at's examples"
    (Rlist.drop_at (Rlist.of_list [ 10; 20; 30; 40 ]) 1 = Rlist.of_list [ 10; 30; 40 ] && Rlist.drop_at (Rlist.of_list [ 10; 20; 30 ]) 5 = Rlist.of_list [ 10; 20; 30 ]);
  check "drop_at the first and the last" (Rlist.drop_at (Rlist.of_list [ 1; 2; 3 ]) 0 = Rlist.of_list [ 2; 3 ] && Rlist.drop_at (Rlist.of_list [ 1; 2; 3 ]) 2 = Rlist.of_list [ 1; 2 ]);
  (* List.set (Builtin.roc's examples: [10, 20, 30].set(1, 99) is Ok([10, 99, 30]), .set(5, 99) Err(OutOfBounds)). *)
  check "set's examples"
    (Rlist.set (Rlist.of_list [ 10; 20; 30 ]) 1 99 = Ok (Rlist.of_list [ 10; 99; 30 ])
     && Rlist.set (Rlist.of_list [ 10; 20; 30 ]) 5 99 = Error Rlist.Out_of_bounds);
  (* Builtin.roc: [10, 20, 30].replace(1, 99) == Ok({ list: [10, 99, 30], prev: 20 }); at the end, Err(OutOfBounds). *)
  check "Rlist.replace gives the list and the item it held; Out_of_bounds at the end and below 0"
    (Rlist.replace (Rlist.of_list [ 10; 20; 30 ]) 1 99 = Ok { Rlist.list = Rlist.of_list [ 10; 99; 30 ]; prev = 20 }
     && Rlist.replace (Rlist.of_list [ 10; 20; 30 ]) 2 7 = Ok { Rlist.list = Rlist.of_list [ 10; 20; 7 ]; prev = 30 }
     && Rlist.replace (Rlist.of_list [ 10; 20; 30 ]) 3 99 = Error Rlist.Out_of_bounds
     && Rlist.replace (Rlist.of_list [ 10 ]) (-1) 99 = Error Rlist.Out_of_bounds);
  check "set at the end and below 0 are out of bounds"
    (Rlist.set (Rlist.of_list [ 1 ]) 1 0 = Error Rlist.Out_of_bounds && Rlist.set (Rlist.of_list [ 1 ]) (-1) 0 = Error Rlist.Out_of_bounds);
  List.iter
    (fun n ->
      let t = Rlist.of_list (ints n) in
      check (Printf.sprintf "set at every index of %d, in the trie and the tail" n)
        (List.for_all
           (fun i ->
             match Rlist.set t i (-1) with
             | Ok changed -> items changed = List.map (fun j -> if j = i then -1 else j) (ints n) && changed = Rlist.of_list (List.map (fun j -> if j = i then -1 else j) (ints n))
             | Error _ -> false)
           (ints n));
      check (Printf.sprintf "set leaves the old list of %d as it was" n) (n = 0 || (ignore (Rlist.set t (n - 1) (-1)); ignore (Rlist.set t 0 (-1)); items t = ints n)))
    [ 0; 1; 32; 33; 1056; 1057 ];
  (* The canonical shape: equal items, equal structure. *)
  let built = Rlist.concat (Rlist.sublist base ~start:0 ~len:500) (Rlist.drop_first base 500) in
  check "the shape is canonical" (built = base);
  (* The transpiler writes `=` for a compared type holding lists
     (Equality.structural_refusal), which leans on this. *)
  check "the shape is canonical: mapped, dropped, repeated"
    (Rlist.map base (fun x -> x) = base
     && Rlist.drop_if (Rlist.of_list (ints 70)) (fun x -> x >= 40) = Rlist.of_list (ints 40)
     && Rlist.repeat 7 33 = Rlist.of_list (List.init 33 (fun _ -> 7)));
  check "near miss: `=`, items differ" (longer <> other);
  (* And F64 inside a value: `=` is IEEE there, as F64.is_eq is. *)
  check "`=` on a float inside a value is F64.is_eq: nan unequal, -0.0 equal"
    ((Some nan = Some nan) = F64.is_eq nan nan
     && (Some (-0.0) = Some 0.0) = F64.is_eq (-0.0) 0.0
     && Some (-0.0) = Some 0.0);
  check "equal ~eq" (Rlist.equal ~eq built base);
  check "equal ~eq, lengths differ" (not (Rlist.equal ~eq base longer));
  check "equal ~eq, items differ" (not (Rlist.equal ~eq longer other));
  check "equal, both empty" (Rlist.equal ~eq Rlist.empty (Rlist.of_list []));
  (* Roc's `==` on a pair: both items, each by its own equality. *)
  check "Rtuple.equal2, both items equal" (Rtuple.equal2 ~eq1:Rstr.is_eq ~eq2:U64.is_eq ("a", 1) ("a", 1));
  check "Rtuple.equal2 near miss: the second item differs" (not (Rtuple.equal2 ~eq1:Rstr.is_eq ~eq2:U64.is_eq ("a", 1) ("a", 2)));
  check "Rtuple.equal2 near miss: the first item differs" (not (Rtuple.equal2 ~eq1:Rstr.is_eq ~eq2:U64.is_eq ("a", 1) ("b", 1)));
  check "Rtuple.equal2 uses the items' equality: F64's nan is unequal"
    (not (Rtuple.equal2 ~eq1:F64.is_eq ~eq2:Rstr.is_eq (Float.nan, "a") (Float.nan, "a")));
  check "is_empty" (Rlist.is_empty Rlist.empty && not (Rlist.is_empty base));
  check "first" (Rlist.first base = Ok 0);
  check "first, empty" (Rlist.first Rlist.empty = Error (Rlist.List_was_empty : Rlist.first_error));
  check "last" (Rlist.last longer = Ok 99);
  check "last, empty" (Rlist.last Rlist.empty = Error (Rlist.List_was_empty : Rlist.last_error));
  let small = Rlist.of_list [ 1; 2; 3; 4; 5 ] in
  check "find_first" (Rlist.find_first small (fun x -> x mod 2 = 0) = Ok 2);
  check "find_first, none" (Rlist.find_first small (fun x -> x > 5) = Error Rlist.No_match);
  check "any" (Rlist.any small (fun x -> x = 5));
  check "any, none" (not (Rlist.any small (fun x -> x = 6)));
  check "any, empty" (not (Rlist.any Rlist.empty (fun _ -> true)));
  let calls = ref 0 in
  ignore (Rlist.any small (fun x -> incr calls; x = 2));
  check "any stops at the first" (!calls = 2);
  (* Roc's Builtin.roc: [2, 4, 6].all(is_even) and ![1, 2, 3].all(is_even). *)
  check "all" (Rlist.all (Rlist.of_list [ 2; 4; 6 ]) (fun x -> x mod 2 = 0));
  check "all, one refused" (not (Rlist.all (Rlist.of_list [ 1; 2; 3 ]) (fun x -> x mod 2 = 0)));
  check "all, empty" (Rlist.all Rlist.empty (fun _ -> false));
  let calls = ref 0 in
  ignore (Rlist.all small (fun x -> incr calls; x < 2));
  check "all stops at the first refused" (!calls = 2);
  (* take_first: the first n, clamped (sublist's rule). *)
  check "take_first" (Rlist.to_list (Rlist.take_first small 2) = [ 1; 2 ] && Rlist.to_list (Rlist.take_first small 9) = [ 1; 2; 3; 4; 5 ] && Rlist.to_list (Rlist.take_first small 0) = []);
  (* Builtin.roc's keep_if: the items the predicate accepts, in order. *)
  check "keep_if" (Rlist.to_list (Rlist.keep_if small (fun x -> x mod 2 = 1)) = [ 1; 3; 5 ]);
  check "keep_if, none" (Rlist.to_list (Rlist.keep_if small (fun _ -> false)) = []);
  (* sort_with: the module's own Before/Same/After; stable (Builtin.roc's sort_impl, as sort_by says). *)
  let by_first (a, _) (b, _) = if a < b then `Before else if a > b then `After else `Same in
  let sorted = Rlist.sort_with (Rlist.of_list [ (2, "a"); (1, "b"); (2, "c"); (1, "d") ]) by_first ~before:`Before ~same:`Same in
  check "sort_with orders by the comparator, ties in input order" (Rlist.to_list sorted = [ (1, "b"); (1, "d"); (2, "a"); (2, "c") ]);
  check "sort_with, empty" (Rlist.to_list (Rlist.sort_with Rlist.empty by_first ~before:`Before ~same:`Same) = []);
  (* Builtin.roc's own examples: "1,2,3".split_on(",") and split_on(""); the
     last two are the pinned Roc's repl's answers. *)
  check "split_on" (Rlist.to_list (Rstr.split_on "1,2,3" ",") = [ "1"; "2"; "3" ]);
  check "split_on, an empty separator" (Rlist.to_list (Rstr.split_on "1,2,3" "") = [ "1,2,3" ]);
  check "split_on keeps empty parts" (Rlist.to_list (Rstr.split_on ",a,,b," ",") = [ ""; "a"; ""; "b"; "" ]);
  (* The pinned Roc's repl: "".split_on(",") is [""], one empty part. *)
  check "split_on, an empty text" (Rlist.to_list (Rstr.split_on "" ",") = [ "" ]);
  (* The pinned Roc's repl: "abc".contains("bc"), ("") and ("ac"), "".contains(""). *)
  check "Str.contains" (Rstr.contains "abc" "bc" && Rstr.contains "abc" "" && Rstr.contains "" "" && not (Rstr.contains "abc" "ac"));
  check "split_on, a longer separator" (Rlist.to_list (Rstr.split_on "a::b" "::") = [ "a"; "b" ]);
  check "contains" (Rlist.contains ~eq small 3);
  check "contains, absent" (not (Rlist.contains ~eq small 0));
  check "starts_with" (Rlist.starts_with ~eq small (Rlist.of_list [ 1; 2 ]));
  check "starts_with, whole" (Rlist.starts_with ~eq small small);
  check "starts_with, empty prefix" (Rlist.starts_with ~eq Rlist.empty Rlist.empty);
  check "starts_with, longer prefix" (not (Rlist.starts_with ~eq (Rlist.of_list [ 1 ]) (Rlist.of_list [ 1; 2 ])));
  let seen = ref [] in
  ignore (Rlist.starts_with ~eq:(fun a b -> seen := (a, b) :: !seen; a = b) (Rlist.of_list [ 1; 2 ]) (Rlist.of_list [ 10 ]));
  check "starts_with compares the prefix's item first" (!seen = [ (10, 1) ]);
  let seen = ref [] in
  ignore (Rlist.contains ~eq:(fun a b -> seen := (a, b) :: !seen; a = b) (Rlist.of_list [ 1 ]) 10);
  check "contains compares the list's item first" (!seen = [ (1, 10) ]);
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
  (* drop_last pops a stack's last items in place of copying the rest: the
     list it gives is the one appends to that length build, shape and all
     (structural `=` reads the trie), across the tail, the first level and
     the root's growth at 1056 and 32800; then it is appended to again. *)
  List.iter
    (fun (n, dropped) ->
      let kept = n - dropped in
      let popped = Rlist.drop_last (Rlist.of_list (ints n)) dropped in
      check (Printf.sprintf "drop_last %d of %d is the list built to %d" dropped n kept) (popped = Rlist.of_list (ints kept));
      check (Printf.sprintf "drop_last %d of %d, then an append" dropped n) (Rlist.append popped kept = Rlist.of_list (ints (kept + 1))))
    [ (1, 1); (2, 1); (32, 1); (33, 1); (34, 2); (64, 1); (65, 1); (65, 33); (1056, 1); (1057, 1); (1057, 2); (1089, 33); (1100, 100);
      (32800, 1); (32801, 1); (32801, 2); (33000, 300) ];
  (* Pop one at a time from 1100 down to 0, each step the list built to its length. *)
  let shrinking = ref (Rlist.of_list (ints 1100)) in
  let every_pop_canonical = ref true in
  for kept = 1099 downto 0 do
    shrinking := Rlist.drop_last !shrinking 1;
    if !shrinking <> Rlist.of_list (ints kept) then every_pop_canonical := false
  done;
  check "drop_last 1, from 1100 down to 0, is the list built to each length" !every_pop_canonical;
  let shared = Rlist.of_list (ints 1057) in
  let _ = Rlist.drop_last shared 2 in
  check "drop_last leaves the list it was given as it was" (shared = Rlist.of_list (ints 1057));
  check "drop_if" (items (Rlist.drop_if small (fun x -> x mod 2 = 0)) = [ 1; 3; 5 ]);
  check "repeat" (items (Rlist.repeat 7 3) = [ 7; 7; 7 ]);
  check "repeat 0" (items (Rlist.repeat 7 0) = []);
  check "concat" (items (Rlist.concat small (Rlist.of_list [ 6 ])) = [ 1; 2; 3; 4; 5; 6 ]);
  check "concat, empties" (items (Rlist.concat Rlist.empty Rlist.empty) = []);
  check "map" (items (Rlist.map small (fun x -> x * 10)) = [ 10; 20; 30; 40; 50 ]);
  check "map, another type" (items (Rlist.map small string_of_int) = [ "1"; "2"; "3"; "4"; "5" ])

let number_tests () =
  (* U8 *)
  check "U8.plus" (U8.plus 250 5 = 255);
  crashes "U8.plus past 255" (fun () -> U8.plus 250 6);
  check "U8.minus" (U8.minus 5 5 = 0);
  crashes "U8.minus below 0" (fun () -> U8.minus 0 1);
  check "U8 comparisons" (U8.is_lt 1 2 && U8.is_lte 2 2 && U8.is_gt 3 2 && U8.is_gte 2 2 && U8.is_eq 7 7);
  check "U8.to_f64" (U8.to_f64 15 = 15.0);
  check "U8.div_trunc_by" (U8.div_trunc_by 255 16 = 15 && U8.div_trunc_by 7 1 = 7);
  crashes "U8.div_trunc_by 0" (fun () -> U8.div_trunc_by 7 0);
  check "U8.rem_by" (U8.rem_by 255 16 = 15 && U8.rem_by 16 16 = 0);
  crashes "U8.rem_by 0" (fun () -> U8.rem_by 7 0);
  (* The VM's V1+V2 builtins (docs/builtins.md); Builtin.roc's examples where it gives one. *)
  check "F64.rem_by (Builtin.roc: 7.5 by 2.0 is 1.5, -7.5 by 2.0 is -1.5)" (F64.rem_by 7.5 2.0 = 1.5 && F64.rem_by (-7.5) 2.0 = -1.5);
  check "F64.max (Builtin.roc: 5 and 3 is 5, -3 and -1 is -1); a NaN first gives the second"
    (F64.max 5.0 3.0 = 5.0 && F64.max (-3.0) (-1.0) = -1.0 && F64.max Float.nan 1.0 = 1.0);
  check "F64.sqrt (Builtin.roc: 9.0 is 3, 2.25 is 1.5)" (F64.sqrt 9.0 = 3.0 && F64.sqrt 2.25 = 1.5);
  crashes "F64.sqrt of a negative" (fun () -> F64.sqrt (-1.0));
  check "F64.floor_to_i64_try (Builtin.roc: 3.8 is Ok(3)); -3.2 is -4; NaN and 2^63 out of range"
    (F64.floor_to_i64_try 3.8 = Ok 3 && F64.floor_to_i64_try (-3.2) = Ok (-4) && F64.floor_to_i64_try Float.nan = Error F64.Out_of_range
     && F64.floor_to_i64_try 0x1p63 = Error F64.Out_of_range);
  check "F64.floor_to_u64_try (Builtin.roc: 3.8 is Ok(3)); -0.5 is out of range" (F64.floor_to_u64_try 3.8 = Ok 3 && F64.floor_to_u64_try (-0.5) = Error F64.Out_of_range);
  (* Roc's transcendentals (roc_builtins/float_math.ml), held to the bits the pinned
     Roc's own tests hold its float_math/f64.zig to; the near misses are
     the C library's answers, which differ in the last bit (docs/VM.md,
     vm-numbers 1). *)
  let bits_are x b = Int64.bits_of_float x = b in
  check "F64.sin, cos, tan, atan of 1 (f64.zig's deterministic trig bits)"
    (bits_are (F64.sin 1.0) 0x3fea_ed54_8f09_0ceeL && bits_are (F64.cos 1.0) 0x3fe1_4a28_0fb5_068cL
     && bits_are (F64.tan 1.0) 0x3ff8_eb24_5cbe_e3a6L && bits_are (F64.atan 1.0) 0x3fe9_21fb_5444_2d18L);
  check "F64.sin, cos, tan through every reduction (f64.zig: 3, 1e20, -1e20, the largest double)"
    (List.for_all
       (fun (x, s, c, t) -> bits_are (F64.sin (Int64.float_of_bits x)) s && bits_are (F64.cos (Int64.float_of_bits x)) c && bits_are (F64.tan (Int64.float_of_bits x)) t)
       [ (0x4008_0000_0000_0000L, 0x3fc2_1038_6db6_d55bL, 0xbfef_ae04_be85_e5d2L, 0xbfc2_3ef7_1254_b86fL);
         (0x412e_8480_0000_0000L, 0xbfd6_664b_2568_d867L, 0x3fed_f9df_9906_d32cL, 0xbfd7_e976_8ab7_34c0L);
         (0x4415_af1d_78b5_8c40L, 0xbfe4_a5e6_05fd_6450L, 0x3fe8_7272_0fc6_0d3dL, 0xbfeb_06fb_be99_5394L);
         (0xc415_af1d_78b5_8c40L, 0x3fe4_a5e6_05fd_6450L, 0x3fe8_7272_0fc6_0d3dL, 0x3feb_06fb_be99_5394L);
         (0x54b2_49ad_2594_c37dL, 0xbfd8_5c5e_5b92_9359L, 0x3fed_9757_4968_41f5L, 0xbfda_5807_d6f7_6f7dL);
         (0x7fef_ffff_ffff_ffffL, 0x3f74_52fc_98b3_4e97L, 0xbfef_ffe6_2ecf_ab75L, 0xbf74_530c_fe72_9484L) ]);
  check "near miss: F64.sin 2.5 is Roc's ...cab0, not ...cab1, glibc's answer (vm-numbers 1's first run)"
    (bits_are (F64.sin 2.5) 0x3fe3_26af_0dcf_cab0L && not (bits_are (F64.sin 2.5) 0x3fe3_26af_0dcf_cab1L));
  check "F64.atan's branches (f64.zig: 0.6, 1.1875, 2.4375, 2^66)"
    (List.for_all
       (fun (x, a) -> bits_are (F64.atan (Int64.float_of_bits x)) a)
       [ (0x3fe6_0000_0000_0000L, 0x3fe3_45f0_1cce_37bbL); (0x3ff3_0000_0000_0000L, 0x3feb_de70_ed43_9fe7L);
         (0x4003_8000_0000_0000L, 0x3ff2_e757_2883_3a54L); (0x4410_0000_0000_0000L, 0x3ff9_21fb_5444_2d18L);
         (0xc003_8000_0000_0000L, 0xbff2_e757_2883_3a54L) ]);
  check "F64.pow (f64.zig's deterministic bits: 0.2^3.3, 2^-1022, 2^-1074, 2^-1075, -2^-1073, 10^-309)"
    (bits_are (F64.pow 0.2 3.3) 0x3f74_380e_2165_6684L && bits_are (F64.pow 2.0 (-1022.0)) 0x0010_0000_0000_0000L
     && bits_are (F64.pow 2.0 (-1074.0)) 1L && bits_are (F64.pow 2.0 (-1075.0)) 0L
     && bits_are (F64.pow (-2.0) (-1073.0)) 0x8000_0000_0000_0002L && bits_are (F64.pow 10.0 (-309.0)) 0x0000_b815_7268_fdafL);
  check "F64.pow's special cases (f64.zig): -0 to 3 is -0, -0 to -3 is -inf, -1 to inf is 1, NaN to 0 is 1, -1 to 0.5 is NaN"
    (bits_are (F64.pow (-0.0) 3.0) 0x8000_0000_0000_0000L && F64.pow (-0.0) (-3.0) = Float.neg_infinity
     && F64.pow (-1.0) Float.infinity = 1.0 && F64.pow Float.nan 0.0 = 1.0 && Float.is_nan (F64.pow (-1.0) 0.5));
  check "near miss: F64.pow -1 to 1e21 is Roc's infinity (fdlibm's |y| > 2^64 path), where node says 1"
    (F64.pow (-1.0) 1e21 = Float.infinity);
  check "F64.abs clears the sign: -0 is 0, -2.5 is 2.5" (bits_are (F64.abs (-0.0)) 0L && F64.abs (-2.5) = 2.5);
  check "F64.to_f32_wrap: 0.1 is 0.10000000149011612, 16777217 is 16777216, 1e39 is infinity (js/tests/64-fround.js)"
    (F32.to_f64 (F64.to_f32_wrap 0.1) = 0.10000000149011612 && F32.to_f64 (F64.to_f32_wrap 16777217.0) = 16777216.0
     && F32.to_f64 (F64.to_f32_wrap 1e39) = Float.infinity);
  (* V3 and V4's builtins (docs/builtins.md). *)
  check "List.count_if: the items the predicate accepts" (Rlist.count_if (Rlist.of_list [ 1; 2; 3; 4 ]) (fun x -> x mod 2 = 0) = 2);
  check "near miss: List.count_if of an empty list is 0" (Rlist.count_if (Rlist.of_list []) (fun _ -> true) = 0);
  check "List.with_capacity is empty, whatever the room" (Rlist.len (Rlist.with_capacity 10) = 0);
  check "Str.ends_with (Builtin.roc: \"ABC\" ends with \"C\"); an empty suffix always; a longer one never"
    (Rstr.ends_with "ABC" "C" && Rstr.ends_with "ABC" "" && not (Rstr.ends_with "C" "ABC") && not (Rstr.ends_with "ABC" "B"));
  check "Str.with_ascii_uppercased and _lowercased leave non-ASCII bytes" (Rstr.with_ascii_uppercased "abé" = "ABé" && Rstr.with_ascii_lowercased "ABÉ" = "abÉ");
  check "Try.is_ok" (Rtry.is_ok (Ok 1) && not (Rtry.is_ok (Error ())));
  check "F64.to_u8_try: 65.9 is 65, -0.5 is 0; 256, -1, NaN out of range"
    (F64.to_u8_try 65.9 = Ok 65 && F64.to_u8_try (-0.5) = Ok 0 && F64.to_u8_try 256.0 = Error F64.Out_of_range
     && F64.to_u8_try (-1.0) = Error F64.Out_of_range && F64.to_u8_try Float.nan = Error F64.Out_of_range);
  check "F64.to_u8_try at the top: 255 and 255.5 are 255; infinity is out of range"
    (F64.to_u8_try 255.0 = Ok 255 && F64.to_u8_try 255.5 = Ok 255 && F64.to_u8_try Float.infinity = Error F64.Out_of_range);
  check "U64.times, U64.max" (U64.times 6 7 = 42 && U64.max 3 9 = 9);
  check "U64.until and Rlist.from_iter: 2 up to 5 is [2, 3, 4]; 5 up to 2 is []"
    (Rlist.to_list (Rlist.from_iter (U64.until 2 5)) = [ 2; 3; 4 ] && Rlist.to_list (Rlist.from_iter (U64.until 5 2)) = []);
  let l = Rlist.of_list [ 10; 20; 30 ] in
  check "Rlist.update" (Result.map Rlist.to_list (Rlist.update l 1 (fun x -> x + 1)) = Ok [ 10; 21; 30 ] && Rlist.update l 3 Fun.id = Error Rlist.Out_of_bounds);
  check "Rlist.find_first_index" (Rlist.find_first_index l (fun x -> x > 15) = Ok 1 && Rlist.find_first_index l (fun x -> x > 99) = Error Rlist.No_match);
  check "Rlist.fold, sum, map_with_index, join_map"
    (Rlist.fold l 0 (fun a x -> a - x) = -60 && Rlist.sum ~plus:U64.plus ~zero:0 l = 60
     && Rlist.to_list (Rlist.map_with_index l (fun x i -> x + i)) = [ 10; 21; 32 ]
     && Rlist.to_list (Rlist.join_map l (fun x -> Rlist.of_list [ x; x ])) = [ 10; 10; 20; 20; 30; 30 ]);
  (* List.sum by its items' own plus (Builtin.roc: List.sum([1.I64, 2, 3, 4]) is 10). *)
  check "Rlist.sum of I64s is signed: [-1, 2] is 1" (Rlist.sum ~plus:I64.plus ~zero:0 (Rlist.of_list [ -1; 2 ]) = 1);
  crashes "near miss: Rlist.sum of U64s refuses -1 (a U64 holds none)" (fun () -> Rlist.sum ~plus:U64.plus ~zero:0 (Rlist.of_list [ -1; 2 ]));
  crashes "Rlist.sum of U8s crashes past 255, as Roc's: [200, 100]" (fun () -> Rlist.sum ~plus:U8.plus ~zero:0 (Rlist.of_list [ 200; 100 ]));
  check "near miss: [200, 55] of U8s is 255" (Rlist.sum ~plus:U8.plus ~zero:0 (Rlist.of_list [ 200; 55 ]) = 255);
  check "Rlist.sum of F64s: [0.5, 0.25] is 0.75; [] is 0." (Rlist.sum ~plus:F64.plus ~zero:0. (Rlist.of_list [ 0.5; 0.25 ]) = 0.75 && Rlist.sum ~plus:F64.plus ~zero:0. Rlist.empty = 0.);
  check "Rlist.keep_oks keeps the Somes' values, in order" (Rlist.to_list (Rlist.keep_oks l (fun x -> if x = 20 then None else Some (x / 10))) = [ 1; 3 ]);
  let d = Rdict.insert (Rdict.insert (Rdict.insert Rdict.empty "a" 1) "b" 2) "c" 3 in
  check "Rdict.map and remove"
    (Rdict.get (Rdict.map d (fun k v -> k ^ string_of_int v)) "b" = Ok "b2"
     && Rdict.get (Rdict.remove d "b") "b" = Error Rdict.Key_not_found && Rdict.get (Rdict.remove d "b") "c" = Ok 3 && Rdict.get (Rdict.remove d "z") "a" = Ok 1);
  check "Rstr.repeat" (Rstr.repeat "ab" 3 = "ababab" && Rstr.repeat "x" 0 = "");
  check "Rtry.map_err maps an Err" (Rtry.map_err (Error 1) (fun e -> e + 1) = (Error 2 : (unit, int) result));
  check "near miss: Rtry.map_err leaves an Ok" (Rtry.map_err (Ok "x") (fun e -> e + 1) = (Ok "x" : (string, int) result));
  (* U64 *)
  check "U64.plus" (U64.plus 2 3 = 5);
  check "U64.minus to 0" (U64.minus 1 1 = 0);
  crashes "U64.minus 0 - 1" (fun () -> U64.minus 0 1);
  (* ParserBasics.roc:341: `parser.tokens.len() - 1` on an empty list. *)
  crashes "U64.minus of an empty list's len - 1" (fun () -> U64.minus (Rlist.len Rlist.empty) 1);
  check "U64.min" (U64.min 5 3 = 3 && U64.min 3 5 = 3);
  check "U64.minus_saturated" (U64.minus_saturated 5 3 = 2 && U64.minus_saturated 0 1 = 0);
  check "U64.to_i64_wrap" (U64.to_i64_wrap 42 = 42);
  check "U64.to_str" (U64.to_str 0 = "0" && U64.to_str 631 = "631");
  check "U64 comparisons" (U64.is_lt 1 2 && U64.is_gte 2 2 && U64.is_eq 0 0);
  (* I64 *)
  check "I64.plus" (I64.plus (-5) 3 = -2);
  check "I64.minus" (I64.minus 3 5 = -2);
  check "I64.negate" (I64.negate 3 = -3 && I64.negate (-3) = 3);
  check "I64.abs" (I64.abs (-21) = 21 && I64.abs 21 = 21);
  check "I64.to_u64_wrap" (I64.to_u64_wrap 42 = 42 && I64.to_u64_wrap 0 = 0);
  crashes "I64.to_u64_wrap -1" (fun () -> I64.to_u64_wrap (-1));
  check "I64.to_str" (I64.to_str (-42) = "-42" && I64.to_str 21 = "21");
  check "I64.to_f64: exact to 2^53, and 2^53 + 1 rounds to even" (I64.to_f64 (-7) = -7.0 && I64.to_f64 9007199254740992 = 9007199254740992.0 && I64.to_f64 9007199254740993 = 9007199254740992.0);
  check "I64 comparisons" (I64.is_lt (-6) 0 && I64.is_lte 21 21 && I64.is_gt 0 (-1));
  (* I64.from_str, held to the pinned Roc's answers. *)
  List.iter
    (fun (text, expected) -> check ("I64.from_str " ^ text) (I64.from_str text = expected))
    [ ("21", Ok 21); ("-5", Ok (-5)); ("+5", Ok 5); ("-0", Ok 0); ("1_0", Ok 10); ("007", Ok 7);
      (" 5", Error I64.Bad_num_str); ("5 ", Error I64.Bad_num_str); ("", Error I64.Bad_num_str); ("-", Error I64.Bad_num_str);
      ("+-5", Error I64.Bad_num_str); ("--5", Error I64.Bad_num_str); ("1__0", Error I64.Bad_num_str);
      ("_1", Error I64.Bad_num_str); ("1_", Error I64.Bad_num_str) ];
  crashes "I64.from_str 1e3 (unsupported)" (fun () -> I64.from_str "1e3");
  crashes "I64.from_str 0x10 (unsupported)" (fun () -> I64.from_str "0x10");
  crashes "I64.from_str 1_0e+2 (unsupported)" (fun () -> I64.from_str "1_0e+2");
  crashes "I64.from_str -0b101 (unsupported)" (fun () -> I64.from_str "-0b101");
  List.iter
    (fun text -> check ("I64.from_str " ^ text ^ " is Bad_num_str") (I64.from_str text = Error I64.Bad_num_str))
    [ "hello"; "0x"; "0xg"; "1e"; "1e+"; "e5"; "1e5x"; "0b2"; "1E"; "0x1_" ];
  (* U64.from_str, held to the pinned Roc's answers (a throwaway probe app,
     U64.from_str of each text, built by roc-js-interpreter's
     tools/roc_build.shale at 0.1.0_RC1). *)
  List.iter
    (fun (text, expected) -> check ("U64.from_str " ^ text) (U64.from_str text = expected))
    [ ("21", Ok 21); ("+2", Ok 2); ("1_0", Ok 10); ("007", Ok 7); ("-0", Ok 0); ("0", Ok 0);
      ("-5", Error U64.Bad_num_str); ("1.0", Error U64.Bad_num_str);
      ("", Error U64.Bad_num_str); (" 5", Error U64.Bad_num_str); ("5 ", Error U64.Bad_num_str); ("1__0", Error U64.Bad_num_str);
      ("_1", Error U64.Bad_num_str); ("1_", Error U64.Bad_num_str); ("+-5", Error U64.Bad_num_str); ("+", Error U64.Bad_num_str);
      ("0b2", Error U64.Bad_num_str); ("abc", Error U64.Bad_num_str); ("-1e2", Error U64.Bad_num_str) ];
  (* Roc answers these; the port refuses them by design. *)
  crashes "U64.from_str 1e2 (unsupported; Roc: 100)" (fun () -> U64.from_str "1e2");
  crashes "U64.from_str 0x10 (unsupported; Roc: 16)" (fun () -> U64.from_str "0x10");
  (* F64 *)
  check "F64 arithmetic" (F64.plus 0.5 0.25 = 0.75 && F64.times 16.0 3.0 = 48.0 && F64.negate 2.5 = -2.5);
  check "F64.is_eq nan" (not (F64.is_eq Float.nan Float.nan));
  check "F64.is_eq -0" (F64.is_eq (-0.0) 0.0);
  check "F64 comparisons" (F64.is_lt (-1.0) 0.0 && F64.is_gt 1.0 0.0 && F64.is_lte 0.0 (-0.0) && F64.is_gte 0.0 0.0);
  check "F64.is_nan" (F64.is_nan Float.nan && not (F64.is_nan 1.0));
  check "F64.is_infinite" (F64.is_infinite Float.infinity && F64.is_infinite Float.neg_infinity && not (F64.is_infinite Float.nan));
  check "F64.div_by, `/` (Builtin.roc's example: 10.0 by 4.0 is 2.5)" (F64.div_by 10.0 4.0 = 2.5);
  check "F64.div_by, IEEE at zero: nan, infinity, and -infinity by -0.0"
    (Float.is_nan (F64.div_by 0.0 0.0) && F64.div_by 1.0 0.0 = Float.infinity && F64.div_by 1.0 (-0.0) = Float.neg_infinity);
  check "near miss: F64.div_by 0.0 by 1.0 is 0.0, no nan" (F64.div_by 0.0 1.0 = 0.0);
  check "U64.div_trunc_by, `//` (Builtin.roc's examples: 7 by 2 is 3; div_by's 11 by 2 is 5)"
    (U64.div_trunc_by 7 2 = 3 && U64.div_trunc_by 11 2 = 5 && U64.div_trunc_by 10 2 = 5);
  crashes "U64.div_trunc_by 0" (fun () -> U64.div_trunc_by 7 0);
  check "F64.div_trunc_by, toward zero (Builtin.roc's examples)" (F64.div_trunc_by 7.5 2.0 = 3.0 && F64.div_trunc_by (-7.5) 2.0 = -3.0 && F64.div_trunc_by 3.0 1.0 = 3.0);
  (* F64.to_u64_try (Builtin.roc: 42.5 is Ok(42); numeric_conversions.zig's floatToIntTry for the edges). *)
  check "F64.to_u64_try's example and truncation" (F64.to_u64_try 42.5 = Ok 42 && F64.to_u64_try 0.0 = Ok 0 && F64.to_u64_try (-0.5) = Ok 0);
  check "F64.to_u64_try out of range: negative, NaN, the infinities, 2^64"
    (List.for_all (fun x -> F64.to_u64_try x = Error F64.Out_of_range) [ -1.0; Float.nan; Float.infinity; Float.neg_infinity; 0x1p64 ]);
  check "F64.div_floor_by" (F64.div_floor_by 7.5 2.0 = 3.0 && F64.div_floor_by (-7.5) 2.0 = -4.0 && F64.div_floor_by 3.0 1.0 = 3.0);
  (* F64.to_str, held to the pinned Roc's answers. *)
  List.iter
    (fun (x, expected) ->
      let got = F64.to_str x in
      check (Printf.sprintf "F64.to_str %h: %s, not %s" x expected got) (got = expected))
    [ (0.1, "0.1"); (1e21, "1e21"); (5e-324, "5e-324"); (-0.0, "-0"); (0.0, "0");
      (123456789012345680000.0, "1.2345678901234568e20"); (1e16, "1e16"); (1e17, "1e17");
      (12345678901234567.0, "1.2345678901234568e16"); (1234567890123456.7, "1234567890123456.8");
      (8e15, "8000000000000000"); (0.001, "0.001"); (0.0001, "0.0001"); (0.00001, "1e-5");
      (1.0, "1"); (100.0, "100"); (1.5e300, "1.5e300"); (9007199254740992.0, "9007199254740992");
      (2.2250738585072014e-308, "2.2250738585072014e-308"); (max_float, "1.7976931348623157e308");
      (1e23, "1e23"); (0.1 +. 0.2, "0.30000000000000004"); (1152921504606846976.0, "1.152921504606847e18");
      (9.5367431640625e-7, "9.5367431640625e-7"); (4.35, "4.35"); (1.5e-323, "1.5e-323"); (1e-7, "1e-7");
      (Float.ldexp 1.0 (-24), "5.960464477539063e-8"); (Float.ldexp 1.0 (-44), "5.684341886080802e-14");
      (Float.ldexp 1.0 89, "6.189700196426902e26");
      (-2.5, "-2.5"); (Float.nan, "nan"); (Float.infinity, "inf"); (Float.neg_infinity, "-inf") ];
  (* F64.from_str, held to the pinned Roc's answers, compared bit for bit
     (any nan stands for every nan: Roc's nan bits are unobservable). *)
  let same_float x y =
    (Float.is_nan x && Float.is_nan y) || Int64.equal (Int64.bits_of_float x) (Int64.bits_of_float y)
  in
  List.iter
    (fun (text, expected) ->
      let ok =
        match (F64.from_str text, expected) with
        | Ok x, Some y -> same_float x y
        | Error F64.Bad_num_str, None -> true
        | _ -> false
      in
      check (Printf.sprintf "F64.from_str %S" text) ok)
    [ ("1_0", Some 10.0); ("1__0", None); ("_1", None); ("1_", None); ("1.5_5", Some 1.55);
      ("1_.5", None); ("1._5", None); ("1e1_0", Some 1e10); ("1e_10", None);
      ("0x1p3", Some 8.0); ("0x1.8p1", Some 3.0); ("0x10", Some 16.0); ("0x", None); ("0X1P-2", Some 0.25);
      ("0x1_0p1", Some 32.0); ("inf", Some Float.infinity); ("Infinity", Some Float.infinity);
      ("-INF", Some Float.neg_infinity); ("+nan", Some Float.nan); ("nan", Some Float.nan);
      ("1e999", None); ("-1e999", None); ("1e-999", Some 0.0); ("+1.5", Some 1.5);
      (".5", Some 0.5); ("5.", Some 5.0); (".", None); (" 1", None); ("1 ", None);
      ("", None); ("-", None); ("1e", None); ("1e+", None); ("1E5", Some 100000.0);
      ("0x.8p1", Some 1.0); ("0x1p", None); ("1.2.3", None); ("infinityx", None);
      ("1d", None); ("00012", Some 12.0); ("-0", Some (-0.0)); ("0", Some 0.0);
      ("0x1.fffffffffffff8p1023", None); ("1.7976931348623158e308", Some max_float);
      ("4.9e-324", Some 5e-324); ("2.4e-324", Some 0.0); ("0.1", Some 0.1); ("123.25", Some 123.25) ];
  (* F64.to_str at every power of two: it reads back, and no shorter decimal
     does (a shorter one would be within a unit of the correctly rounded one). *)
  let power_failures = ref 0 in
  for e = -1074 to 1023 do
    let x = Float.ldexp 1.0 e in
    let text = F64.to_str x in
    let digits =
      let mantissa = List.hd (String.split_on_char 'e' text) in
      let plain = String.concat "" (String.split_on_char '.' mantissa) in
      let rec leading i = if i < String.length plain - 1 && plain.[i] = '0' then leading (i + 1) else i in
      String.length plain - leading 0
    in
    let rec trailing_zeros s n = if n > 1 && s.[n - 1] = '0' then trailing_zeros s (n - 1) else n in
    let significant =
      if String.contains text 'e' || String.contains text '.' then digits
      else trailing_zeros text (String.length text)
    in
    let shorter_reads_back q =
      let t = Printf.sprintf "%.*e" (q - 1) x in
      let at_e = String.index t 'e' in
      let m = int_of_string (String.concat "" (String.split_on_char '.' (String.sub t 0 at_e))) in
      let scale = int_of_string (String.sub t (at_e + 1) (String.length t - at_e - 1)) - (q - 1) in
      List.exists (fun m' -> m' > 0 && float_of_string (Printf.sprintf "%de%d" m' scale) = x) [ m - 1; m; m + 1 ]
    in
    let rec any_shorter q = q < significant && (shorter_reads_back q || any_shorter (q + 1)) in
    if float_of_string text <> x || any_shorter 1 then incr power_failures
  done;
  check "F64.to_str at every power of two: reads back, shortest" (!power_failures = 0)

let str_tests () =
  check "Str.to_utf8" (items (Rstr.to_utf8 "A\xe2\x82\xac") = [ 0x41; 0xE2; 0x82; 0xAC ]);
  check "Str.to_utf8 empty" (items (Rstr.to_utf8 "") = []);
  (* Str.from_utf8, held to the pinned Roc's answers. *)
  List.iter
    (fun (bytes, expected) ->
      let got = Rstr.from_utf8 (Rlist.of_list bytes) in
      check
        (Printf.sprintf "Str.from_utf8 [%s]" (String.concat "; " (List.map string_of_int bytes)))
        (got = expected))
    [ ([ 0xC0; 0x80 ], Error (Rstr.Bad_utf8 { Rstr.index = 0; problem = Rstr.Overlong_encoding }));
      ([ 0xE0; 0x80; 0x80 ], Error (Rstr.Bad_utf8 { Rstr.index = 0; problem = Rstr.Overlong_encoding }));
      ([ 0xED; 0xA0; 0x80 ], Error (Rstr.Bad_utf8 { Rstr.index = 0; problem = Rstr.Encodes_surrogate_half }));
      ([ 0xF4; 0x90; 0x80; 0x80 ], Error (Rstr.Bad_utf8 { Rstr.index = 0; problem = Rstr.Codepoint_too_large }));
      ([ 0xF8 ], Error (Rstr.Bad_utf8 { Rstr.index = 0; problem = Rstr.Invalid_start_byte }));
      ([ 0xE2; 0x82 ], Error (Rstr.Bad_utf8 { Rstr.index = 0; problem = Rstr.Unexpected_end_of_sequence }));
      ([ 0xE2; 0x28; 0xA1 ], Error (Rstr.Bad_utf8 { Rstr.index = 0; problem = Rstr.Expected_continuation }));
      ([ 0x41; 0xF5; 0x80; 0x80; 0x80 ], Error (Rstr.Bad_utf8 { Rstr.index = 1; problem = Rstr.Codepoint_too_large }));
      ([ 0x80 ], Error (Rstr.Bad_utf8 { Rstr.index = 0; problem = Rstr.Invalid_start_byte }));
      ([ 0xF0; 0x80; 0x80 ], Error (Rstr.Bad_utf8 { Rstr.index = 0; problem = Rstr.Unexpected_end_of_sequence }));
      ([ 0x41; 0xE2; 0x82; 0xAC ], Ok "A\xe2\x82\xac");
      ([ 0xED; 0x9F; 0xBF ], Ok "\xed\x9f\xbf");
      ([ 0xF4; 0x8F; 0xBF; 0xBF ], Ok "\xf4\x8f\xbf\xbf");
      ([], Ok "") ];
  let five = Rlist.of_list [ 1; 2; 3; 4; 5 ] in
  check "Rlist.first_items: n of them, or all when fewer" (Rlist.first_items five 3 = [ 1; 2; 3 ] && Rlist.first_items five 9 = [ 1; 2; 3; 4; 5 ] && Rlist.first_items Rlist.empty 2 = []);
  check "Str.is_empty" (Rstr.is_empty "" && not (Rstr.is_empty " "));
  check "Str.count_utf8_bytes" (Rstr.count_utf8_bytes "A\xe2\x82\xac" = 4 && Rstr.count_utf8_bytes "" = 0);
  (* Str.split_first, held to the pinned Roc's answers. *)
  check "Str.split_first" (Rstr.split_first "a.b.c" "." = Ok { Rstr.before = "a"; after = "b.c" });
  check "Str.split_first, empty delimiter" (Rstr.split_first "abc" "" = Ok { Rstr.before = ""; after = "abc" });
  check "Str.split_first, the whole text" (Rstr.split_first "abc" "abc" = Ok { Rstr.before = ""; after = "" });
  check "Str.split_first, at the end" (Rstr.split_first "1e" "e" = Ok { Rstr.before = "1"; after = "" });
  check "List fold, in order" (Rlist.fold_left (fun acc s -> acc ^ s) "" (Rlist.of_list [ "a"; "b"; "c" ]) = "abc");
  check "List fold, empty" (Rlist.fold_left (fun acc s -> acc ^ s) "z" Rlist.empty = "z");
  check "Str.join_with" (Rstr.join_with (Rlist.of_list [ "a"; "b"; "c" ]) "\t" = "a\tb\tc");
  check "Str.join_with, empties kept" (Rstr.join_with (Rlist.of_list [ ""; "a"; "" ]) "," = ",a,");
  check "Str.join_with, one part" (Rstr.join_with (Rlist.of_list [ "a" ]) "," = "a");
  check "Str.join_with, none" (Rstr.join_with Rlist.empty "," = "");
  check "Str.split_first, absent" (Rstr.split_first "123" "e" = Error Rstr.No_delimiter);
  check "Str.split_first, longer delimiter" (Rstr.split_first "ab" "abc" = Error Rstr.No_delimiter);
  check "Str.starts_with" (Rstr.starts_with "#construct x" "#construct ");
  check "Str.starts_with, empty" (Rstr.starts_with "" "" && Rstr.starts_with "a" "");
  check "Str.starts_with, longer" (not (Rstr.starts_with "#construct" "#construct "));
  check "Str.concat" (Rstr.concat "ab" "cd" = "abcd" && Rstr.concat "" "" = "");
  check "Str.is_eq" (Rstr.is_eq "{" "{" && not (Rstr.is_eq "{" "}"))

let collection_tests () =
  let d = Rdict.insert (Rdict.insert Rdict.empty "x" 0) "y" 1 in
  check "Dict.get" (Rdict.get d "x" = Ok 0 && Rdict.get d "y" = Ok 1);
  check "Dict.get, absent" (Rdict.get d "z" = Error Rdict.Key_not_found);
  check "Dict.get, empty" (Rdict.get Rdict.empty "x" = Error Rdict.Key_not_found);
  check "Dict.insert replaces" (Rdict.get (Rdict.insert d "x" 9) "x" = Ok 9);
  check "Dict.insert leaves the old dict" (Rdict.get d "x" = Ok 0);
  check "Dict.contains" (Rdict.contains d "y" && not (Rdict.contains d "z"));
  let keyed = List.fold_left (fun t i -> Rdict.insert t (i mod 7, i) i) Rdict.empty (List.init 100 Fun.id) in
  check "Dict keyed by a pair of whole numbers, many entries" (List.for_all (fun i -> Rdict.get keyed (i mod 7, i) = Ok i) (List.init 100 Fun.id) && Rdict.get keyed (0, 1) = Error Rdict.Key_not_found);
  let s = Rset.from_list (Rlist.of_list [ "a"; "b"; "a" ]) in
  check "Set.from_list, contains" (Rset.contains s "a" && Rset.contains s "b" && not (Rset.contains s "c"));
  check "Set.empty" (not (Rset.contains Rset.empty "a"));
  let s2 = Rset.insert s "c" in
  check "Set.insert" (Rset.contains s2 "c" && not (Rset.contains s "c"));
  check "Set.from_list, empty" (not (Rset.contains (Rset.from_list Rlist.empty) ""));
  (* Whole numbers too (KavaReaderExpects' Set of token indices), and the
     tree stays balanced however the items come. *)
  let ascending = List.fold_left Rset.insert Rset.empty (List.init 1000 Fun.id) in
  check "Set of U64: every item in, none other" (List.for_all (Rset.contains ascending) (List.init 1000 Fun.id) && not (Rset.contains ascending 1000));
  check "Set: 1000 ascending inserts, height at most 1.44 log2" (Rset.height ascending <= 15);
  check "Box" (Rbox.unbox (Rbox.box [ 1; 2 ]) = [ 1; 2 ])

let () =
  rlist_tests ();
  number_tests ();
  str_tests ();
  collection_tests ();
  (* F64.from_str's Crash.unsupported fallback never fires on what the lexer
     hands it (front_end/lexer.ml, the number scan): digits, an optional `.`
     and digits, an optional e/E, sign and digits, with "0" before a leading
     `.`. Every such spelling reads, except one that rounds past the largest
     finite float (1e999), which is Bad_num_str: the lexer's "a number that
     does not read". None crashes. *)
  List.iter
    (fun spelled ->
      check ("F64.from_str reads the lexer's " ^ spelled)
        (match F64.from_str spelled with Ok _ -> true | Error F64.Bad_num_str -> false | exception Crash.Crash _ -> false))
    [ "0"; "7"; "123"; "123."; "1.5"; "0.5"; "0.000001"; "1e5"; "1E5"; "1e+5"; "1e-5"; "1.e5"; "1.5E-300"; "4e-400";
      "123456789012345678901234567890"; "9007199254740993"; "0.1e1" ];
  check "F64.from_str of the lexer's 1e999 is Bad_num_str, past the largest float"
    (match F64.from_str "1e999" with Error F64.Bad_num_str -> true | Ok _ | (exception Crash.Crash _) -> false);
  check "Rlist.to_array, in order" (Rlist.to_array (Rlist.of_list (ints 40)) = Array.of_list (ints 40));
  check "Rlist.to_array, empty" (Rlist.to_array Rlist.empty = [||]);
  check "Rlist.to_list, in order, past one tail" (Rlist.to_list (Rlist.of_list (ints 70)) = ints 70);
  check "Rlist.to_list, empty" (Rlist.to_list Rlist.empty = []);
  (* Rbuilder: not a Roc builtin, but it must keep a Str's value meaning. *)
  let start = Rbuilder.of_string "kava-tree 1\n" in
  let one = Rbuilder.append start "n\t0\n" in
  let two = Rbuilder.append one "a\t1\n" in
  check "Rbuilder, appended in turn" (Rbuilder.contents two = "kava-tree 1\nn\t0\na\t1\n");
  check "Rbuilder, an old version reads as it did" (Rbuilder.contents one = "kava-tree 1\nn\t0\n" && Rbuilder.contents start = "kava-tree 1\n");
  let branch = Rbuilder.append one "x" in
  check "Rbuilder, a branch from an old version" (Rbuilder.contents branch = "kava-tree 1\nn\t0\nx");
  check "Rbuilder, the newer version is untouched by the branch" (Rbuilder.contents two = "kava-tree 1\nn\t0\na\t1\n");
  let after_branch = Rbuilder.append two "y" in
  check "Rbuilder, appending to the newer version after a branch" (Rbuilder.contents after_branch = "kava-tree 1\nn\t0\na\t1\ny");
  let empty_append = Rbuilder.append start "" in
  check "Rbuilder, an empty append" (Rbuilder.contents (Rbuilder.append empty_append "z") = "kava-tree 1\nz" && Rbuilder.contents one = "kava-tree 1\nn\t0\n");
  let many = ref (Rbuilder.of_string "") in
  for _ = 1 to 100_000 do many := Rbuilder.append !many "ab" done;
  check "Rbuilder, 100000 appends" (String.length (Rbuilder.contents !many) = 200_000);
  (* Equal texts built differently: equal contents; polymorphic = refuses. *)
  let whole = Rbuilder.of_string "ab" and pieces = Rbuilder.append (Rbuilder.append (Rbuilder.of_string "") "a") "b" in
  check "Rbuilder, the same text built two ways reads the same" (Rbuilder.contents whole = Rbuilder.contents pieces);
  check "Rbuilder, polymorphic = raises" (match whole = pieces with _ -> false | exception Invalid_argument _ -> true);
  check "Rbuilder, polymorphic compare raises" (match compare whole pieces with _ -> false | exception Invalid_argument _ -> true);
  crashes "Crash.crash raises Crash" (fun () -> Crash.crash "a reason");
  check "past_63_bits names the gap"
    (match Crash.past_63_bits "U64.plus" with
     | _ -> false
     | exception Crash.Crash reason ->
       reason = "U64.plus: past 63 bits: not supported by the port yet");
  (* The int's width, natively: 63 bits, so 2^62 is the first whole float past
     max_int, and the float-to-int bounds stand there. *)
  check "Int_bound: 2^62 natively; min_int holds, 2^62 does not"
    (Int_bound.float_past_max = 0x1p62 && Int_bound.holds (-0x1p62) && Int_bound.holds (Float.pred 0x1p62) && not (Int_bound.holds 0x1p62));
  check "F64.to_u64_try just under 2^62 is an int" (F64.to_u64_try (Float.pred 0x1p62) = Ok (int_of_float (Float.pred 0x1p62)));
  crashes "F64.to_u64_try at 2^62 crashes, never wraps" (fun () -> F64.to_u64_try 0x1p62);
  crashes "F64.floor_to_i64_try below -2^62 crashes" (fun () -> F64.floor_to_i64_try (Float.pred (-0x1p62)));
  check "F64.floor_to_i64_try at -2^62 is min_int" (F64.floor_to_i64_try (-0x1p62) = Ok min_int);
  check "I64.from_str at the int's ends" (I64.from_str (string_of_int max_int) = Ok max_int && I64.from_str (string_of_int min_int) = Ok min_int);
  crashes "I64.from_str one past max_int crashes" (fun () -> I64.from_str "4611686018427387904");
  (* F64.to_str's mantissa past 31 bits (an Int64): 17 digits. *)
  check "F64.to_str of 0.1 + 0.2 (17 digits)" (F64.to_str (0.1 +. 0.2) = "0.30000000000000004");
  check "F64.to_str of 2^53 + 2 and of 1/3" (F64.to_str 9007199254740994.0 = "9007199254740994" && F64.to_str (1.0 /. 3.0) = "0.3333333333333333");
  (* F64.shortest, rounding one 17-digit print, against the first port's
     Printf per precision, class by class: the gate's sample, or with
     `full` every double. *)
  let is_full = Array.length Sys.argv > 1 && Sys.argv.(1) = "full" in
  let compared_values sampling values =
    match sampling with
    | Every_double -> values
    | Short_ones_and_every_tenth when is_full -> values
    | Short_ones_and_every_tenth ->
      (* Chosen by the double alone, never by F64.shortest's answer, so a
         shortest that fails to shorten can't take a double out. *)
      List.filteri (fun i x -> i mod 10 = 0 || float_of_string (Printf.sprintf "%.15g" x) = x) values
  in
  let compared = ref 0 in
  List.iter
    (fun (name, sampling, all_values) ->
      let values = compared_values sampling all_values in
      let missed = List.filter (fun x -> incr compared; F64.shortest x <> reference_shortest x) values in
      let first = match missed with x :: _ -> Printf.sprintf " (first %h)" x | [] -> "" in
      check (Printf.sprintf "F64.shortest matches the reference on %s: %d of %d missed%s" name (List.length missed) (List.length values) first)
        (missed = []))
    (shortest_cases ());
  let least = if is_full then 100000 else 60000 in
  check (Printf.sprintf "F64.shortest compared on at least %d doubles (%d)" least !compared) (!compared >= least);
  check "F64.to_str of the zeros" (F64.to_str 0.0 = "0" && F64.to_str (-0.0) = "-0" && F64.to_str (-1.5) = "-1.5");
  Printf.printf "%d of %d checks passed\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
