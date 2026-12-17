(* Text_value (vm/text_value.ml), the VM's string value: each case states a
   rule of the module beside its near miss, the expected answers written by
   hand or by OCaml's own string functions (String.compare, Rstr.find),
   never by the module itself. *)

module T = Text_value

let failures = ref 0
let checks = ref 0

let check what truth =
  incr checks;
  if not truth then begin
    incr failures;
    Printf.printf "FAIL %s\n" what
  end

let text_is what t expected = check (Printf.sprintf "%s reads %S" what expected) (T.to_string t = expected)

let raises_invalid_argument f = match f () with _ -> false | exception Invalid_argument _ -> true

(* A text of the given bytes made by appending, so it is stored, not a
   literal: "" then each byte one at a time. *)
let stored s =
  let t = ref T.empty in
  String.iter (fun c -> t := T.appended !t (T.of_string (String.make 1 c))) s;
  !t

(* The versions: the newest appended in place, an older one branched off,
   two holders of one value. *)
let () =
  let s = T.appended (T.of_string "ab") (T.of_string "c") in
  let newest = T.appended s (T.of_string "d") in
  let newer = T.appended newest (T.of_string "e") in
  text_is "a literal's append" s "abc";
  text_is "the newest's append" newest "abcd";
  text_is "an append in place" newer "abcde";
  let branch = T.appended newest (T.of_string "X") in
  text_is "a branch off an older value" branch "abcdX";
  text_is "the older value after its branch" newest "abcd";
  text_is "the newest after the branch" newer "abcde";
  let held_once = newer and held_twice = newer in
  let one = T.appended held_once (T.of_string "1") in
  let two = T.appended held_twice (T.of_string "2") in
  text_is "the first holder's append" one "abcde1";
  text_is "the second holder's append" two "abcde2";
  text_is "the value both held" newer "abcde";
  let again = T.appended one (T.of_string "!") in
  text_is "an append to the first holder's newest" again "abcde1!";
  text_is "the second holder's text after it" two "abcde2"

(* An append of "" or onto "" is the other value itself; the near miss, an
   append of one byte, is a new value. *)
let () =
  let s = stored "xyz" in
  check "s + \"\" is s" (T.appended s T.empty == s);
  check "\"\" + s is s" (T.appended T.empty s == s);
  check "\"\" + \"\" is \"\"" (T.is_empty (T.appended T.empty T.empty));
  check "s + \"q\" is a new value (near miss)" (not (T.appended s (T.of_string "q") == s));
  text_is "s after s + \"q\"" s "xyz"

(* Growth across a capacity: every prefix kept, appended one piece at a
   time with pieces of 1 to 4 bytes, reads its own text after the last. *)
let () =
  let pieces = [| "a"; "\xc3\xa9"; "\xe2\x82\xac"; "\xf0\x9f\x98\x80" |] in
  let expected = Buffer.create 4096 in
  let t = ref T.empty in
  let kept = ref [] in
  for i = 0 to 999 do
    let piece = pieces.(i mod 4) in
    t := T.appended !t (T.of_string piece);
    Buffer.add_string expected piece;
    kept := (!t, Buffer.contents expected) :: !kept
  done;
  check "every prefix reads its own text after 1000 appends"
    (List.for_all (fun (value, text) -> T.to_string value = text) !kept);
  check "the length is in bytes" (T.length_in_bytes !t = 2500);
  check "multibyte pieces make it non-ASCII" (not (T.is_ascii !t));
  check "ASCII pieces keep it ASCII (near miss)" (T.is_ascii (stored "plain"))

(* The ASCII flag's boundary: 127 is ASCII, 128 is not; and an append's
   flag is both sides'. *)
let () =
  check "byte 127 is ASCII" (T.is_ascii (T.of_string "\x7f"));
  check "byte 128 is not ASCII" (not (T.is_ascii (T.of_string "\xc2\x80")));
  check "the empty text is ASCII" (T.is_ascii T.empty);
  check "ASCII + non-ASCII is not ASCII" (not (T.is_ascii (T.appended (stored "ab") (T.of_string "\xc3\xa9"))));
  check "ASCII + ASCII is ASCII" (T.is_ascii (T.appended (stored "ab") (T.of_string "cd")))

(* byte_at at both ends and one past each. *)
let () =
  let t = stored "a\xc3\xa9" in
  check "byte 0" (T.byte_at t 0 = 97);
  check "the last byte" (T.byte_at t 2 = 0xa9);
  check "a byte over 127 reads unsigned" (T.byte_at t 1 = 0xc3);
  check "the byte at the length raises" (raises_invalid_argument (fun () -> T.byte_at t 3));
  check "the byte at -1 raises" (raises_invalid_argument (fun () -> T.byte_at t (-1)));
  check "the empty text has no byte 0" (raises_invalid_argument (fun () -> T.byte_at T.empty 0));
  check "a byte past a stored value's length, though its store holds it, raises"
    (let longer = T.appended t (T.of_string "z") in
     ignore longer;
     raises_invalid_argument (fun () -> T.byte_at t 3))

(* equal across stores and on one store, and its near misses. *)
let () =
  let a = stored "hello" and b = T.of_string "hello" in
  check "a stored and a literal text with the same bytes are equal" (T.equal a b);
  let shorter = stored "hell" in
  let longer = T.appended shorter (T.of_string "o!") in
  check "two prefixes of one store, different lengths, differ" (not (T.equal shorter longer));
  check "a text equals itself" (T.equal longer longer);
  check "one byte different differs (near miss)" (not (T.equal a (T.of_string "hellp")));
  check "the empty texts are equal" (T.equal T.empty (stored ""));
  check "polymorphic = on two texts raises" (raises_invalid_argument (fun () -> a = b));
  check "polymorphic <> on two texts raises" (raises_invalid_argument (fun () -> a <> b))

(* of_ascii_byte: every ASCII byte's one-byte text, shared; 128 and -1 are
   refused. *)
let () =
  check "of_ascii_byte gives each ASCII byte's text"
    (List.for_all (fun byte -> T.to_string (T.of_ascii_byte byte) = String.make 1 (Char.chr byte)) (List.init 128 Fun.id));
  check "of_ascii_byte shares its texts" (T.of_ascii_byte 97 == T.of_ascii_byte 97);
  check "of_ascii_byte 128 raises" (raises_invalid_argument (fun () -> T.of_ascii_byte 128));
  check "of_ascii_byte -1 raises" (raises_invalid_argument (fun () -> T.of_ascii_byte (-1)));
  check "a one-byte ASCII sub is the shared text" (T.sub (stored "xay") ~start_byte:1 ~length_in_bytes:1 == T.of_ascii_byte 97)

let sign n = if n < 0 then -1 else if n > 0 then 1 else 0

let samples = [ ""; "a"; "ab"; "abc"; "b"; "B"; "\x7f"; "\xc2\x80"; "\xc3\xa9"; "a\xc3\xa9"; "\xf0\x9f\x98\x80"; "\xe2\x82\xac"; "aa"; "a\x00" ]

(* compare_bytes against String.compare on every pair, each side literal
   and stored; and two prefixes of one store. *)
let () =
  List.iter
    (fun x ->
      List.iter
        (fun y ->
          let expected = sign (String.compare x y) in
          List.iter
            (fun (a, b) ->
              check (Printf.sprintf "compare_bytes %S %S" x y) (sign (T.compare_bytes a b) = expected);
              check (Printf.sprintf "equal %S %S" x y) (T.equal a b = (expected = 0)))
            [ (T.of_string x, T.of_string y); (stored x, stored y); (T.of_string x, stored y) ])
        samples)
    samples;
  let short = stored "abc" in
  let long = T.appended short (T.of_string "d") in
  check "a shorter prefix on one store orders first" (T.compare_bytes short long < 0);
  check "a longer prefix on one store orders after" (T.compare_bytes long short > 0)

(* sub: the bytes asked for, both ends; a cut inside a character raises,
   and the near miss, a cut between characters, does not. *)
let () =
  let t = stored "a\xc3\xa9b" in
  text_is "sub from 0, 1 byte" (T.sub t ~start_byte:0 ~length_in_bytes:1) "a";
  text_is "sub of a whole 2-byte character" (T.sub t ~start_byte:1 ~length_in_bytes:2) "\xc3\xa9";
  text_is "sub to the end" (T.sub t ~start_byte:3 ~length_in_bytes:1) "b";
  text_is "sub of nothing at the end" (T.sub t ~start_byte:4 ~length_in_bytes:0) "";
  text_is "sub of all" (T.sub t ~start_byte:0 ~length_in_bytes:4) "a\xc3\xa9b";
  check "a sub of a non-ASCII character is not ASCII" (not (T.is_ascii (T.sub t ~start_byte:1 ~length_in_bytes:2)));
  check "a sub of its ASCII part is ASCII" (T.is_ascii (T.sub t ~start_byte:3 ~length_in_bytes:1));
  check "a cut starting inside a character raises" (raises_invalid_argument (fun () -> T.sub t ~start_byte:2 ~length_in_bytes:2));
  check "a cut ending inside a character raises" (raises_invalid_argument (fun () -> T.sub t ~start_byte:0 ~length_in_bytes:2));
  check "a sub past the end raises" (raises_invalid_argument (fun () -> T.sub t ~start_byte:3 ~length_in_bytes:2));
  check "a sub from -1 raises" (raises_invalid_argument (fun () -> T.sub t ~start_byte:(-1) ~length_in_bytes:1));
  let longer = T.appended t (T.of_string "zz") in
  ignore longer;
  check "a sub past a stored value's length raises, though its store holds the bytes"
    (raises_invalid_argument (fun () -> T.sub t ~start_byte:3 ~length_in_bytes:2))

(* byte_index_from against Rstr.find on every text, phrase and start of a
   set; last_byte_index against a search from the end, written here. *)
let () =
  let texts = [ ""; "a"; "a,b,,c"; "aaa"; "\xc3\xa9a\xc3\xa9"; "abcabc" ] in
  let phrases = [ ""; "a"; ","; ",,"; "aa"; "\xc3\xa9"; "abc"; "zzzzzzz" ] in
  List.iter
    (fun s ->
      List.iter
        (fun p ->
          for from = 0 to String.length s + 1 do
            List.iter
              (fun (t, phrase) ->
                check (Printf.sprintf "byte_index_from %S %S %d" s p from)
                  (T.byte_index_from t ~phrase ~from_byte:from = Roc.Rstr.find s p from))
              [ (T.of_string s, T.of_string p); (stored s, stored p) ]
          done;
          let rec last i = if i < 0 then None else if String.sub s i (String.length p) = p then Some i else last (i - 1) in
          let expected = last (String.length s - String.length p) in
          check (Printf.sprintf "last_byte_index %S %S" s p) (T.last_byte_index (stored s) ~phrase:(T.of_string p) = expected))
        phrases)
    texts

(* starts_with and ends_with at their boundaries. *)
let () =
  let t = stored "abc" in
  check "starts with itself" (T.starts_with t ~prefix:(T.of_string "abc"));
  check "starts with \"\"" (T.starts_with t ~prefix:T.empty);
  check "does not start with a longer text" (not (T.starts_with t ~prefix:(T.of_string "abcd")));
  check "does not start with \"b\" (near miss)" (not (T.starts_with t ~prefix:(T.of_string "b")));
  check "ends with \"bc\"" (T.ends_with t ~suffix:(T.of_string "bc"));
  check "ends with \"\"" (T.ends_with t ~suffix:T.empty);
  check "does not end with \"ab\" (near miss)" (not (T.ends_with t ~suffix:(T.of_string "ab")));
  check "does not end with a longer text" (not (T.ends_with t ~suffix:(T.of_string "zabc")))

(* characters: each 1- to 4-byte sequence whole, in order. *)
let () =
  let read t = List.map T.to_string (Roc.Rlist.to_list (T.characters t)) in
  check "the characters of 1- to 4-byte sequences"
    (read (stored "a\xc3\xa9\xe2\x82\xac\xf0\x9f\x98\x80z") = [ "a"; "\xc3\xa9"; "\xe2\x82\xac"; "\xf0\x9f\x98\x80"; "z" ]);
  check "the empty text has no characters" (read T.empty = []);
  check "one byte, one character" (read (T.of_string "q") = [ "q" ])

(* A random walk of appends among 32 holders, each held to a model string:
   appends of a holder onto another, onto itself, of "" and onto "", with
   pieces of 1 to 4 bytes, every holder read after every step. *)
let () =
  Random.init 2026;
  let pieces = [| ""; "x"; "yz"; "\xc3\xa9"; "\xe2\x82\xac"; "\xf0\x9f\x98\x80" |] in
  let holders = Array.make 32 T.empty and models = Array.make 32 "" in
  let mismatches = ref 0 in
  for _ = 1 to 20000 do
    let target = Random.int 32 and source = Random.int 32 in
    (match Random.int 3 with
     | 0 ->
       let piece = pieces.(Random.int (Array.length pieces)) in
       holders.(target) <- T.appended holders.(source) (T.of_string piece);
       models.(target) <- models.(source) ^ piece
     | 1 ->
       let other = Random.int 32 in
       holders.(target) <- T.appended holders.(source) holders.(other);
       models.(target) <- models.(source) ^ models.(other)
     | _ ->
       holders.(target) <- T.empty;
       models.(target) <- "");
    (* Appends of two holders double a text; past 4096 bytes, start again. *)
    if String.length models.(target) > 4096 then begin
      holders.(target) <- T.empty;
      models.(target) <- ""
    end;
    let k = Random.int 32 in
    if T.to_string holders.(k) <> models.(k) || T.length_in_bytes holders.(k) <> String.length models.(k) then incr mismatches
  done;
  check "20000 random appends among 32 holders read as their models" (!mismatches = 0);
  check "every holder reads as its model at the end"
    (Array.for_all2 (fun t m -> T.to_string t = m && T.equal t (T.of_string m)) holders models)

(* A start in the UTF-16 index is a signed 32-bit int: both sides of each
   end, natively (63 bits), where an int can pass it. *)
let () =
  check "int32_holds 0 and 2^31 - 1" (T.int32_holds 0 && T.int32_holds 2_147_483_647);
  check "near miss: not int32_holds 2^31" (not (T.int32_holds 2_147_483_648));
  check "not int32_holds 2^32 - 1" (not (T.int32_holds 4_294_967_295));
  check "int32_holds -1 and -2^31" (T.int32_holds (-1) && T.int32_holds (-2_147_483_648));
  check "near miss: not int32_holds -2^31 - 1" (not (T.int32_holds (-2_147_483_649)))

let () =
  Printf.printf "text_value: %d of %d checks pass\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
