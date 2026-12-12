(* Roc's Str: valid UTF-8 bytes, held as an OCaml string. Only from_utf8
   makes one from bytes, and it checks them. *)

type t = string

type utf8_problem =
  | Invalid_start_byte
  | Unexpected_end_of_sequence
  | Expected_continuation
  | Overlong_encoding
  | Codepoint_too_large
  | Encodes_surrogate_half

type bad_utf8 = { problem : utf8_problem; index : int }

(* The failing builtins' errors, one ordinary variant per builtin. *)
type from_utf8_error = Bad_utf8 of bad_utf8
type split_first_error = No_delimiter

type split = { before : t; after : t }

let to_utf8 (s : t) =
  let out = ref Rlist.empty in
  String.iter (fun c -> out := Rlist.append !out (Char.code c)) s;
  !out

(* The first ill-formed sequence (src/builtins/str.zig, the specification
   beside fromUtf8's tests): a lead byte's length from its bits alone;
   running past the end; a byte that is no continuation; then the lead and
   second byte decide overlong forms, surrogates and code points past
   U+10FFFF. *)
let first_problem b =
  let n = Bytes.length b in
  let byte i = Char.code (Bytes.get b i) in
  let rec from i =
    if i >= n then None
    else
      let lead = byte i in
      let length =
        if lead <= 0x7F then 1
        else if lead >= 0xC0 && lead <= 0xDF then 2
        else if lead >= 0xE0 && lead <= 0xEF then 3
        else if lead >= 0xF0 && lead <= 0xF7 then 4
        else 0
      in
      if length = 0 then Some { index = i; problem = Invalid_start_byte }
      else if i + length > n then Some { index = i; problem = Unexpected_end_of_sequence }
      else
        let rec continuations k = k >= i + length || (byte k land 0xC0 = 0x80 && continuations (k + 1)) in
        if not (continuations (i + 1)) then Some { index = i; problem = Expected_continuation }
        else
          let problem =
            if length = 1 then None
            else
              let second = byte (i + 1) in
              match lead with
              | 0xC0 | 0xC1 -> Some Overlong_encoding
              | 0xE0 when second < 0xA0 -> Some Overlong_encoding
              | 0xED when second >= 0xA0 -> Some Encodes_surrogate_half
              | 0xF0 when second < 0x90 -> Some Overlong_encoding
              | 0xF4 when second >= 0x90 -> Some Codepoint_too_large
              | 0xF5 | 0xF6 | 0xF7 -> Some Codepoint_too_large
              | _ -> None
          in
          match problem with
          | Some p -> Some { index = i; problem = p }
          | None -> from (i + length)
  in
  from 0

let from_utf8 bytes : (t, from_utf8_error) result =
  let b = Bytes.create (Rlist.len bytes) in
  let at = ref 0 in
  Rlist.iter bytes (fun byte ->
      Bytes.set b !at (Char.chr byte);
      incr at);
  match first_problem b with
  | None -> Ok (Bytes.to_string b)
  | Some bad -> Error (Bad_utf8 bad)

let count_utf8_bytes (s : t) = String.length s
let is_empty (s : t) = s = ""

(* The first place [needle] occurs in [s] at or after [from]. *)
let rec find s needle from =
  let n = String.length needle in
  if from + n > String.length s then None
  else if String.sub s from n = needle then Some from
  else find s needle (from + 1)

let split_first (s : t) (delimiter : t) : (split, split_first_error) result =
  match find s delimiter 0 with
  | None -> Error No_delimiter
  | Some at ->
    let after = at + String.length delimiter in
    Ok { before = String.sub s 0 at; after = String.sub s after (String.length s - after) }

(* Roc's Str.split_on: the parts around each occurrence of [separator], left
   to right, empty parts kept; an empty separator gives [s] alone
   (Builtin.roc: `"1,2,3".split_on("") == ["1,2,3"]`). *)
let split_on (s : t) (separator : t) : t Rlist.t =
  if separator = "" then Rlist.of_list [ s ]
  else
    let rec from start parts =
      match find s separator start with
      | None -> Rlist.append parts (String.sub s start (String.length s - start))
      | Some at -> from (at + String.length separator) (Rlist.append parts (String.sub s start (at - start)))
    in
    from 0 Rlist.empty

(* Roc's Str.contains: whether [needle] occurs in [s]; an empty needle
   always (the pinned Roc's repl). *)
let contains (s : t) (needle : t) = find s needle 0 <> None

let starts_with (s : t) (prefix : t) =
  String.length prefix <= String.length s && String.sub s 0 (String.length prefix) = prefix

(* The text with each ASCII letter upper-cased (lower-cased); every other
   byte as it is (Builtin.roc's with_ascii_uppercased and _lowercased). *)
let with_ascii_uppercased (s : t) : t = String.uppercase_ascii s
let with_ascii_lowercased (s : t) : t = String.lowercase_ascii s

(* Whether the bytes end with the suffix's; an empty suffix always. *)
let ends_with (s : t) (suffix : t) =
  let n = String.length s and k = String.length suffix in
  k <= n && String.sub s (n - k) k = suffix

let concat (a : t) (b : t) = a ^ b

let is_eq (a : t) (b : t) = String.equal a b

(* Roc's Str.join_with: the parts with the separator between each two. *)
let join_with (parts : t Rlist.t) (separator : t) =
  let out = Buffer.create 64 in
  let first = ref true in
  Rlist.iter parts (fun part ->
      if not !first then Buffer.add_string out separator;
      first := false;
      Buffer.add_string out part);
  Buffer.contents out

(* Roc's Str.repeat: [n] copies, one after another. *)
let repeat (s : t) n = String.concat "" (List.init n (fun _ -> s))
