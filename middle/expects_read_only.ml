(* The check that an `expect` only reads: expects_read_only.mli says what it
   refuses. Roc oracle: KavaOwnershipExpects. *)

let is_writing_operator operator : bool =
  match operator with
  | "=" | "+=" | "-=" | "*=" | "/=" | "%=" | "**=" | "<<=" | ">>=" | ">>>=" | "&=" | "|=" | "^=" | "&&=" | "||=" | "??=" | "++" | "--" -> true
  | _ -> false

(* What the token at [at] writes, worded for the refusal, if it writes. *)
let written (tokens : Tokens.t) at =
  let kind index = (Tokens.get tokens index).kind in
  match kind at with
  | Punct operator when is_writing_operator operator -> Some ("`" ^ operator ^ "`")
  | Name ("own" | "inout" as word) -> Some ("`" ^ word ^ "`")
  | Punct ("." | "?.") -> (
    match kind (Tokens.next at) with
    | Name method_name when kind (Tokens.plus at 2) = Punct "(" && Ownership_holds.is_changing_method method_name ->
      Some ("`." ^ method_name ^ "(...)`, which changes what it is called on")
    | _ -> None)
  | _ -> None

let expects_read_only (reader : Reader_facts.t) =
  let tokens = reader.tokens in
  let rec scan at (past : Tokens.index) =
    if at >= past then None
    else match written tokens at with Some what -> Some (at, what) | None -> scan (Tokens.next at) past
  in
  let rec each (expects : Reader_facts.expected list) =
    match expects with
    | [] -> Ok ()
    | expected :: rest -> (
      match scan (Tokens.next expected.keyword) (Tokens.next expected.semicolon) with
      | Some (at, what) ->
        Error { Refusal.rule = Expects; why = "an `expect` only reads, so it can't hold " ^ what; position = (Tokens.get tokens at).position }
      | None -> each rest)
  in
  each reader.expects
