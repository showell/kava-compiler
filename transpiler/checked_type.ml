(* A type as the checker writes it in roc-types' output (`List(U8), U64 ->
   U8`), parsed once, at the join, so nothing later reads a type as text.

   A dedicated type rather than Syntax.type_expression: the checker's types
   have no spans, carry type variables (`_b`, `b`) and open rows (`..`),
   and print a record's fields sorted, often with aliases expanded
   (`Lexer.Break` as `[NewLine, SameLine]`); the syntax's annotations have
   none of that. *)

type t =
  | Named of string  (** `U64`, `Str`, `Lexer.Scan` *)
  | Applied of { constructor : string; arguments : t list }  (** `List(U8)` *)
  | Function of { parameters : t list; result : t }
  | Record of { fields : (string * t) list; record_is_open : bool }
  | Tag_union of { tags : (string * t list) list; union_is_open : bool }
  | Type_variable of string  (** `b`, `_b` *)
  | Tuple of t list  (** `(A, B)` *)
  | Constrained of { constrained : t; constraints : constraint_ list }
      (** `t where [b.is_eq : b, b -> Bool]` *)

(* One `where` constraint: a type variable's method and its type. *)
and constraint_ = { variable : string; method_name : string; method_type : t }

exception Unparsed of string

let parse text =
  let n = String.length text in
  let at = ref 0 in
  let stop why = raise (Unparsed (Printf.sprintf "%s at byte %d of %S" why !at text)) in
  let peek () = if !at < n then Some text.[!at] else None in
  let skip_spaces () = while !at < n && text.[!at] = ' ' do incr at done in
  let looking_at word = !at + String.length word <= n && String.sub text !at (String.length word) = word in
  let expect word = skip_spaces (); if looking_at word then at := !at + String.length word else stop ("expected " ^ word) in
  (* A name's bytes; `!` ends an effectful function's name, a host
     record's field among them (`emit!`). *)
  let is_name_byte c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '_' || c = '.' || c = '!' in
  let name () =
    skip_spaces ();
    let start = !at in
    while !at < n && is_name_byte text.[!at] do incr at done;
    if !at = start then stop "expected a name";
    String.sub text start (!at - start)
  in
  (* Items up to [close], separated by commas; [open_row] says whether a
     `..` (with or without a variable) ended them. *)
  let items close item =
    let rec more acc =
      skip_spaces ();
      if looking_at close then (at := !at + String.length close; (List.rev acc, false))
      else if looking_at ".." then begin
        at := !at + 2;
        while !at < n && is_name_byte text.[!at] do incr at done;
        expect close;
        (List.rev acc, true)
      end
      else
        let x = item () in
        skip_spaces ();
        if looking_at "," then (incr at; more (x :: acc)) else begin
          expect close;
          (List.rev (x :: acc), false)
        end
    in
    more []
  in
  (* A function's arrow: `->`, or Roc's `=>`, a function with effects. Both
     are one OCaml function type, since any OCaml function may have effects;
     so the type keeps no mark of the arrow, and [to_string] writes `->`. *)
  let skip_arrow () = if looking_at "->" || looking_at "=>" then (at := !at + 2; true) else false in
  let rec single () =
    skip_spaces ();
    match peek () with
    | Some '{' ->
      incr at;
      let fields, record_is_open = items "}" (fun () -> let label = name () in expect ":"; let t = whole () in (label, t)) in
      Record { fields; record_is_open }
    | Some '[' ->
      incr at;
      let tags, union_is_open =
        items "]" (fun () ->
            let tag = name () in
            if looking_at "(" then (incr at; (tag, fst (items ")" whole))) else (tag, []))
      in
      Tag_union { tags; union_is_open }
    | Some '(' -> (
      incr at;
      match fst (items ")" whole) with [ t ] -> t | many -> Tuple many)
    | _ ->
      let word = name () in
      if looking_at "(" then (incr at; Applied { constructor = word; arguments = fst (items ")" whole) })
      else if word.[0] >= 'A' && word.[0] <= 'Z' then Named word
      else Type_variable word
  (* A function's parameters are a comma list before its arrow; elsewhere a
     comma ends the type. *)
  and whole () =
    let first = single () in
    skip_spaces ();
    if skip_arrow () then Function { parameters = [ first ]; result = whole () } else first
  in
  let top () =
    let rec parameters acc =
      let t = single () in
      skip_spaces ();
      if looking_at "," then (incr at; parameters (t :: acc))
      else if skip_arrow () then Function { parameters = List.rev (t :: acc); result = whole () }
      else if acc = [] then t
      else stop "a comma list with no arrow"
    in
    parameters []
  in
  let t = top () in
  skip_spaces ();
  let t =
    if looking_at "where" then begin
      at := !at + 5;
      expect "[";
      let rec constraints acc =
        let dotted = name () in
        let variable, method_name =
          match String.index_opt dotted '.' with
          | Some i -> (String.sub dotted 0 i, String.sub dotted (i + 1) (String.length dotted - i - 1))
          | None -> stop "a constraint with no method"
        in
        expect ":";
        let method_type = top () in
        let acc = { variable; method_name; method_type } :: acc in
        skip_spaces ();
        if looking_at "," then (incr at; constraints acc) else (expect "]"; List.rev acc)
      in
      Constrained { constrained = t; constraints = constraints [] }
    end
    else t
  in
  skip_spaces ();
  if !at <> n then stop "text after the type";
  t

let rec to_string = function
  | Named name -> name
  | Applied { constructor; arguments } -> constructor ^ "(" ^ String.concat ", " (List.map to_string arguments) ^ ")"
  | Function { parameters; result } -> String.concat ", " (List.map to_string parameters) ^ " -> " ^ to_string result
  | Record { fields; record_is_open } ->
    "{ " ^ String.concat ", " (List.map (fun (l, t) -> l ^ ": " ^ to_string t) fields) ^ (if record_is_open then ", .." else "") ^ " }"
  | Tag_union { tags; union_is_open } ->
    let tag (name, payloads) = if payloads = [] then name else name ^ "(" ^ String.concat ", " (List.map to_string payloads) ^ ")" in
    "[" ^ String.concat ", " (List.map tag tags) ^ (if union_is_open then ", .." else "") ^ "]"
  | Type_variable name -> name
  | Tuple items -> "(" ^ String.concat ", " (List.map to_string items) ^ ")"
  | Constrained { constrained; constraints } ->
    to_string constrained ^ " where ["
    ^ String.concat ", " (List.map (fun c -> c.variable ^ "." ^ c.method_name ^ " : " ^ to_string c.method_type) constraints)
    ^ "]"
(* A local Result whose error union is one bare tag (`[Err([NotStatic]),
   Ok(Str)]`), which translates as an option. A function's declared Try is
   not one: the checker prints it as `Try(...)`. *)
let is_local_optional_result = function
  | Some (Tag_union { tags; _ }) -> (
    match List.sort compare tags with
    | [ ("Err", [ Tag_union { tags = [ (_, []) ]; _ } ]); ("Ok", [ _ ]) ] -> true
    | _ -> false)
  | _ -> false

(* A type the module declares at its top level, outside its nominal type's
   block (Vm.roc's `ArrayCall`, `Walk`), is printed by the checker without
   its module: `ArrayCall`, where a type declared inside the block is
   `Vm.Settings`. Each such name, among [own] (the module's declared type
   names), is qualified with [module_name], so every later rule sees one
   spelling. A name with a dot, or one the module doesn't declare (a
   builtin, `U64`), is left as it is. *)
let rec qualified_own ~module_name ~own t =
  let again = qualified_own ~module_name ~own in
  match t with
  | Named name when (not (String.contains name '.')) && List.mem name own -> Named (module_name ^ "." ^ name)
  | Named _ | Type_variable _ -> t
  | Applied { constructor; arguments } ->
    let constructor = if (not (String.contains constructor '.')) && List.mem constructor own then module_name ^ "." ^ constructor else constructor in
    Applied { constructor; arguments = List.map again arguments }
  | Function { parameters; result } -> Function { parameters = List.map again parameters; result = again result }
  | Record { fields; record_is_open } -> Record { fields = List.map (fun (l, f) -> (l, again f)) fields; record_is_open }
  | Tag_union { tags; union_is_open } -> Tag_union { tags = List.map (fun (n, ps) -> (n, List.map again ps)) tags; union_is_open }
  | Tuple items -> Tuple (List.map again items)
  | Constrained { constrained; constraints } ->
    Constrained { constrained = again constrained; constraints = List.map (fun c -> { c with method_type = again c.method_type }) constraints }
