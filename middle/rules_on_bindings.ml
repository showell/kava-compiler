(* The static rules on the bindings walk's facts. Roc oracle: KavaRules'
   defaults_held, math_held, searches_held, builtins_kept, search_calls,
   arity_held and block_functions_held. *)

open Bindings_facts

let refused rule (position : Lexer.source_position) why : (unit, Refusal.t) result = Error { Refusal.rule; why; position }

let defaults_held (facts : Bindings_facts.t) =
  match facts.defaults with
  | [] -> Ok ()
  | { position; owner = Parameter_default { function_name; parameter } } :: _ ->
    let function_said = match function_name with Named name -> "`" ^ name ^ "`" | Constructor_of class_name -> "class `" ^ class_name ^ "`'s constructor" | Unnamed -> "a function" in
    let owner = match parameter with Some name -> Printf.sprintf "%s's parameter `%s`" function_said name | None -> "a parameter of " ^ function_said in
    refused Defaults position
      (Printf.sprintf "defaults: %s has a default value, but a function takes exactly the parameters it declares: drop the default and pass the value at the call" owner)
  | { position; owner = Pattern_default } :: _ ->
    refused Defaults position
      "defaults: this default value is no literal, and a pattern's default is a literal (a number, a string, a boolean, `null` or `undefined`) or nothing: read the item, then test it: `const v = a === undefined ? d : a`"

(* The `Math` functions kava's own library, lib/math.kava, gives in kava,
   each with its name there: the one home of the pairs. A program that
   reads one of these is told to call the library's (docs/LANGUAGE.md,
   section 2.19). *)
let math_library_names =
  [ ("sin", "math_sin"); ("cos", "math_cos"); ("tan", "math_tan"); ("atan", "math_atan"); ("atan2", "math_atan2"); ("exp", "math_exp"); ("log", "math_log"); ("pow", "math_pow") ]

let math_held (facts : Bindings_facts.t) =
  let allowed = Hashtbl.create 16 in
  List.iter (fun name -> Hashtbl.replace allowed name ()) Builtin_table.math_members;
  let is_allowed (found : math_use) : bool = match found.reading with Read name -> Hashtbl.mem allowed name | Other -> false in
  match List.find_opt (fun found -> not (is_allowed found)) facts.math_uses with
  | None -> Ok ()
  | Some found -> (
    let listed = String.concat ", " (Long_lists.map (fun name -> "`" ^ name ^ "`") Builtin_table.math_members) in
    let library_name = match found.reading with Read name -> List.assoc_opt name math_library_names | Other -> None in
    match (found.reading, library_name) with
    | Read name, Some library_name ->
      let power_note = if name = "pow" then " (`**` is the integer power)" else "" in
      refused Math found.position
        (Printf.sprintf "math: `Math.%s` is not in kava: its digits differ between engines; use `%s` from kava/lib/math.kava, which gives the same digits on every target%s: kava has no modules yet, so put the library's text in front of the program's, as the canvas scenes' `.program` files do" name library_name power_note)
    | _ ->
      let what = match found.reading with Read name -> Printf.sprintf "`Math.%s` isn't one of kava's `Math` members" name | Other -> "`Math` is read only as a member, `Math.<name>`" in
      refused Math found.position
        (Printf.sprintf "math: %s, which are %s: `**` is the integer power, and a power of numbers is `math_pow` from kava/lib/math.kava" what listed))

let search_calls (facts : Bindings_facts.t) =
  List.filter_map (fun (site : builtin_call) -> match site.callee with Global_named "indexOfFrom" -> Some site.callee_position | _ -> None) facts.builtin_calls

let searches_held (facts : Bindings_facts.t) calls =
  let called = Hashtbl.create 16 in
  List.iter (fun (position : Lexer.source_position) -> Hashtbl.replace called position.offset ()) calls;
  match List.find_opt (fun (position : Lexer.source_position) -> not (Hashtbl.mem called position.offset)) facts.search_names with
  | None -> Ok ()
  | Some position ->
    refused Searches position
      "search: `indexOfFrom` is kava's own search from a position, written only as a call, `indexOfFrom(s, t, start)`: call it where the search is made"

let builtins_kept (facts : Bindings_facts.t) kinds =
  let replaced (member_write : member_write) =
    match member_write.written with
    | Of_prototype name -> Some (Printf.sprintf "into `%s.prototype`" name)
    | Of_builtin_global { name; key = Some key } -> Some (Printf.sprintf "over `%s.%s`" name key)
    | Of_builtin_global { name; key = None } -> Some (Printf.sprintf "into `%s`" name)
    | Property_of { key; receiver } -> (
      let builtin =
        match Receiver_kinds.receiver_kind kinds receiver with
        | Of_arrays -> Some (Builtin_table.Of_array key, "an array's")
        | Of_texts -> Some (Builtin_table.Of_text key, "a string's")
        | Unknown -> None
      in
      match builtin with
      | Some (called, owner) when Builtin_table.signature called <> None -> Some (Printf.sprintf "over %s `%s`" owner key)
      | Some _ | None -> None)
  in
  let reached_why (reached : reflective) =
    match reached with
    | Prototype_key -> "builtins: `__proto__` reaches an object's prototype, where the builtins live, and kava's builtins are fixed: name the property something else"
    | Global_object -> "builtins: `globalThis` reaches every builtin by another name, past the rules that hold each one: call a builtin by its own name"
    | Reflect_object -> "builtins: `Reflect` reaches every object's properties by a call, past the rules that hold each one: read and write each property by name"
    | Function_maker -> "builtins: `Function` makes functions from text, past every rule: write the function out"
    | Object_assign -> "builtins: `Object.assign` writes properties by a call, past the rules that hold each write: write each property, `o.key = value`"
    | Object_member name ->
      let listed = Long_lists.map (fun member -> "`" ^ member ^ "`") Builtin_table.object_members in
      let said = match List.rev listed with last :: (_ :: _ as before) -> String.concat ", " (List.rev before) ^ " and " ^ last | _ -> String.concat ", " listed in
      Printf.sprintf "builtins: `Object.%s` isn't one of kava's `Object` members, which are %s: anything else reaches past the rules that hold the builtins" name said
  in
  (* Every refusal the rule could make, the first written reported: the
     least place, a tie kept in the walk's order. *)
  let reached = Long_lists.map (fun (found : reflective_use) -> (found.position, reached_why found.reached)) facts.reflective_uses in
  let writes =
    List.filter_map
      (fun (member_write : member_write) ->
        Option.map
          (fun said -> (member_write.position, Printf.sprintf "builtins: this writes %s, and kava's builtins are fixed: name your own function instead" said))
          (replaced member_write))
      facts.member_writes
  in
  let first =
    List.fold_left
      (fun first ((position : Lexer.source_position), why) ->
        match first with Some ((kept : Lexer.source_position), _) when kept.offset <= position.offset -> first | _ -> Some (position, why))
      None (Long_lists.append reached writes)
  in
  match first with None -> Ok () | Some (position, why) -> refused Builtins position why

let arity_held (facts : Bindings_facts.t) kinds =
  let fault (site : builtin_call) =
    let given : Coercions.call_given = { argument_count = site.argument_count; has_spread = site.has_spread; receiver = Unspelled } in
    match site.callee with
    | Method_named { method_name; receiver; spelled } -> (
      let called = { given with receiver = spelled } in
      match Receiver_kinds.receiver_kind kinds receiver with
      | Of_arrays -> Coercions.arity_fault (Of_array method_name) called
      | Of_texts -> Coercions.arity_fault (Of_text method_name) called
      | Unknown -> Ok ())
    | Math_named member -> Coercions.arity_fault (Of_math member) given
    | Global_named name when Builtin_table.is_canvas_host (Of_global name) -> Ok ()
    | Global_named name -> Coercions.arity_fault (Of_global name) given
  in
  let rec sites (listed : builtin_call list) =
    match listed with [] -> Ok () | site :: rest -> ( match fault site with Ok () -> sites rest | Error why -> refused Arity site.position why)
  in
  sites facts.builtin_calls

let block_functions_held (facts : Bindings_facts.t) =
  let is_block (declared : function_declared) : bool =
    match declared.binding with Some binding -> variable_scope facts.variables binding = Some Block_scope | None -> false
  in
  match List.find_opt is_block facts.declared_functions with
  | None -> Ok ()
  | Some declared ->
    refused Block_functions declared.position
      (Printf.sprintf "`%s` is a function declared inside a block: declare it at the top of a function or the program, or bind it with `const`" declared.name)
