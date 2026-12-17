(* The JavaScript a checked build adds to a function. Roc oracle: KavaChecks. *)

type clause = { text : string; code : string; line : int }
type typed = { shape : Kava_types.shape; written : string }
type parameter_name = Named of string | Patterned
type parameter_type = Typed of typed | Untyped
type parameter = { name : parameter_name; shape : parameter_type; hold : Kava_types.hold; rest : bool; line : int; index : Tokens.index }
type result_type = Typed_result of { typed : typed; line : int } | Void | Untyped_result
type old = { local : string; code : string }
type contract = { parameters : parameter list; result : result_type; required : clause list; ensured : clause list; invariants : clause list; olds : old list }
type failure = { file : string; what : string; line : int }
type edge_guard = { argument_index : int; shape : Kava_types.shape; rest : bool; what : string; line : int }

let string_literal text =
  let out = Buffer.create (String.length text + 2) in
  Buffer.add_char out '"';
  String.iter
    (function
      | '"' -> Buffer.add_string out "\\\""
      | '\\' -> Buffer.add_string out "\\\\"
      | '\n' -> Buffer.add_string out "\\n"
      | byte -> Buffer.add_char out byte)
    text;
  Buffer.add_char out '"';
  Buffer.contents out

let place file line = Printf.sprintf "%s, line %d" file line

let guard test (failure : failure) =
  let said = string_literal (Printf.sprintf "kava: %s failed (%s)" failure.what (place failure.file failure.line)) in
  Printf.sprintf "if (!(%s)) $kava_fail(%s);" test said

let handed_over ~file ~name ~line =
  let said = string_literal (Printf.sprintf "kava: %s is spent: it was handed over (%s)" name (place file line)) in
  Printf.sprintf "((v) => (%s = $kava_poison(%s), v))($kava_live(%s))" name said name

let clause_guards file word clauses =
  Long_lists.map (fun (clause : clause) -> guard clause.code { file; what = word ^ " " ^ clause.text; line = clause.line }) clauses

let entry_checks file contract =
  let typed =
    List.filter_map
      (fun (parameter : parameter) ->
        match (parameter.name, parameter.shape) with
        | Named name, Typed { shape; written } ->
          Some (guard (Kava_types.check_text shape name) { file; what = Printf.sprintf "type %s: %s" name written; line = parameter.line })
        | _ -> None)
      contract.parameters
  in
  let saved = Long_lists.map (fun (old : old) -> Printf.sprintf "const %s = (%s);" old.local old.code) contract.olds in
  let lent =
    List.filter_map
      (fun (parameter : parameter) ->
        match (parameter.name, parameter.hold) with
        | Named name, Kava_types.Lent ->
          let said = string_literal (Printf.sprintf "kava: lent %s failed: it was written (%s)" name (place file parameter.line)) in
          Some (Printf.sprintf "%s = $kava_lend(%s, %s);" name name said)
        | _ -> None)
      contract.parameters
  in
  String.concat " " (Long_lists.append typed (Long_lists.append (clause_guards file "requires" contract.required) (Long_lists.append saved lent)))

let edge_guards contract =
  Long_lists.concat_map Fun.id
    (Long_lists.mapi
       (fun argument_index (parameter : parameter) ->
         match (parameter.name, parameter.shape) with
         | Named name, Typed { shape; written } ->
           [ { argument_index; shape; rest = parameter.rest; what = Printf.sprintf "type %s: %s" name written; line = parameter.line } ]
         | _ -> [])
       contract.parameters)

let edge_guard_test (guard : edge_guard) =
  let subject =
    if guard.rest then Printf.sprintf "$kava_a.slice(%d)" guard.argument_index else Printf.sprintf "$kava_a[%d]" guard.argument_index
  in
  Kava_types.check_text guard.shape subject

let exit_checks file contract =
  let result =
    match contract.result with
    | Typed_result { typed = { shape; written }; line } ->
      [ guard (Kava_types.check_text shape "result") { file; what = "type result: " ^ written; line } ]
    | Void | Untyped_result -> []
  in
  String.concat " " (Long_lists.append result (Long_lists.append (clause_guards file "ensures" contract.ensured) (clause_guards file "invariant" contract.invariants)))

(* `$kava_is_i32`'s test of an i32's range, from Kava_integers. *)
let i32_range_test =
  let i32 = Kava_integers.i32_range in
  Printf.sprintf "  return Number.isInteger(v) && v >= %.0f && v <= %.0f" i32.low i32.high

let take_method =
  String.concat "\n"
    [ "function $kava_take() {";
      "  if ($kava_take.key === undefined) {";
      "    const key = Symbol(\"kava take\");";
      "    const put = (proto, value) => Object.defineProperty(proto, key, { value });";
      "    put(Map.prototype, function (k) {";
      "      const v = this.get(k);";
      "      this.delete(k);";
      "      return v;";
      "    });";
      "    put(Array.prototype, function (i) { return this.splice(i, 1)[0]; });";
      "    put(Object.prototype, function () {";
      "      throw new Error(\"kava: `take` moves an item out of a Map or an Array\");";
      "    });";
      "    $kava_take.key = key;";
      "  }";
      "  return $kava_take.key;";
      "}";
      "" ]

let helpers =
  String.concat "\n"
    [ "function $kava_fail(message) {";
      "  throw new Error(message);";
      "}";
      "function $kava_is_i32(v) {";
      i32_range_test;
      "    && !Object.is(v, -0);";
      "}";
      "function $kava_is_i64(v) {";
      "  return Number.isSafeInteger(v) && !Object.is(v, -0);";
      "}";
      "function $kava_is_record(v, keys) {";
      "  return typeof v === \"object\" && v !== null && !Array.isArray(v)";
      "    && Object.keys(v).length === keys.length";
      "    && keys.every((k) => Object.prototype.hasOwnProperty.call(v, k));";
      "}";
      "function $kava_poison(message) {";
      "  const fail = () => $kava_fail(message);";
      "  return new Proxy({}, {";
      "    get: fail, set: fail, has: fail, deleteProperty: fail, ownKeys: fail,";
      "    getOwnPropertyDescriptor: fail, defineProperty: fail, getPrototypeOf: fail,";
      "  });";
      "}";
      "function $kava_live(v) {";
      "  if (v !== null && v !== undefined) { v[\"$kava live\"]; }";
      "  return v;";
      "}";
      "function $kava_lend(v, message) {";
      "  if (v === null || (typeof v !== \"object\" && typeof v !== \"function\")) {";
      "    return v;";
      "  }";
      "  const fail = () => $kava_fail(message);";
      "  const collection = v instanceof Map || v instanceof Set;";
      "  const writes = [\"set\", \"add\", \"delete\", \"clear\", $kava_take()];";
      "  // A counted build calls a method by its site's key, a Symbol.";
      "  const names = globalThis.$kava_key_names;";
      "  const name_of = (key) => (names && names.has(key) ? names.get(key) : key);";
      "  return new Proxy(v, {";
      "    get(target, key) {";
      "      const x = Reflect.get(target, key, target);";
      "      if (collection && typeof x === \"function\") {";
      "        if (writes.includes(name_of(key))) { return fail; }";
      "        return (...args) => $kava_lend(x.apply(target, args), message);";
      "      }";
      "      return typeof x === \"function\" ? x : $kava_lend(x, message);";
      "    },";
      "    set: fail, defineProperty: fail, deleteProperty: fail, setPrototypeOf: fail,";
      "  });";
      "}";
      take_method ]

let expects_reported = "$kava_expects_reported();\n"

let expect_helpers =
  String.concat "\n"
    [ "function $kava_expect(place, text, check) {";
      "  let held = false;";
      "  let threw = \"\";";
      "  try {";
      "    held = check() === true;";
      "  } catch (e) {";
      "    const said = e instanceof Error ? e.message : String(e);";
      "    threw = \" (it threw: \" + said + \")\";";
      "  }";
      "  if (!held) {";
      "    const failure = \"expect failed (\" + place + \"): \" + text + threw;";
      "    ($kava_expect.failures ??= []).push(failure);";
      "  }";
      "}";
      "function $kava_expects_reported() {";
      "  const failures = $kava_expect.failures ?? [];";
      "  for (const failure of failures) console.log(failure);";
      "  if (failures.length > 0) process.exit(1);";
      "}";
      "" ]
