(* Every builtin kava knows, one row each. Roc oracles: KavaCost's cost
   table and KavaCoercions' `signature`. *)

type owner = Array | String | Map | Set | Math | Object

type measure = Receiver_length | Receiver_and_argument_lengths | Receiver_and_argument_count | Receiver_sorted | Result_length | One

type argument_rule = Index | Text | Number | Scalar | Convertible | Passed

type builtin = Of_array of string | Of_text of string | Of_global of string | Of_math of string | Of_object of string

(* Who a row's builtin belongs to: a class's method, or a global function. *)
type row_owner = Method_of of owner | Global | Canvas_host

(* How a builtin is used: called with its parameters (the signature
   table's), read as a constant (`Math.PI`, `Math.E`), or neither listed. *)
type usage = Called of argument_rule list | Constant | Unlisted

(* A builtin: its owner and name, its cost measure if the cost table names
   it, its usage, how many of its last parameters a call may leave out
   (`optional`, 0 for nearly every builtin), and the type of what it
   answers when the row says (`answer`: the canvas host's readings). *)
type row = { row_owner : row_owner; name : string; measure : measure option; usage : usage; optional : int; answer : Kava_types.shape option }

let row row_owner name measure parameters =
  { row_owner; name; measure; usage = (match parameters with Some listed -> Called listed | None -> Unlisted); optional = 0; answer = None }

(* A canvas host function the VM provides (vm/builtin_rules.ml's
   canvas_natives; its arguments as vm/canvas.ml reads them), called with
   [parameters], the last [optional] of which the host defaults, answering
   [answer]. Its row holds typed code alone: untyped code calls the host as
   it always has, unchecked here, and the host's own name is no builtin
   global (`goto.speed = 1` is a program's own business). *)
let canvas ?(optional = 0) ?answer name parameters = { row_owner = Canvas_host; name; measure = None; usage = Called parameters; optional; answer }

(* A member of `Math` read as a number, costing one. The Roc's signature
   table gives it one Number parameter, as every unnamed `Math` member
   (KavaCoercions.roc:182); a constant is no function. *)
let constant name = { row_owner = Method_of Math; name; measure = Some One; usage = Constant; optional = 0; answer = None }

(* The rows: first the cost table's, in its order, one a method's owner
   (KavaCost.builtins lists `includes` once, for Array and String: two rows
   here), each with its signature; then the builtins only the signature
   table names, in its order. *)
let rows =
  let a = Method_of Array and s = Method_of String and m = Method_of Math in
  let one = Some One and receiver = Some Receiver_length in
  [ row a "includes" receiver (Some [ Passed ]); row s "includes" receiver (Some [ Text ]);
    row a "sort" (Some Receiver_sorted) (Some [ Passed ]);
    row a "indexOf" receiver (Some [ Passed ]); row s "indexOf" receiver (Some [ Text ]);
    row a "lastIndexOf" receiver (Some [ Passed ]); row s "lastIndexOf" receiver (Some [ Text ]);
    row a "shift" receiver (Some []);
    row a "join" receiver (Some [ Text ]);
    row a "unshift" (Some Receiver_and_argument_count) (Some [ Passed ]);
    row a "splice" (Some Receiver_and_argument_count) (Some [ Index; Index ]);
    row a "concat" (Some Receiver_and_argument_lengths) (Some [ Passed ]); row s "concat" (Some Receiver_and_argument_lengths) (Some [ Text ]);
    row a "slice" (Some Result_length) (Some [ Index; Index ]); row s "slice" (Some Result_length) (Some [ Index; Index ]);
    row a "map" receiver (Some [ Passed ]);
    row a "filter" receiver (Some [ Passed ]);
    row a "forEach" receiver (Some [ Passed ]);
    row a "reduce" receiver (Some [ Passed; Passed ]);
    row (Method_of Map) "get" one None;
    row (Method_of Map) "set" one None;
    row (Method_of Map) "has" one None; row (Method_of Set) "has" one None;
    row (Method_of Set) "add" one None;
    row (Method_of Map) "delete" one None; row (Method_of Set) "delete" one None;
    row a "some" receiver (Some [ Passed ]);
    row a "every" receiver (Some [ Passed ]);
    row a "find" receiver (Some [ Passed ]);
    row a "findIndex" receiver (Some [ Passed ]);
    row a "fill" receiver (Some [ Passed ]);
    row a "reverse" receiver (Some []);
    row s "toUpperCase" receiver (Some []);
    row s "toLowerCase" receiver (Some []);
    row s "trim" receiver (Some []);
    row s "split" receiver (Some [ Text ]);
    row s "startsWith" receiver (Some [ Text ]);
    row s "endsWith" receiver (Some [ Text ]);
    row a "push" one (Some [ Passed ]);
    row a "pop" one (Some []);
    (* An array's `at` is costed and has no signature: typed code's arity
       rule doesn't name it (KavaCoercions.signature). *)
    row a "at" one None; row s "at" one (Some [ Index ]);
    row s "charAt" one (Some [ Index ]);
    row s "charCodeAt" one (Some [ Index ]);
    row m "floor" one (Some [ Number ]);
    row m "ceil" one (Some [ Number ]);
    row m "round" one (Some [ Number ]);
    row m "trunc" one (Some [ Number ]);
    row m "abs" one (Some [ Number ]);
    row m "sign" one (Some [ Number ]);
    row m "sqrt" one (Some [ Number ]);
    row m "min" one (Some [ Number; Number ]);
    row m "max" one (Some [ Number; Number ]);
    row m "random" one (Some []);
    row m "fround" one (Some [ Number ]);
    row m "imul" one (Some [ Number; Number ]);
    constant "PI";
    constant "E";
    (* Only the signature table's. *)
    row a "flatMap" None (Some [ Passed ]);
    row a "take" None (Some [ Index ]);
    row s "substring" None (Some [ Index; Index ]);
    row s "codePointAt" None (Some [ Index ]);
    row s "repeat" None (Some [ Index ]);
    row s "padStart" None (Some [ Index; Text ]);
    row s "padEnd" None (Some [ Index; Text ]);
    row s "replaceAll" None (Some [ Text; Text ]);
    row s "trimStart" None (Some []);
    row s "trimEnd" None (Some []);
    row s "toString" None (Some []);
    row Global "String" None (Some [ Convertible ]);
    row Global "Number" None (Some [ Convertible ]);
    row Global "parseInt" None (Some [ Text; Index ]);
    row Global "parseFloat" None (Some [ Text ]);
    row Global "isNaN" None (Some [ Number ]);
    row Global "isFinite" None (Some [ Number ]);
    (* kava's own search from a position (KavaTypingEdits.search_edits). *)
    row Global "indexOfFrom" None (Some [ Text; Text; Index ]);
    row m "atan2" None (Some [ Number; Number ]);
    row m "hypot" None (Some [ Number; Number ]);
    row m "pow" None (Some [ Number; Number ]);
    (* The global `Object`'s members, its allow-list (the builtins rule
       refuses any other): each takes the object it reads. *)
    row (Method_of Object) "keys" None (Some [ Passed ]);
    row (Method_of Object) "values" None (Some [ Passed ]);
    row (Method_of Object) "entries" None (Some [ Passed ]);
    (* The canvas host's functions, in canvas_natives' order. A color is a
       string (the host refuses one that isn't a CSS color's text); `text`'s
       words are a string here, where the host takes a number too: typed
       code writes `String(n)`. `stroke`'s width defaults to 1 and `text`'s
       size to 16. `polygon` (an array of [x, y] arrays), `onClick` and
       `onCollect` (a function the host calls later) have no row:
       Coercions.parameters refuses them in typed code. *)
    canvas "background" [ Text ];
    canvas "fill" [ Text ];
    canvas "noFill" [];
    canvas ~optional:1 "stroke" [ Text; Number ];
    canvas "noStroke" [];
    canvas "line" [ Number; Number; Number; Number ];
    canvas "rect" [ Number; Number; Number; Number ];
    canvas "circle" [ Number; Number; Number ];
    canvas "ellipse" [ Number; Number; Number; Number ];
    canvas ~optional:1 "text" [ Text; Number; Number; Number ];
    canvas "forward" [ Number ];
    canvas "back" [ Number ];
    canvas "turn" [ Number ];
    canvas "penUp" [];
    canvas "penDown" [];
    canvas "goto" [ Number; Number ];
    canvas ~answer:Number "mouseX" [];
    canvas ~answer:Number "mouseY" [];
    canvas ~answer:Boolean "keyIsDown" [ Text ] ]

(* The rows by (owner, name), each key inserted once. *)
let by_key =
  let table = Hashtbl.create 128 in
  List.iter
    (fun r ->
      let key = (r.row_owner, r.name) in
      if Hashtbl.mem table key then invalid_arg ("Builtin_table: two rows for " ^ r.name);
      Hashtbl.replace table key r)
    rows;
  table

(* The costed methods' names, each once. *)
let costed_names =
  let table = Hashtbl.create 64 in
  List.iter (fun r -> if r.measure <> None then Hashtbl.replace table r.name ()) rows;
  table

let cost_measure owner method_name : measure option = match Hashtbl.find_opt by_key (Method_of owner, method_name) with Some r -> r.measure | None -> None

let is_costed_method method_name : bool = Hashtbl.mem costed_names method_name

let math_members = List.filter_map (fun r -> if r.row_owner = Method_of Math && r.measure <> None then Some r.name else None) rows

let owner_name (owner : owner) = match owner with Array -> "Array" | String -> "String" | Map -> "Map" | Set -> "Set" | Math -> "Math" | Object -> "Object"

(* The globals whose members are builtins, each once: every owner's name,
   every global function's, and `console`, whose members the table types
   no further. *)
let builtin_globals =
  let table = Hashtbl.create 32 in
  List.iter
    (fun r -> match r.row_owner with Method_of owner -> Hashtbl.replace table (owner_name owner) () | Global -> Hashtbl.replace table r.name () | Canvas_host -> ())
    rows;
  Hashtbl.replace table "console" ();
  table

let is_builtin_global name : bool = Hashtbl.mem builtin_globals name

let object_members = List.filter_map (fun r -> if r.row_owner = Method_of Object then Some r.name else None) rows

let row_found builtin =
  let key = match builtin with Of_array name -> (Method_of Array, name) | Of_text name -> (Method_of String, name) | Of_global name -> (Global, name) | Of_math name -> (Method_of Math, name) | Of_object name -> (Method_of Object, name) in
  match (Hashtbl.find_opt by_key key, builtin) with
  | Some found, _ -> Some found
  | None, Of_global name -> Hashtbl.find_opt by_key (Canvas_host, name)
  | None, _ -> None

let signature builtin =
  match (row_found builtin, builtin) with
  | Some { usage = Called parameters; _ }, _ -> Some parameters
  | Some { usage = Constant; _ }, _ -> None
  (* Every other member of `Math` takes one number. *)
  | (Some { usage = Unlisted; _ } | None), Of_math _ -> Some [ Number ]
  | (Some { usage = Unlisted; _ } | None), _ -> None

let optional_count builtin = match row_found builtin with Some r -> r.optional | None -> 0

let answer builtin = match row_found builtin with Some r -> r.answer | None -> None

let is_canvas_host builtin : bool = match row_found builtin with Some { row_owner = Canvas_host; _ } -> true | Some _ | None -> false

let canvas_host_names = List.filter_map (fun r -> if r.row_owner = Canvas_host then Some r.name else None) rows

let is_constant builtin : bool = match row_found builtin with Some { usage = Constant; _ } -> true | Some { usage = Called _ | Unlisted; _ } | None -> false
