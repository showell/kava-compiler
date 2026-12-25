open Middle
open Lowering_facts
open Counted_tree

type doc = Leaf of string | Node of string * doc list

let width = 100

let rec flat (d : doc) : string =
  match d with
  | Leaf s -> s
  | Node (head, []) -> "(" ^ head ^ ")"
  | Node (head, children) -> "(" ^ head ^ " " ^ String.concat " " (Long_lists.map flat children) ^ ")"

let rec render (out : Buffer.t) (indent : int) (d : doc) : unit =
  let one = flat d in
  match d with
  | Node (head, children) when children <> [] && indent + String.length one > width ->
      Buffer.add_string out ("(" ^ head);
      List.iter
        (fun child ->
          Buffer.add_char out '\n';
          Buffer.add_string out (String.make (indent + 2) ' ');
          render out (indent + 2) child)
        children;
      Buffer.add_char out ')'
  | Leaf _ | Node _ -> Buffer.add_string out one

let place (p : Source_position.t) : string = Printf.sprintf "%d:%d" p.line p.column

let operator (o : Operators.binary_operator) : string =
  match o with
  | Add -> "+"
  | Subtract -> "-"
  | Multiply -> "*"
  | Divide -> "/"
  | Remainder -> "%"
  | Power -> "**"
  | Strict_equal -> "==="
  | Strict_not_equal -> "!=="
  | Less -> "<"
  | Less_or_equal -> "<="
  | Greater -> ">"
  | Greater_or_equal -> ">="
  | Bit_and -> "&"
  | Bit_or -> "|"
  | Bit_exclusive_or -> "^"
  | Shift_left -> "<<"
  | Shift_right -> ">>"
  | Shift_right_unsigned -> ">>>"

let unary (o : Operators.unary_operator) : string =
  match o with Negate -> "negated" | Plus -> "plus" | Bit_not -> "bit-not" | Not -> "not" | Type_of -> "typeof"

let held_text (h : held) : string = match h with Static c -> Classes.spelling c | Dynamic -> "dynamic"

let logical (o : Operators.logical_operator) : string = match o with And -> "&&" | Or -> "||" | Nullish -> "??"

let step (s : Operators.step) : string = match s with Increment -> "++" | Decrement -> "--"

let width_text (w : Kava_integers.integer_type) : string = match w with I32 -> "i32" | I64 -> "i64"

let number (f : float) : string = Printf.sprintf "%.17g" f

let temporary (Temporary n) : string = "t" ^ string_of_int n

let hold (Hold n) : string = "h" ^ string_of_int n

let words (xs : string list) : string = String.concat " " xs

let kept (k : kept) : string =
  match k with
  | Given_to_its_place -> "given"
  | Until_statement_end t -> "until-statement-end " ^ temporary t
  | Until_scope_end h -> "until-scope-end " ^ hold h

let old_text (o : old_text) : string = match o with Old_kept -> "old-kept" | Old_dropped -> "old-dropped"

let append_text (a : append) : string =
  match a with
  | In_place -> "in-place"
  | Joined { old_held; old } -> "joined " ^ (if old_held then "old-held " else "old-unheld ") ^ old_text old

let exit_text (e : exit) : string = match e with Break_to i -> "break " ^ string_of_int i | Continue_to i -> "continue " ^ string_of_int i

let labels (ls : int list) : string = "labels [" ^ words (Long_lists.map string_of_int ls) ^ "]"

let holds (hs : hold list) : string = "[" ^ words (Long_lists.map hold hs) ^ "]"

let names_seen : (string, int list) Hashtbl.t = Hashtbl.create 64

let local (l : local) : string =
  let ids = Option.value ~default:[] (Hashtbl.find_opt names_seen l.name) in
  if not (List.mem l.local ids) then Hashtbl.replace names_seen l.name (l.local :: ids);
  let shown = if List.length ids > 1 || (ids <> [] && not (List.mem l.local ids)) then l.name ^ "#" ^ string_of_int l.local else l.name in
  shown ^ ":" ^ match l.cls with Some h -> held_text h | None -> "?"

let rec value (v : value) : doc =
  match v with
  | Integer i -> integer i
  | Number n -> number_node n
  | Boolean b -> boolean b
  | Text t -> text t
  | Array a -> array a
  | Effect e -> effect e
  | Dynamic d -> dynamic d

and dynamic (d : dynamic) : doc =
  match d.form with
  | Boxed v -> Node ("boxed", [ value v ])
  | Dynamic_common c -> common "dyn" dynamic c
  | Undefined_value -> Leaf "undefined"
  | Null_value -> Leaf "null"
  | Dynamic_unary (o, x) -> Node (unary o ^ ":dyn", [ dynamic x ])
  | Dynamic_binary (o, a, b) -> Node (operator o ^ ":dyn", [ dynamic a; dynamic b ])
  | Dynamic_logical { operator = o; left; right } -> Node (logical o ^ ":dyn", [ dynamic left; part dynamic right ])

and part : 'r. ('r -> doc) -> 'r part -> doc =
 fun print p ->
  match p.then_dropped with
  | [] -> print p.run
  | dropped -> Node ("then-drop [" ^ words (Long_lists.map temporary dropped) ^ "]", [ print p.run ])

and common : 'f. string -> ('f node -> doc) -> 'f common -> doc =
 fun kind print c ->
  match c with
  | Read l -> Leaf ("(read:" ^ kind ^ " " ^ local l ^ ")")
  | Call { site; arguments; passing } -> Node ("call:" ^ kind ^ " " ^ site.callee.name ^ site_text site passing, Long_lists.map value arguments)
  | Item { array = a; index; trapped = t; proved = p } -> Node ("item:" ^ kind ^ trapped t ^ proved p, [ array a; integer index ])
  | Conditional { test; arms } -> (
      match arms with
      | Selectable (yes, no) -> Node ("conditional-selectable:" ^ kind, [ boolean test; print yes; print no ])
      | Branched (yes, no) -> Node ("conditional-branched:" ^ kind, [ boolean test; part print yes; part print no ]))

and site_text (s : call_site) (passing : passing list) : string =
  let given = function Literal_argument -> "literal" | Local_argument { aliasable = true; _ } -> "aliasable" | Local_argument _ -> "local" | Evaluated_argument -> "value" in
  (if s.loops > 0 then " loops " ^ string_of_int s.loops else "")
  ^ if List.for_all (( = ) Evaluated_argument) passing then "" else " passing [" ^ words (Long_lists.map given passing) ^ "]"

and span_text (s : span option) : string =
  match s with
  | None -> ""
  | Some { span_id; index; limit; arrays; _ } ->
      let limit = match limit with Constant_limit n -> Int64.to_string n | Local_limit l -> local l | Length_limit l -> local l ^ ".length" in
      " span" ^ string_of_int span_id ^ " " ^ local index ^ " < " ^ limit ^ " [" ^ words (Long_lists.map local arrays) ^ "]"

and proved (p : proved_access option) : string = match p with None -> "" | Some { span_id; _ } -> " span" ^ string_of_int span_id

and trapped (t : trapped option) : string =
  match t with
  | None -> ""
  | Some { check = Proved_safe; _ } -> " safe"
  | Some { check = Written; _ } -> " checked"
  | Some { check = Kept; _ } -> " kept"
  | Some { check = Divisor_tested { zero_tested; overflow_tested }; _ } ->
      " tests" ^ (if zero_tested then " zero" else "") ^ if overflow_tested then " overflow" else ""

and integer (i : integer) : doc =
  match i.form with
  | Integer_constant n -> Leaf (Int64.to_string n)
  | Integer_common c -> common "int" integer c
  | Negated { value = x; trapped = t } -> Node ("negated" ^ trapped t, [ integer x ])
  | Bit_not x -> Node ("bit-not", [ integer x ])
  | Arithmetic { operator = o; left = a; right = b; trapped = t } -> Node (operator o ^ trapped t, [ integer a; integer b ])
  | Text_length t -> Node ("text-length", [ text t ])
  | Array_length a -> Node ("array-length", [ array a ])
  | Pushed { array = a; value = v } -> Node ("pushed", [ array a; value v ])
  | Divided { floored; left; right; at; trapped = t } ->
      Node ((if floored then "divided-floored@" else "divided@") ^ place at ^ trapped (Some t), [ integer left; integer right ])
  | Wrapped { value = v; at; trapped = t } -> Node ("wrapped@" ^ place at ^ trapped t, [ integer v ])
  | Number_wrapped { value = v; at; trapped = t } -> Node ("wrapped@" ^ place at ^ trapped t, [ number_node v ])
  | Converted { width = w; source; at; trapped = t } -> Node ("converted " ^ width_text w ^ "@" ^ place at ^ trapped t, [ convertible source ])
  | Integer_math { math; arguments; trapped = t } -> Node ("math:int " ^ Ast.math_function_key math ^ trapped t, Long_lists.map integer arguments)

and convertible (c : convertible) : doc =
  match c with Integer_source i -> integer i | Number_source n -> number_node n

and number_node (n : number) : doc =
  match n.form with
  | Number_constant f -> Leaf (number f)
  | Number_common c -> common "num" number_node c
  | Widened i -> Node ("widened", [ integer i ])
  | Number_negated x -> Node ("negated:num", [ number_node x ])
  | Number_arithmetic (o, a, b) -> Node (operator o ^ ":num", [ number_node a; number_node b ])
  | To_number { value = v; at; trapped = t } -> Node ("to-number@" ^ place at ^ trapped t, [ number_node v ])
  | Number_math { math; arguments } -> Node ("math:num " ^ Ast.math_function_key math, Long_lists.map number_node arguments)
  | Number_of_dynamic d -> Node ("to-number:dyn", [ dynamic d ])
  | Number_narrowed n -> narrowed "num" n
  | Text_read t -> Node ("of-text:num", [ text t ])

and boolean (b : boolean) : doc =
  match b.form with
  | Boolean_constant x -> Leaf (string_of_bool x)
  | Boolean_common c -> common "bool" boolean c
  | Not x -> Node ("not", [ boolean x ])
  | Integer_truth i -> Node ("truth:int", [ integer i ])
  | Number_truth n -> Node ("truth:num", [ number_node n ])
  | Text_truth t -> Node ("truth:text", [ text t ])
  | Dynamic_truth d -> Node ("truth:dyn", [ dynamic d ])
  | Boolean_narrowed n -> narrowed "bool" n
  | Compared c -> compared c
  | Logical { operator = o; left; right } -> Node (logical o, [ boolean left; part boolean right ])

and compared (c : compared) : doc =
  match c with
  | Integers_compared (o, a, b) -> Node (operator o ^ ":int", [ integer a; integer b ])
  | Booleans_equal { equal; left; right } -> Node ((if equal then "===" else "!==") ^ ":bool", [ boolean left; boolean right ])
  | Texts_compared (o, a, b) -> Node (operator o ^ ":text", [ text a; text b ])
  | Numbers_compared (o, a, b) -> Node (operator o ^ ":num", [ number_node a; number_node b ])
  | Dynamics_compared (o, a, b) -> Node (operator o ^ ":dyn", [ dynamic a; dynamic b ])
  | Never_equal { unequal; left; right } -> Node ((if unequal then "never-equal !==" else "never-equal ==="), [ value left; value right ])

and text (t : text) : doc =
  match t.form with
  | Constant_text s -> Leaf (Printf.sprintf "%S" s)
  | Text_common c -> common "text" text c
  | Counted ({ shares; kept = k }, inner) -> Node ("counted " ^ (if shares then "shares " else "no-share ") ^ kept k, [ text inner ])
  | Joined_text (a, b) -> Node ("joined", [ piece a; piece b ])
  | Template (head, rest) -> Node ("template " ^ Printf.sprintf "%S" head, List.concat_map (fun (p, s) -> [ piece p; Leaf (Printf.sprintf "%S" s) ]) rest)
  | Text_slice { text = s; from; upto } -> Node ("slice", [ text s; slice_end from; slice_end upto ])
  | Joined_items { array = a; separator } -> Node ("join", [ array a; text separator ])
  | Type_text d -> Node ("typeof", [ dynamic d ])
  | Text_narrowed n -> narrowed "text" n

and narrowed class_name (n : narrowed) : doc = Node ("narrowed:" ^ class_name ^ trapped (Some n.trapped), [ dynamic n.value ])

and slice_end (e : slice_end) : doc = match e with Literal_end n -> Leaf (Int64.to_string n) | Integer_end i -> integer i

and piece (p : piece) : doc = match p with Text_piece t -> text t | Made m -> made m

and made (m : made) : doc =
  match m with
  | Of_integer i -> Node ("of-int", [ integer i ])
  | Of_boolean b -> Node ("of-bool", [ boolean b ])
  | Of_number n -> Node ("of-num", [ number_node n ])
  | Of_dynamic d -> Node ("of-dyn", [ dynamic d ])

and array (a : array) : doc =
  let kind = "array " ^ Classes.spelling a.form.items in
  match a.form.made with
  | Array_common c -> common kind array c
  | Array_literal items -> Node ("literal:" ^ kind, Long_lists.map value items)
  | Program_arguments -> Leaf ("(program-arguments:" ^ kind ^ ")")

and effect (e : effect) : doc =
  match e.form with Effect_call { site; arguments; passing } -> Node ("call:effect " ^ site.callee.name ^ site_text site passing, Long_lists.map value arguments)

let write (w : write) : doc =
  match w with
  | Assigned { place = l; value = v } -> Node ("assign " ^ local l, [ value v ])
  | Stored { array = a; index; value = v; old; trapped = t; proved = p } ->
      Node ("store-item " ^ old_text old ^ trapped t ^ proved p, [ array a; integer index; value v ])
  | Integer_compound { place = l; operator = o; value = v; trapped = t } -> Node ("compound " ^ operator o ^ "= " ^ local l ^ trapped t, [ integer v ])
  | Number_compound { place = l; operator = o; value = v } -> Node ("compound:num " ^ operator o ^ "= " ^ local l, [ number_node v ])
  | Dynamic_compound { place = l; operator = o; value = v } -> Node ("compound:dyn " ^ operator o ^ "= " ^ local l, [ dynamic v ])
  | Integer_step { place = l; step = s; trapped = t } -> Leaf ("(step " ^ step s ^ " " ^ local l ^ trapped t ^ ")")
  | Number_step { place = l; step = s } -> Leaf ("(step:num " ^ step s ^ " " ^ local l ^ ")")
  | Dynamic_step { place = l; step = s } -> Leaf ("(step:dyn " ^ step s ^ " " ^ local l ^ ")")

let case_test : 'f. ('f node -> doc) -> 'f case_test -> doc =
 fun print t ->
  match t with Equal_to p -> Node ("equal-to", [ part print p ]) | Never_equal_to p -> Node ("never-equal-to", [ part value p ])

let rec statement (s : statement) : doc =
  match s with
  | Run p -> Node ("run", [ part value p ])
  | Print p -> Node ("print", [ part text p ])
  | Print_dynamic p -> Node ("print:dyn", [ part dynamic p ])
  | Write { write = p; position } -> Node ("write@" ^ place position, [ part write p ])
  | Declare { local = l; value = v; held; _ } ->
      Node ("declare " ^ local l ^ (match held with Some h -> " held " ^ hold h | None -> ""), [ part value v ])
  | Text_write { place = l; value = v; old; position } -> Node ("text-write " ^ local l ^ " " ^ old_text old ^ "@" ^ place position, [ part text v ])
  | Text_append { place = l; right; then_dropped; append; position } ->
      Node
        ( "text-append " ^ local l ^ " " ^ append_text append ^ " then-drop [" ^ words (Long_lists.map temporary then_dropped) ^ "]@" ^ place position,
          [ piece right ] )
  | If { test; yes; no; _ } -> Node ("if", [ part boolean test; block "then" yes; block "else" no ])
  | Loop { test_first; body; update; test_after; labels = ls; span; _ } ->
      Node
        ( "loop " ^ labels ls ^ span_text span,
          [ (match test_first with Some t -> Node ("test-first", [ part boolean t ]) | None -> Leaf "no-test-first");
            block "body" body;
            Node ("update", Long_lists.map statement update);
            (match test_after with Some t -> Node ("test-after", [ part boolean t ]) | None -> Leaf "no-test-after") ] )
  | Items { array = a; item; item_held; body; labels = ls } ->
      Node
        ( "items " ^ local item ^ (match item_held with Some h -> " held " ^ hold h | None -> "") ^ " " ^ labels ls,
          [ part array a; block "body" body ] )
  | Switch { switched; discriminant_held } -> (
      let held = match discriminant_held with Some h -> " held " ^ hold h | None -> "" in
      match switched with
      | Integer_switch (d, cases) -> Node ("switch:int" ^ held, part integer d :: Long_lists.map (case integer) cases)
      | Text_switch (d, cases) -> Node ("switch:text" ^ held, part text d :: Long_lists.map (case text) cases))
  | Scope b -> block "scope" b
  | Leave { exit; releases } -> Leaf ("(" ^ exit_text exit ^ " releases " ^ holds releases ^ ")")
  | Return { value = v; releases } ->
      Node ("return releases " ^ holds releases, match v with Some p -> [ part value p ] | None -> [])

and case : 'f. ('f node -> doc) -> 'f case -> doc =
 fun print c ->
  Node ("case", [ (match c.test with Some t -> case_test print t | None -> Leaf "default"); block "body" c.body ])

and block (name : string) (b : block) : doc = Node (name ^ " holds " ^ holds b.holds, Long_lists.map statement b.statements)

let function_body (f : function_body) : doc =
  let held = Long_lists.map (fun (l, h) -> local l ^ " " ^ hold h) f.held_parameters in
  Node
    ( "function " ^ f.signature.name ^ "(" ^ String.concat ", " (Long_lists.map (fun (p : parameter) -> held_text p.parameter_class ^ if p.written then " written" else "") f.signature.parameters) ^ "): "
      ^ (match f.signature.result with Some h -> held_text h | None -> "void")
      ^ " size " ^ string_of_int f.signature.size ^ (if f.signature.recursive then " recursive" else "")
      ^ " parameters (" ^ words (Long_lists.map local f.parameters) ^ ") held [" ^ String.concat ", " held ^ "]",
      [ block "body" f.body ] )

let entry_name (p : program) = "entry size " ^ string_of_int p.entry_size

let program_text (p : program) : string =
  Hashtbl.reset names_seen;
  ignore (Long_lists.map function_body p.functions, block (entry_name p) p.entry);
  let out = Buffer.create 4096 in
  List.iter
    (fun d ->
      render out 0 d;
      Buffer.add_char out '\n')
    (Long_lists.append (Long_lists.map function_body p.functions)
       (block (entry_name p) p.entry :: (if p.globals = [] then [] else [ Leaf ("(globals [" ^ words (Long_lists.map local p.globals) ^ "])") ])));
  Buffer.contents out
