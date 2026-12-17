(* Typing's facts of a type and a number. Roc oracle: KavaTypingShapes. *)

open Kava_types

let reserved_names = [ "toI32"; "toI64"; "toNumber"; "divTrunc"; "divFloor"; "wrapI32"; "wrapI64"; "indexOfFrom" ]

(* A scalar's name is Kava_types.spelling's, its one home; a record keeps
   its fields in the order written, where spelling sorts them. *)
let rec written_name = function
  | (Number | Whole _ | Text | Boolean | Big) as scalar -> Kava_types.spelling scalar
  | Array_of inner -> written_name inner ^ "[]"
  | Record fields -> "{ " ^ String.concat ", " (Long_lists.map (fun (name, field) -> name ^ ": " ^ written_name field) fields) ^ " }"
  | Instance class_name -> class_name
  | Map_of (key, value) -> "Map<" ^ written_name key ^ ", " ^ written_name value ^ ">"
  | Set_of item -> "Set<" ^ written_name item ^ ">"
  | Union union -> union.name

let is_changeable shape : bool = match shape with Array_of _ | Record _ | Instance _ | Map_of _ | Set_of _ -> true | Number | Whole _ | Text | Boolean | Big | Union _ -> false

let is_numeric shape : bool = match shape with Number | Whole _ -> true | _ -> false

let is_integer shape : bool = match shape with Whole _ -> true | _ -> false

let rec innermost = function Array_of inner -> innermost inner | shape -> shape

let articled_name shape = (if is_integer (innermost shape) then "an " else "a ") ^ written_name shape

let is_same_scalar one other : bool = Kava_types.equal one other && not (is_changeable one)

let meeting_type one other =
  match (one, other) with
  | Whole I32, Whole I64 | Whole I64, Whole I32 -> Some (Whole I64)
  | Whole I32, Number | Number, Whole I32 -> Some Number
  | _ -> if is_numeric one && Kava_types.equal one other then Some one else None

let is_integer_literal value (spelling : Lexer.spelling) : bool =
  let safe = Kava_integers.safe_integer_range in
  spelling = Integer && value <= safe.high && value >= safe.low

let is_negative_zero value : bool = value = 0.0 && Float.sign_bit value

let is_literal_value value shape : bool =
  match shape with
  | Number | Whole I64 -> true
  | Whole I32 -> value >= Kava_integers.i32_range.low && value <= Kava_integers.i32_range.high
  | _ -> false

let is_literal_default (code : Ast.expression) shape : bool =
  match code with
  | Number _ when shape = Number -> true
  | Number (value, spelling) -> is_integer_literal value spelling && is_literal_value value shape
  | Text _ -> shape = Text
  | Boolean _ -> shape = Boolean
  | _ -> false

let is_read_by_index item : bool =
  match item with Record fields -> List.for_all (fun (_, field) -> not (is_changeable field)) fields | _ -> not (is_changeable item)

let is_widened_exactly found shape : bool = match meeting_type found shape with Some met -> Kava_types.equal met shape | None -> false

let is_fit (known : Known.known) shape : bool =
  match known with
  | Declared found -> Kava_types.equal found shape || is_widened_exactly found shape
  | Plain found -> is_same_scalar found shape || is_widened_exactly found shape
  | Literal | Unassigned | Unknown _ -> false

type provenance = Declared_type | Inferred_type

type operand = Typed_operand of Kava_types.shape * provenance | Literal_operand | Untyped_operand

let operand (known : Known.known) =
  match known with
  | Declared shape -> Typed_operand (shape, Declared_type)
  | Plain shape -> Typed_operand (shape, Inferred_type)
  | Literal -> Literal_operand
  | Unassigned | Unknown _ -> Untyped_operand

let evidence (known : Known.known) : Coercions.evidence =
  match known with
  | Declared shape | Plain shape -> Shaped shape
  | Literal -> Literal
  | Unknown { why = Is_function; _ } -> A_function
  | Unassigned | Unknown _ -> Unproved

let text_method_answer = function
  | "slice" | "charAt" | "toUpperCase" | "toLowerCase" | "trim" | "replaceAll" | "padStart" | "padEnd" | "repeat" | "toString" -> Some Text
  | "split" -> Some (Array_of Text) (* a fresh array of the pieces, which nothing else holds *)
  | "indexOf" | "lastIndexOf" -> Some (Whole I64)
  | "charCodeAt" -> Some Number
  | "startsWith" | "endsWith" | "includes" -> Some Boolean
  | _ -> None

type parameter_types = { name : string; shape : Kava_types.shape option; is_rest : bool }

type result_type = Typed_result of Kava_types.shape | Void_result | Untyped_result

type function_types = { name : string option; parameters : parameter_types list; result : result_type }

(* A rest parameter as one argument sees it: its item's type. *)
let argument_parameter (parameter : parameter_types) =
  match parameter with { is_rest = true; shape = Some (Array_of item); _ } -> { parameter with shape = Some item } | _ -> parameter

let filled_parameters (signature : function_types) count =
  let rec fill index (left : parameter_types list) filled =
    if index >= count then List.rev filled
    else
      match left with
      | [ last ] when last.is_rest -> fill (index + 1) left (Some (argument_parameter last) :: filled)
      | parameter :: rest -> fill (index + 1) rest (Some (argument_parameter parameter) :: filled)
      | [] -> fill (index + 1) [] (None :: filled)
  in
  fill 0 signature.parameters []

let is_same_shape one other : bool =
  match (one, other) with Some one, Some other -> Kava_types.equal one other | None, None -> true | Some _, None | None, Some _ -> false

let is_same_signature (one : function_types option) (other : function_types option) : bool =
  match (one, other) with
  | None, None -> true
  | Some one, Some other ->
    let is_same_parameter (mine : parameter_types) (theirs : parameter_types) : bool = mine.is_rest = theirs.is_rest && is_same_shape mine.shape theirs.shape in
    let is_same_result : bool =
      match (one.result, other.result) with
      | Typed_result mine, Typed_result theirs -> Kava_types.equal mine theirs
      | Void_result, Void_result | Untyped_result, Untyped_result -> true
      | _ -> false
    in
    List.compare_lengths one.parameters other.parameters = 0 && List.for_all2 is_same_parameter one.parameters other.parameters && is_same_result
  | Some _, None | None, Some _ -> false
