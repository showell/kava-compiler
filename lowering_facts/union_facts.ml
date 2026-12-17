(* The union rules of every lowering, one home (the unions lane's review,
   finding 4, Steve 12-17): how a tagged union (LANGUAGE.md, "Tagged
   unions") is laid out, numbered and compared, written for no target.

   A union is lowered as a record of scalars, its UNION RECORD
   (record_fields): the field `tag`, an integer, its variant's number, its
   index among the union's tags in byte order (Kava_types.tags; tag_number);
   then one field for each payload field name the variants write, in tag
   order, each name's first type (a union whose variants give one name two
   types has a slot_conflict, which a lowering refuses). A variant's value
   leaves the other variants' fields 0 (literal_parts). The record is laid
   out as any record of scalars is (Record_layout's order), and a target
   keeps it as it keeps any such record, so a union holds no heap of its
   own. Value_kind reads every shape through lowered, so no kind is a
   union. Each union's record is one fields list, by the union's
   physical identity (typing hands an alias's one value to every use), and
   the list leads back to its union (record_union).

   A tag is compared only by `===` and `!==` with a written tag
   (compared_tag): typing refuses an order on a tag, and a lowering
   compares the two numbers. A tag read is compiled there alone, by its
   receiver (compared_tag_receiver); any other use of one is refused
   (tag_read_refusal), since a target holds the number, not the string. *)

(* The type of every union record's `tag`: an integer, its variant's
   number. A lowering reads a tag read's kind from here, never JavaScript's
   string, which typing proves. *)
let tag_shape : Kava_types.shape = Whole I64

(* A record's fields list, by its physical identity, held weakly. *)
module Fields_memo = Ephemeron.K1.Make (struct
  type t = (string * Kava_types.shape) list
  let equal = ( == )
  let hash = Hashtbl.hash
end)

module Union_memo = Ephemeron.K1.Make (struct
  type t = Kava_types.union
  let equal = ( == )
  let hash = Hashtbl.hash
end)

let union_records : (string * Kava_types.shape) list Union_memo.t = Union_memo.create 16
let record_unions : Kava_types.union Fields_memo.t = Fields_memo.create 16

let record_fields (union : Kava_types.union) : (string * Kava_types.shape) list =
  match Union_memo.find_opt union_records union with
  | Some fields -> fields
  | None ->
      let seen = Hashtbl.create 8 in
      let slots = ref [] in
      List.iter
        (fun tag ->
          match Kava_types.tagged_variant union tag with
          | Some (v : Kava_types.variant) ->
              List.iter
                (fun (name, shape) ->
                  if not (Hashtbl.mem seen name) then begin
                    Hashtbl.replace seen name ();
                    slots := (name, shape) :: !slots
                  end)
                v.payload
          | None -> ())
        (Kava_types.tags union);
      let fields = ("tag", tag_shape) :: List.rev !slots in
      Union_memo.replace union_records union fields;
      Fields_memo.replace record_unions fields union;
      fields

(* The union a record's fields list lowers, if it is a union record. *)
let record_union fields : Kava_types.union option = Fields_memo.find_opt record_unions fields

(* A variant's tag's number: its index among the union's tags. *)
let tag_number (union : Kava_types.union) tag : int =
  let rec find index = function [] -> invalid_arg ("Union_facts: no tag " ^ tag) | each :: rest -> if String.equal each tag then index else find (index + 1) rest in
  find 0 (Kava_types.tags union)

(* A payload field name two variants give two types, if one does. *)
let slot_conflict (union : Kava_types.union) : string option =
  let fields = record_fields union in
  List.find_map
    (fun (v : Kava_types.variant) ->
      List.find_map
        (fun (name, shape) -> match List.assoc_opt name fields with Some first when not (Kava_types.equal first shape) -> Some name | _ -> None)
        v.payload)
    union.variants

(* The place of a literal made here, no token's: Desugared, so its kind is
   its spelling's (Node_kinds.literal: Integer an integer, Decimal a number). *)
let made_here : Lexer.source_position = { line = 0; column = 0; offset = -1; origin = Desugared }

(* A union literal's parts as its union record's: the tag as its number,
   the variant's fields in written order, then 0 (or false) for each other
   field. Any other record's parts as they are. *)
let literal_parts fields (parts : Ast.object_part list) : Ast.object_part list =
  match (record_union fields, parts) with
  | Some union, Field { key = "tag"; value = Text tag } :: rest ->
      let written = List.filter_map (fun (part : Ast.object_part) -> match part with Field { key; _ } -> Some key | Object_spread _ -> None) rest in
      (* A payload field is a scalar (Type_aliases holds it), so its zero is
         one of three; any other shape here is a bug of the reader's. *)
      let zero (shape : Kava_types.shape) : Ast.expression =
        match shape with
        | Boolean -> Boolean false
        | Number -> Number (0.0, Decimal, made_here)
        | Whole _ -> Number (0.0, Integer, made_here)
        | Text | Big | Array_of _ | Record _ | Instance _ | Map_of _ | Set_of _ | Union _ ->
          invalid_arg ("Union_facts: the payload field of no scalar type " ^ Kava_types.spelling shape)
      in
      let missing =
        List.filter_map (fun (name, shape) -> if name = "tag" || List.mem name written then None else Some (Ast.Field { key = name; value = zero shape })) fields
      in
      Long_lists.append (Ast.Field { key = "tag"; value = Number (float_of_int (tag_number union tag), Integer, made_here) } :: rest) missing
  | _ -> parts

(* A shape with every union in it written as its union record; a shape
   with none is itself (physically), so the memos keyed by a fields list
   still meet typing's one value. *)
let lowered_records : (string * Kava_types.shape) list Fields_memo.t = Fields_memo.create 16

let rec lowered (shape : Kava_types.shape) : Kava_types.shape =
  match shape with
  | Union union -> Record (record_fields union)
  | Array_of item -> let l = lowered item in if l == item then shape else Array_of l
  | Set_of item -> let l = lowered item in if l == item then shape else Set_of l
  | Map_of (key, value) -> let l = lowered value in if l == value then shape else Map_of (key, l)
  | Record fields -> (
      match Fields_memo.find_opt lowered_records fields with
      | Some found -> if found == fields then shape else Record found
      | None ->
          let changed = ref false in
          let mapped = Long_lists.map (fun (name, field) -> let l = lowered field in if not (l == field) then changed := true; (name, l)) fields in
          let found = if !changed then mapped else fields in
          Fields_memo.replace lowered_records fields found;
          if found == fields then shape else Record found)
  | Number | Whole _ | Text | Boolean | Big | Instance _ -> shape

(* Whether a comparison of a union's tag with a written tag is one a
   lowering compiles: `===` and `!==` alone. *)
let is_tag_compare (operator : Ast.binary_operator) : bool = operator = Strict_equal || operator = Strict_not_equal

(* The union and the written tag of `u.tag === "A"` (or `!==`, either way
   round), given which expressions read a union's tag ([tag_union], the
   lowering's kinds); None for any other comparison. *)
let compared_tag ~operator ~(tag_union : Ast.expression -> Kava_types.union option) (left : Ast.expression) (right : Ast.expression) :
    (Kava_types.union * string) option =
  if not (is_tag_compare operator) then None
  else
    match (left, right) with
    | Text tag, other | other, Text tag -> (
      (* A written tag no variant has is no tag comparison (typing refuses
         it as always false), so tag_number is never asked of one. *)
      match tag_union other with
      | Some union when Kava_types.tagged_variant union tag <> None -> Some (union, tag)
      | _ -> None)
    | _ -> None

(* The receiver a lowering reads for [side], one operand of `left operator
   right`, when [side] is a union's tag read in a tag comparison
   (compared_tag): the comparison reads the receiver's tag number, so the
   tag read itself is never compiled as a value. None for any other side. *)
let compared_tag_receiver ~operator ~(tag_union : Ast.expression -> Kava_types.union option) (left : Ast.expression) (right : Ast.expression)
    (side : Ast.expression) : Ast.expression option =
  match side with
  | Member { receiver; key = "tag"; _ } when tag_union side <> None && compared_tag ~operator ~tag_union left right <> None -> Some receiver
  | _ -> None

(* What a lowering refuses, in its refusal's words, for a union's tag read
   anywhere but a tag comparison. *)
let tag_read_refusal = "a union's tag used as a string (compare it with a written tag, `u.tag === \"A\"`)"
