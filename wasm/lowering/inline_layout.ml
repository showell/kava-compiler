(* A value's slots: the one home of how a value kept out of the heap is
   laid out as wasm values (docs: the record-values design's section 3,
   shared with the tagged unions' design). A tagged union is laid out here
   as its union record (Union_facts.record_fields: `tag`, its variant's
   number, then each payload field name once), so a union's slots, its
   inline array items and its place in a record's slots are this module's
   rule for that record, with nothing of its own. A value record (Value_records) is its fields in its
   field set's entry order (Record_layout), a nested value record's slots
   in its field's place, each a scalar's kind (an f64, an i64 or an i32
   boolean): Pose, { position: Vector, rotation: Rotation }, is position's
   x, y and z, then rotation's x, y, z and w. Asked only of a record whose
   every field, at every depth, is a scalar or such a record; any other
   shape is a bug of the caller's (Invalid_argument). *)

type slot = { path : string list; kind : Value_kind.t }

(* A record's slots, in order. *)
let rec record_slots (records : Record_layout.t) (fields : (string * Kava_types.shape) list) : slot list =
  (* Each field's shape by its name, the first written as assoc reads
     them: a table, not a scan of the fields at each field. *)
  let shapes = Hashtbl.create 16 in
  List.iter (fun (name, shape) -> if not (Hashtbl.mem shapes name) then Hashtbl.replace shapes name shape) fields;
  List.concat_map
    (fun name ->
      match Hashtbl.find_opt shapes name with
      | Some (Kava_types.Record inner) -> Long_lists.map (fun s -> { s with path = name :: s.path }) (record_slots records inner)
      | Some (Kava_types.Number | Kava_types.Whole _ | Kava_types.Boolean as shape) -> (
          match Value_kind.of_shape shape with
          | Some kind -> [ { path = [ name ]; kind } ]
          | None -> invalid_arg "Inline_layout: a scalar with no kind")
      | Some _ | None -> invalid_arg ("Inline_layout: the field " ^ name ^ " is no scalar and no value record"))
    (Record_layout.order records fields)

(* The slots' kinds, in order. *)
let kinds records fields = Long_lists.map (fun s -> s.kind) (record_slots records fields)

(* How many slots a record takes. *)
let width records fields = List.length (record_slots records fields)

(* An array's item of a value record, laid out inline (Value_records'
   inline arrays): its slots, 8 bytes each (an f64, an i64, or an i32 in
   its low 4 bytes), the stride padded to a power of two words so every
   array routine that moves items by a shift (new, reserve, slice) moves
   them: the shift of an index to its item's place. Pose's 7 slots take 64
   bytes, a shift of 6. *)
let item_shift records fields =
  let n = width records fields in
  let rec log2_up k shift = if k >= n then shift else log2_up (2 * k) (shift + 1) in
  3 + log2_up 1 0

(* Where field [key]'s slots start among its record's, and how many: a
   scalar's one, a nested value record's its width. *)
let field_range records fields key =
  let rec walk start = function
    | [] -> invalid_arg ("Inline_layout: no field " ^ key)
    | name :: rest ->
        let n = match List.assoc_opt name fields with Some (Kava_types.Record inner) -> width records inner | _ -> 1 in
        if name = key then (start, n) else walk (start + n) rest
  in
  walk 0 (Record_layout.order records fields)
