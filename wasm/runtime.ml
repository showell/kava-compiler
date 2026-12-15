(* The runtime block (the wasm design's 3.2 and tier R): the routines every
   compiled kava module gets after its codes, at the places
   roc-js-interpreter's wasm/roc fixes (Printing.roc's runtime), so each
   routine's bytes are the Roc's and runtime.txt holds them. One entry,
   [block]; the one home of each routine's offset and of which routines a
   module gets.

   The block, from [first]: Strings.roc's thirteen (0 to 12), Arrays.roc's
   fifteen (13 to 27), Objects.roc's two (28, 29), then Printing.roc's own
   twelve (30 to 41). **A module carries only what its codes can call**: a
   routine no path reaches is a stub (Runtime_routine.stub), its type kept,
   so the places stay fixed. The heap's routines come with a heap; write_all
   always; the remainder and the booleans' two with their calls; the trap
   with its call or a slice's; NumberText's and the numbers' printing with a
   number printed, a string's `+` of one, or a trap. *)

(* The groups' sizes. *)
let strings_count = 13
let arrays_count = 15
let objects_count = 2
let own_count = 12

(* Where Printing's own routines start, counted from the strings' first. *)
let own_offset = strings_count + arrays_count + objects_count

let count = own_offset + own_count

(* Strings.roc's routines, by offset from the block's first. *)
let allocate_routine = 0
let number_joined_routine = 4
let slice_routine = 12

(* Printing.roc's own routines, by offset from own_offset. *)
let write_all_routine = 0
let print_number_routine = 1
let write_number_routine = 2
let remainder_routine = 3
let number_text_routine = 4
let print_boolean_routine = 9
let write_boolean_routine = 10
let trap_routine = 11

(* Each routine's name, in the block's order, for the name section. *)
let routine_names = [|
  "allocate"; "string_concat"; "string_equal"; "string_length"; "string_number_joined";
  "string_print"; "string_write"; "string_compare"; "string_concat3"; "free"; "floor";
  "lists_reset"; "string_slice";
  "array_new"; "array_item"; "array_store"; "array_push"; "array_value_item";
  "array_value_store"; "array_value_push"; "array_byte_item"; "array_byte_store";
  "array_byte_push"; "array_reserve"; "array_join"; "array_word_item"; "array_word_store";
  "array_word_push";
  "object_new"; "object_grow";
  "write_all"; "number_print"; "number_write"; "remainder"; "number_text"; "number_layout";
  "number_shortest"; "rounded_product"; "high_product"; "boolean_print"; "boolean_write";
  "trap";
|]

(* What a module's calls decide (Printing.runtime's flags), each a name for
   one thing. *)
type flags = {
  remainder_called : bool;
  (* boolean_print or boolean_write is called. *)
  booleans_printed : bool;
  (* The trap routine is called, or a slice, which stops by it. *)
  trap_reached : bool;
  (* NumberText's routines, the numbers' printing and the table in the
     area are kept: a number is printed or joined to a string, or a trap is
     reached (it prints its value). *)
  number_text_kept : bool;
}

let decided_flags ~first ~heap ~calls =
  let own = first + own_offset in
  let called index = List.mem index calls in
  let number_printed =
    called (own + print_number_routine) || called (own + write_number_routine)
    || (heap && called (first + number_joined_routine))
  in
  let sliced = heap && called (first + slice_routine) in
  let trap_reached = called (own + trap_routine) || sliced in
  {
    remainder_called = called (own + remainder_routine);
    booleans_printed = called (own + print_boolean_routine) || called (own + write_boolean_routine);
    trap_reached;
    number_text_kept = number_printed || trap_reached;
  }

(* Whether the routine at [offset] gets its body (else a stub). *)
let wanted ~heap flags offset =
  if offset < own_offset then heap
  else
    let index = offset - own_offset in
    if index = write_all_routine then true
    else if index = trap_routine then flags.trap_reached
    else if index = remainder_routine then flags.remainder_called
    else if index = print_boolean_routine || index = write_boolean_routine then flags.booleans_printed
    else flags.number_text_kept

(* A routine of the block, as wanted decided it. *)
type entry =
  | Body of Runtime_routine.t
  | Stub of Runtime_routine.t
  (* A body or a stub whose group is not ported yet (Strings W2b,
     NumberText W2c, Arrays and Objects W2d). *)
  | Body_not_ported
  | Stub_not_ported

type t = { routines : entry array; flags : flags; area_length : int }

(* The block for a module whose first routine is [first], whose area is at
   [area], with a heap or not, its growths freeing or not ([frees], which
   Arrays' and Objects' bodies read once they are ported), calling
   [calls]. Each ported routine is placed by its named offset. *)
let block ~first ~area ~heap ~frees ~calls =
  ignore frees;
  let flags = decided_flags ~first ~heap ~calls in
  let own = first + own_offset in
  let printing =
    Printing_runtime.routines ~area ~write_all:(own + write_all_routine)
      ~number_text:(own + number_text_routine)
  in
  let ported offset =
    if offset < own_offset then None
    else
      let index = offset - own_offset in
      if index = write_all_routine then Some printing.write_all
      else if index = print_number_routine then Some printing.number_print
      else if index = write_number_routine then Some printing.number_write
      else if index = remainder_routine then Some Remainder.routine
      else if index = print_boolean_routine then Some printing.boolean_print
      else if index = write_boolean_routine then Some printing.boolean_write
      else if index = trap_routine then Some printing.trap
      else None
  in
  let routines =
    Array.init count (fun offset ->
        match ported offset, wanted ~heap flags offset with
        | Some routine, true -> Body routine
        | Some routine, false -> Stub (Runtime_routine.stub routine)
        | None, true -> Body_not_ported
        | None, false -> Stub_not_ported)
  in
  { routines; flags; area_length = Memory_layout.area_length ~heap ~table_kept:flags.number_text_kept }
