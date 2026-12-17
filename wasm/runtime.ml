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
let concat_routine = 1
let equal_routine = 2
let length_routine = 3
let number_joined_routine = 4
let print_routine = 5
let write_routine = 6
let compare_routine = 7
let concat3_routine = 8
let free_routine = 9
let floor_routine = 10
let lists_reset_routine = 11
let slice_routine = 12

(* The global holding the heap's next free address. *)
let heap_global = 0

(* Arrays.roc's routines, by offset from arrays_offset; then Objects.roc's,
   by offset from objects_offset. *)
let arrays_offset = strings_count
let new_array_routine = 0
let item_routine = 1
let store_routine = 2
let push_routine = 3
let value_item_routine = 4
let value_store_routine = 5
let value_push_routine = 6
let byte_item_routine = 7
let byte_store_routine = 8
let byte_push_routine = 9
let reserve_routine = 10
let join_routine = 11
let word_item_routine = 12
let word_store_routine = 13
let word_push_routine = 14
let objects_offset = arrays_offset + arrays_count
let new_object_routine = 0
let grow_routine = 1

(* Printing.roc's own routines, by offset from own_offset. *)
let write_all_routine = 0
let print_number_routine = 1
let write_number_routine = 2
let remainder_routine = 3
let number_text_routine = 4
let number_layout_routine = 5
let number_shortest_routine = 6
let rounded_product_routine = 7
let high_product_routine = 8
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
  (* high_product is called by a Map's hash (Maps_runtime), which a
     module with no printed number may still call. *)
  high_product_called : bool;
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
    high_product_called = called (own + high_product_routine);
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
    else if index = high_product_routine then flags.number_text_kept || flags.high_product_called
    else flags.number_text_kept

(* The block's routines, each as wanted chose it. *)
type t = { routines : Runtime_routine.chosen array; flags : flags; area_length : int }

(* The block for a module whose first routine is [first], whose area is at
   [area], with a heap or not, its growths freeing or not ([frees], which
   Arrays' and Objects' bodies read), free's body listing or poisoning
   ([free_body], Strings_runtime's; tier R holds Listing), calling [calls].
   Each routine is placed by its named offset. *)
let block ~first ~area ~heap ~frees ~free_body ~calls =
  let flags = decided_flags ~first ~heap ~calls in
  let own = first + own_offset in
  let printing =
    Printing_runtime.routines ~area ~write_all:(own + write_all_routine)
      ~number_text:(own + number_text_routine)
  in
  let table_kept = flags.number_text_kept in
  let strings =
    Strings_runtime.routines ~allocate:(first + allocate_routine) ~concat3:(first + concat3_routine)
      ~heap:heap_global ~table:(area + Memory_layout.free_lists_offset ~table_kept)
      ~write:(own + write_all_routine)
      ~number_text:(own + number_text_routine) ~space:(area + Memory_layout.space_offset)
      ~newline:(area + Memory_layout.newline_offset)
      ~scratch:(area + Memory_layout.scratch_offset ~table_kept)
      ~trap:(own + trap_routine)
      ~cut:(area + Memory_layout.cut_offset ~table_kept)
      ~area ~out_of_memory:(area + Memory_layout.out_of_memory_offset ~table_kept) ~free_body
  in
  let strings_routine offset =
    if offset = allocate_routine then Some strings.allocate
    else if offset = concat_routine then Some strings.concat
    else if offset = equal_routine then Some strings.equal
    else if offset = length_routine then Some strings.length
    else if offset = number_joined_routine then Some strings.number_joined
    else if offset = print_routine then Some strings.print
    else if offset = write_routine then Some strings.write
    else if offset = compare_routine then Some strings.compare
    else if offset = concat3_routine then Some strings.concat3
    else if offset = free_routine then Some strings.free
    else if offset = floor_routine then Some strings.floor
    else if offset = lists_reset_routine then Some strings.lists_reset
    else if offset = slice_routine then Some strings.slice
    else None
  in
  let arrays_first = first + arrays_offset in
  let free = if frees then Arrays_runtime.Freeing (first + free_routine) else Arrays_runtime.Kept in
  let allocate = first + allocate_routine in
  let arrays =
    Arrays_runtime.routines ~push:(arrays_first + push_routine) ~value_push:(arrays_first + value_push_routine)
      ~byte_push:(arrays_first + byte_push_routine) ~word_push:(arrays_first + word_push_routine) ~allocate ~free
  in
  let objects = Objects_runtime.routines ~allocate ~free in
  let arrays_routine index =
    if index = new_array_routine then arrays.new_array
    else if index = item_routine then arrays.item
    else if index = store_routine then arrays.store
    else if index = push_routine then arrays.push
    else if index = value_item_routine then arrays.value_item
    else if index = value_store_routine then arrays.value_store
    else if index = value_push_routine then arrays.value_push
    else if index = byte_item_routine then arrays.byte_item
    else if index = byte_store_routine then arrays.byte_store
    else if index = byte_push_routine then arrays.byte_push
    else if index = reserve_routine then arrays.reserve
    else if index = join_routine then arrays.join
    else if index = word_item_routine then arrays.word_item
    else if index = word_store_routine then arrays.word_store
    else arrays.word_push
  in
  let ported offset =
    if offset < strings_count then strings_routine offset
    else if offset < objects_offset then Some (arrays_routine (offset - arrays_offset))
    else if offset < own_offset then
      Some (if offset - objects_offset = new_object_routine then objects.new_object else objects.grow)
    else
      let index = offset - own_offset in
      if index = write_all_routine then Some printing.write_all
      else if index = print_number_routine then Some printing.number_print
      else if index = write_number_routine then Some printing.number_write
      else if index = remainder_routine then Some Remainder.routine
      else if index = number_text_routine then
        Some (Number_text.number_text ~shortest:(own + number_shortest_routine)
                ~layout:(own + number_layout_routine)
                ~exponent:(area + Memory_layout.exponent_offset)
                ~texts:(area + Memory_layout.texts_offset))
      else if index = number_layout_routine then
        Some (Number_text.layout ~digits_end:(area + Memory_layout.digits_end_offset))
      else if index = number_shortest_routine then
        Some (Number_shortest.shortest ~high_product:(own + high_product_routine)
                ~rounded_product:(own + rounded_product_routine)
                ~exponent:(area + Memory_layout.exponent_offset)
                ~table:(area + Memory_layout.table_offset))
      else if index = rounded_product_routine then
        Some (Number_shortest.rounded_product ~high_product:(own + high_product_routine))
      else if index = high_product_routine then Some Number_shortest.high_product
      else if index = print_boolean_routine then Some printing.boolean_print
      else if index = write_boolean_routine then Some printing.boolean_write
      else if index = trap_routine then Some printing.trap
      else None
  in
  let routines =
    Array.init count (fun offset ->
        match ported offset with
        | Some routine -> Runtime_routine.chosen ~wanted:(wanted ~heap flags offset) routine
        | None -> invalid_arg (Printf.sprintf "Runtime.block: no routine at offset %d" offset))
  in
  { routines; flags; area_length = Memory_layout.area_length ~heap ~table_kept:flags.number_text_kept }

(* Strings.roc's reads, the group a module gets last (after Arguments'
   routines), only where its codes call one, given the block's first. *)
let reads ~first = String_reads.routines ~allocate:(first + allocate_routine)

(* The area's bytes (Printing.runtime's area_bytes), with NumberText's table
   when [table_kept]. *)
let area_bytes ~heap ~table_kept =
  Memory_layout.area_bytes ~heap ~table_kept ~table:Number_text.table_bytes

(* Arguments.roc's routines, the group after the block, for what the
   program uses, given the block's first, the two WASI imports' function
   indexes, process.argv's global and Number's text's address. *)
let arguments ~first ~uses ~sizes_import ~values_import ~global ~number_text_at =
  let arrays_first = first + arrays_offset in
  Arguments_runtime.routines ~uses ~allocate:(first + allocate_routine)
    ~new_array:(arrays_first + new_array_routine) ~value_push:(arrays_first + value_push_routine)
    ~sizes_import ~values_import ~global ~trap:(first + own_offset + trap_routine) ~number_text_at
