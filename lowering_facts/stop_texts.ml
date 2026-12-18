(* kava's stops that are no trap of the census (the x86 X3 design's 1d and
   Q5, Steve 12-17: "kava's own messages"): one text each, naming no
   backend, which every backend prints. A backend's runtime takes the text
   from here (x86's Runtime.routines ~out_of_memory_text), never writes its
   own. wasm's runtime still holds its own out-of-memory words (wasm32's
   memory), until its data takes this text as a parameter (queued). *)

(* An allocation the heap can't hold: a run past the heap's 4 GiB cap, or a
   heap the system wouldn't map. Ends with its line break. *)
let out_of_memory = "kava: out of memory: the heap can't grow past its 4 GiB\n"
