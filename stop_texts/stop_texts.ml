(* kava's stops that are no trap of the census (the x86 X3 design's 1d, Q4
   and Q5, Steve 12-17: "kava's own messages"): one text each, naming no
   backend, which every backend prints. A leaf library (stop_texts/dune):
   each backend's runtime reads it, as do the checks that hold the stops,
   so no text has a second home. *)

(* An allocation the heap can't hold: a run past the heap's 4 GiB, or a
   heap the system wouldn't map. Ends with its line break. *)
let out_of_memory = "kava: out of memory: the heap can't grow past its 4 GiB\n"

(* Number(s) of text outside the scoped grammar both backends read (a
   sign and up to 15 digits, JavaScript's whitespace around). *)
let number_of_text = "kava: `Number` of text other than a sign and up to 15 digits is not compiled yet"

(* A string's slice whose cut falls between a surrogate pair's two halves:
   kava's strings hold whole code points (UTF-8), so no string can be made
   of half a pair; a rule, not a gap (the X3 design's Q4). *)
let slice_inside_pair =
  "kava: a string's `slice` inside a surrogate pair: kava's strings hold whole code points, so a cut can't fall between a pair's two halves"
