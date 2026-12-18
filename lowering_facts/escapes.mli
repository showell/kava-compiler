(* Where each value the program allocates may go (the wasm design's 3.7,
   F10, and the W8 plan's section 3): one outcome for each allocation
   site, the Roc's Local, Passed_down or an escape, with the escape's
   reasons. Facts only: nothing here frees a value (W8's L3 reads these; L5's
   Scalar_sites reads a literal's Local through site_at).

   One program-wide unification, Steensgaard style, flow- and
   context-insensitive (escapes.ml's header says why it is sound): one
   walk, then each function's sites read against its own boundary (its
   parameters' and return class's contents) and the globals'. kava's
   ownership facts are held against the walk as cross-checks (a `lent`
   name returned or stored, an owned name's handover met). It runs only
   on a program Lower_refusals let through.

   Value records (the backend's answers: wasm's Value_records): a literal
   kept as slots is no site and no heap value; an expression boxed where a
   place holds an object is a site of its own, form Boxed, a fresh block
   nothing else names, so its class joins nothing it was made from.

   Moved from wasm's lowering into lowering_facts (the x86 X3 design's
   step 9): what it asked of wasm's modules is now [backend_answers], a
   parameter each backend fills with its own answers. *)

(* The allocating nodes, the one allow-list (site_of in escapes.ml). *)
type form =
  | Array_literal  (* `[...]` *)
  | Object_literal  (* `{...}` *)
  | Text_joined  (* a string's `+`, a number joined to a string included *)
  | Text_appended  (* `s += x` or `o.k += x` on a string *)
  | Templated  (* a template with values in it; its joins between are its own *)
  | Sliced  (* `s.slice(a, b)` *)
  | Joined  (* `xs.join(sep)` *)
  | Grown  (* `xs.push(v)`: its growth makes the receiver's next block *)
  | Stringified  (* `String(n)`: a number's text *)
  | Remade  (* a string method's new text: trim, toUpperCase, toLowerCase, repeat, padEnd, replaceAll *)
  | Split  (* `s.split(sep)`: a new string[] (its pieces have no site) *)
  | Array_sliced  (* `xs.slice(a, b)`: a new array of xs's items, shared *)
  | Collection  (* `new Map()` or `new Set()`: its record; its entries and buckets hang off it *)
  | Boxed  (* a value record's slots made an object where a place holds one (the backend's boxed); its nested records' blocks hang off it *)
  | Collection_grown  (* `m.set(k, v)` or `s.add(x)`, in the frames' walk alone (of_frames): its growth makes the collection's next table *)

(* Why a site's value may outlive its function, or be reached from where
   `_start`'s values live: the Roc's one "escape", split (the plan's Q7). *)
type reason =
  | Returned  (* returned from its function *)
  | Into_global  (* held, through fields, by a top-level binding a function reads, or by process.argv *)
  | Into_page_array  (* the frames' walk alone: grows an array the page passed an export outside the keep set *)
  | Into_heap  (* held, through fields, by one of its function's parameters; a growth of one *)
  | Unknown_call  (* an argument to a call off the allow-list: none reaches it today, its other side *)

type outcome = Local | Passed_down | Escapes of reason list  (* the reasons in the order above, each once, never none *)

type site = {
  form : form;
  owner : string;  (* the function's name, or `_start` for top-level code *)
  position : Lexer.source_position option;  (* None only for an object literal: the tree gives it none *)
  near : Lexer.source_position option;  (* an object literal's nearest enclosing place, for the dump *)
  keys : string list;  (* an object literal's keys, for the dump *)
  outcome : outcome;
}

(* What a backend answers of its own layouts: a literal's record kind and
   whether a value record is boxed or a literal kept flat (wasm's
   Value_records; x86 keeps no value records: None, false, false), and
   whether a string method's answer is a fresh string, a block of its own,
   never its receiver or a part of it (the methods the backend compiles:
   wasm's String_methods). BACKENDS' OBLIGATION: a method answered true
   here makes a new block every call, so a site's release frees only what
   the method made. *)
type backend_answers = {
  record_kind : Ast.expression -> Value_kind.t option;
  boxed : Ast.expression -> bool;
  flat_literal : Ast.expression -> bool;
  fresh_string_method : string -> bool;
}

type t

(* The one entry: every site's outcome and every function's summary. A
   derived fact that contradicts kava's proof is kava's fault
   (Invalid_argument). *)
val of_program : Kava_program.read -> Program_facts.t -> answers:backend_answers -> t

(* A page's frames alone (escapes.ml's `context` says why): the
   functions [reached] (those the exports reach, and theirs) walked,
   `_start`'s statements and the functions only it reaches not, so a
   function `_start` also calls is read as the frames call it. Its sites
   are the reached functions' only; Lower_exports.page_checked's input. *)
val of_frames : Kava_program.read -> Program_facts.t -> answers:backend_answers -> reached:string list -> t

(* The site at [e], the node itself (an object literal) or its form and
   place (every other); None for a node that allocates nothing. *)
val site_at : t -> Ast.expression -> site option

(* Every site, in each function's written order, `_start`'s last. *)
val sites : t -> site list

(* The frames' walk's item stores (`a[i] = v`, Receiver_writes'
   At_the_length) whose receiver it can't show a frame made: each one's
   append, at the length, traps while a frame runs, never in `_start`
   (Lower's frame flag and item_stored). Empty for the whole program's walk. *)
val trapped_appends : t -> Ast.expression list

(* [e]'s site's class's number: two sites of one class have the same
   holders, so a client asking holders of many sites (Pass_reset) asks once
   a class. None for a node that is no site. *)
val site_class : t -> Ast.expression -> int option

(* [e]'s site's number, its place in [sites], for a table beside them
   (Liveness keeps one). *)
val site_index : t -> Ast.expression -> int option

(* Whether the function [name] keeps its parameter [number] (from 0). *)
val kept : t -> string -> int -> bool

(* Whether a top-level function reads or writes the top-level binding
   [binding], of any kind; one no function names is `_start`'s own. *)
val is_named_by_a_function : t -> Binding.t -> bool

(* The top-level functions [name] calls (`_start` for top-level code). *)
val callees : t -> string -> string list

(* What may hold a value: a binding, or a for-of's hidden iterable (by the
   for-of's place), which the loop holds whatever its name holds later. *)
type holder = Named of Binding.t | Iterated of Lexer.source_position

(* Every holder that may reach [e]'s site's value: a binding of its class
   or of any class whose fields hold it (its containers, theirs and on
   up), and a for-of iterating one of those; none for a node that is no
   site. Its clients are exactly two, and no one else may ask it:
   - Liveness.freeable_after, for one statement: may the site's previous
     value go at its end (with the holders live after it);
   - Pass_reset.proved_loops, for a whole pass: may every value the pass
     made go at its jump back (no holder outlives the pass). *)
val holders : t -> Ast.expression -> holder list

(* The review aid, not held: one line a site, `owner form place -> outcome`. *)
val dump : t -> string

(* Whether a value of a kind is on the heap: the one home of the answer. *)
val is_heap : Value_kind.t option -> bool

val reason_text : reason -> string
val form_text : form -> string
