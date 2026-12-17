(* What the program owns, for the backend's frees (the owned-frees design,
   scratch city-memory/design.md): the owners kava's ownership rules hold
   (an `own let` or `own const` local, an `own` parameter:
   Ownership_facts.found.held, Owned and Owned_const), each owner's
   handovers (found.handovers), and the allocation sites whose value an
   owner may hold. One entry, of_program; facts only.

   Slice 1: nothing is freed here yet. An owner will release its value deep
   at its last owner (slice 2), so a site whose value an owner may hold must
   not also be released by Escapes' frees (O1's slots at a return, O2's
   statement ends): Lower leaves such a site out when it is a block an
   owner's release frees, a record, an array, a Map or a Set, or a boxed
   value record. Which sites those are is read off the program's own words
   (of_program's new_value, by A1's transfers), never off Escapes' classes.
   A string is a value shared freely (LANGUAGE.md 2.10), counted
   (String_counts): an owner's release drops its strings, one holder each,
   and frees none another holds, so its sites keep Escapes' frees. A value lent to a callee stays
   Escapes'. *)

module B = Program_facts.Binding_table

type owner = { binding : Binding.t; name : string; mode : Ownership_facts.held_mode; function_name : string }

type t = {
  owners : owner list;  (* in found.held's order *)
  handovers : Ownership_facts.handover list;  (* the owners' handovers, in found's order *)
  held_sites : (int, unit) Hashtbl.t;  (* each block site an owner may hold, by its number *)
  owner_bindings : unit B.t;  (* each owner's binding *)
  held_bindings : unit B.t;  (* each owner's and each `inout` parameter's: what a store may drop a part of *)
  moved : (int * int, unit) Hashtbl.t;  (* each handover but a capture, by (binding, its name's offset): where the name's value moves out *)
}

let none = { owners = []; handovers = []; held_sites = Hashtbl.create 1; owner_bindings = B.create 1; held_bindings = B.create 1; moved = Hashtbl.create 1 }

(* Whether a site's form is a block an owner's release frees (the design's
   section 4, as the review's finding 5 narrows it): every form but a
   string's, and a push's growth, which is no value of its own. *)
let is_owned_block (form : Escapes.form) : bool =
  match form with
  | Array_literal | Object_literal | Split | Array_sliced | Collection | Boxed -> true
  | Text_joined | Text_appended | Templated | Sliced | Joined | Stringified | Remade | Grown | Collection_grown -> false

(* Whether a place a store or a changing method reaches may be in a held
   value: any root Ownership_freeze.roots gives it (`H`, `H.f`, `H[i].f`,
   `H.get(k)`, `(c ? H : K).f` all reach `H`). *)
let is_in_held held_bindings (e : Ast.expression) : bool = List.exists (fun b -> B.mem held_bindings b) (Ownership_freeze.roots e)

(* The methods that put their arguments into their receiver (A1's T3): an
   array's push, unshift, splice and fill, a Map's set, a Set's add. *)
let is_storing_method key : bool =
  match key with "push" | "unshift" | "splice" | "fill" | "set" | "add" -> true | _ -> false

let of_program (read : Kava_program.read) (facts : Program_facts.t) (escapes : Escapes.t) : t =
  let found = read.typed.ruled.owned.found in
  let function_names = Hashtbl.create 16 in
  List.iter
    (fun (f : Program_facts.top_function) -> Hashtbl.replace function_names f.definition.number f.definition.name)
    facts.function_order;
  let is_owner_mode (mode : Ownership_facts.held_mode) : bool =
    match mode with Owned | Owned_const -> true | In_out | Lent -> false
  in
  let owners =
    List.filter_map
      (fun (h : Ownership_facts.held) ->
        if not (is_owner_mode h.mode) then None
        else
          let function_name =
            match h.owner with
            | None -> "_start"
            | Some number -> Option.value ~default:"a nested function" (Hashtbl.find_opt function_names number)
          in
          Some { binding = h.binding; name = h.name; mode = h.mode; function_name })
      found.held
  in
  let owner_bindings = B.create 16 and held_bindings = B.create 16 in
  List.iter (fun o -> B.replace owner_bindings o.binding ()) owners;
  List.iter (fun (h : Ownership_facts.held) -> match h.mode with Owned | Owned_const | In_out -> B.replace held_bindings h.binding () | Lent -> ()) found.held;
  let held_sites = Hashtbl.create 16 in
  (* A1 (LANGUAGE.md 2.10): what goes into something held is new, so the
     sites an owner may hold are exactly those written at a transfer (T1 to
     T5) or inside a new value written there: a literal's items and
     fields, a conditional's arms. A held name handed over brings a value
     made at an earlier transfer; a call's `): own` result, its callee's
     own transfer. So the sites are found by the program's words, never by
     Escapes' classes (which join every value one helper is lent). *)
  let rec new_value (e : Ast.expression) =
    (match Escapes.site_index escapes e, Escapes.site_at escapes e with
     | Some n, Some s when is_owned_block s.form -> Hashtbl.replace held_sites n ()
     | _ -> ());
    match e with
    | Array_lit (items, _) -> List.iter (function Ast.Single x -> new_value x | Spread _ -> ()) items
    | Object_lit parts -> List.iter (function Ast.Field { value; _ } -> new_value value | Object_spread _ -> ()) parts
    | Conditional (_, yes, no) | Logical (_, yes, no) -> new_value yes; new_value no
    | _ -> ()
  in
  let visit (node : Tree_nodes.node) =
    match node with
    | A_statement (Declare (_, declarators)) ->
        List.iter
          (fun (d : Ast.declarator) ->
            match d.pattern, d.init with
            | Leaf (To_name (_, Local { binding; _ }, _)), Some init when B.mem owner_bindings binding -> new_value init
            | _ -> ())
          declarators
    | An_expression (Assign { target = To_name (_, Local { binding; _ }, _); value; _ }) when B.mem owner_bindings binding -> new_value value
    | An_expression (Assign { target = To_member (receiver, _) | To_index { receiver; _ }; value; _ })
      when is_in_held held_bindings receiver -> new_value value
    | An_expression (Call { callee = Member { receiver; key; _ }; arguments; _ })
      when is_storing_method key && is_in_held held_bindings receiver ->
        List.iter (function Ast.Single x -> new_value x | Spread _ -> ()) arguments
    | An_expression (Call { callee = Name (_, Local { binding; _ }, _); arguments; _ }) when Program_facts.Binding_table.mem facts.functions binding ->
        let _, (f : Program_facts.top_function) = Program_facts.Binding_table.find facts.functions binding in
        List.iteri
          (fun i argument -> match argument with Ast.Single x when B.mem owner_bindings (Binding.nth f.definition.base i) -> new_value x | _ -> ())
          arguments
    | _ -> ()
  in
  Tree_nodes.iter visit read.compilers_tree.statements;
  (* T4: each return of a function written `): own T`. *)
  let ownership = Ownership_facts.facts read.typed.ruled.owned.reader in
  List.iter
    (fun (f : Program_facts.top_function) ->
      if (Ownership_facts.result_at ownership f.definition.position).is_owned then
        Tree_nodes.iter (function A_statement (Return value) -> new_value value | _ -> ()) f.definition.statements)
    facts.function_order;
  let handovers = List.filter (fun (h : Ownership_facts.handover) -> B.mem owner_bindings h.binding) found.handovers in
  let moved = Hashtbl.create 16 in
  List.iter
    (fun (h : Ownership_facts.handover) ->
      match h.into with
      | Captured -> ()
      | Returned | Thrown | Bound _ | Unpacked | Stored | Own_argument _ | Printed -> Hashtbl.replace moved (Binding.to_int h.binding, h.at.offset) ())
    handovers;
  { owners; handovers; held_sites; owner_bindings; held_bindings; moved }


let is_owner_held t n : bool = Hashtbl.mem t.held_sites n

let is_owner t binding : bool = B.mem t.owner_bindings binding

(* Whether [binding] is held so a store into it drops a part it owns: an
   owner, or an `inout` parameter (its caller's owner lends it for change). *)
let is_held t binding : bool = B.mem t.held_bindings binding

(* Whether a store into [receiver] drops a part an owner owns: every root
   it may reach (Ownership_freeze.roots, at least one) is held. A place that
   may be a plain value's keeps what it drops: a leak, never a free of
   what another holds. *)
let is_held_place t (receiver : Ast.expression) : bool =
  match Ownership_freeze.roots receiver with [] -> false | roots -> List.for_all (is_held t) roots

(* Whether the name read at [offset] is an owner's handover: its value
   moves out there, so the owner no longer frees it (Lower zeroes it). *)
let is_moved t binding offset : bool = Hashtbl.mem t.moved (Binding.to_int binding, offset)

(* The functions with an owner (Inlining copies none of them: a copy has no
   scope end of its own). *)
let owner_functions t = List.sort_uniq compare (Long_lists.map (fun o -> o.function_name) t.owners)

let mode_text (mode : Ownership_facts.held_mode) =
  match mode with Owned -> "own" | Owned_const -> "own const" | In_out -> "inout" | Lent -> "lent"

let into_text (into : Ownership_facts.into) =
  match into with
  | Returned -> "returned"
  | Thrown -> "thrown"
  | Bound _ -> "bound"
  | Unpacked -> "unpacked"
  | Stored -> "stored"
  | Own_argument _ -> "an own argument"
  | Printed -> "printed"
  | Captured -> "captured"

(* The review aid beside Escapes.dump: each owner, each handover, and each
   site left out of Escapes' frees because an owner may hold it. *)
let dump t (escapes : Escapes.t) =
  let b = Buffer.create 1024 in
  List.iter (fun o -> Buffer.add_string b (Printf.sprintf "owner %s %s %s\n" o.function_name (mode_text o.mode) o.name)) t.owners;
  List.iter
    (fun (h : Ownership_facts.handover) ->
      Buffer.add_string b (Printf.sprintf "handover %s %d:%d -> %s\n" h.name h.at.line h.at.column (into_text h.into)))
    t.handovers;
  List.iteri
    (fun n (s : Escapes.site) ->
      if is_owner_held t n then Buffer.add_string b (Printf.sprintf "owner-held %s %s\n" s.owner (Escapes.form_text s.form)))
    (Escapes.sites escapes);
  Buffer.contents b
