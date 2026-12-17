(* wasm's inputs to the inliner (lowering_facts' Inlining): its limits,
   and its memory facts' answers.

   The limits. [bound], the small tier, 77 nodes: it takes in the nibble
   race's step (49) and f with step copied in (77). [largest_hot] 160
   nodes is V8's own limit for a wasm callee, --wasm-inlining-max-size=500
   wire bytes, at the 3.0-3.2 bytes a node measured by V8's
   --trace-wasm-inlining on rocco; [growth] 2, the budget's growth, is
   V8's --wasm-inlining-factor=3 (a graph may grow to 3x, so its copies
   may add 2x); [largest_plan] 1,600
   nodes is V8's --wasm-inlining-budget=5000 at the same ratio. The floor
   of the budget, [largest_hot], is ours (V8's is about 16 nodes).

   The memory facts, in a module that frees ([frees] Some): every Escapes
   site's owning function and every function with an owner (Owned_frees,
   [owner_functions]: its owners' releases at its scopes' ends have no
   place in a copy) own sites; Pass_reset's proved loops; `_start` keeps a
   top-level binding no function names as its own local; Scalar_sites'
   replaced bindings. Value records' flat forms and literals cost no node
   either way ([values]). *)

let limits : Inlining.limits = { bound = 77; largest_hot = 160; growth = 2; largest_plan = 1600 }

let memory ~(values : Value_records.t) ~(frees : (Escapes.t * Pass_reset.t * Scalar_sites.t) option) ~(owner_functions : string list) : Inlining.memory =
  let site_owners = match frees with Some (escapes, _, _) -> Long_lists.map (fun (s : Escapes.site) -> s.owner) (Escapes.sites escapes) | None -> [] in
  {
    flat_receivers = Value_records.is_flat_form values;
    flat_literals = Value_records.is_flat_literal values;
    owning_functions = List.rev_append site_owners owner_functions;
    proved_loops = (fun s -> match frees with Some (_, passes, _) -> Pass_reset.is_proved passes s | None -> false);
    start_locals = (fun binding -> match frees with Some (escapes, _, _) -> not (Escapes.is_named_by_a_function escapes binding) | None -> false);
    replaced_bindings = (fun binding -> match frees with Some (_, _, scalars) -> Scalar_sites.site_of_binding scalars binding <> None | None -> false);
  }

(* The inliner's decisions for a wasm module. *)
let decided facts program ~values ~frees ~owner_functions =
  Inlining.decided facts program ~limits ~memory:(memory ~values ~frees ~owner_functions)
