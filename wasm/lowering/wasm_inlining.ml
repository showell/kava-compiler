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

let decided facts program ~values ~frees ~owner_functions =
  Inlining.decided facts program ~limits ~memory:(memory ~values ~frees ~owner_functions)
