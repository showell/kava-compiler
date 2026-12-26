val record_site : Reader_state.t -> unit

val spread_met : Reader_state.t -> unit

val drop_pattern_spreads : Reader_state.t -> opener:Tokens.index -> sites_mark:Reader_facts.charged_site list -> unit

val name_met : Reader_state.t -> string -> unit


val bound_name : Reader_state.t -> string option
