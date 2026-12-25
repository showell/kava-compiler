type building = {
  strip_cuts : Reader_facts.cut list;
  uses : Reader_facts.use list;
  constants : Tokens.index list;
  ghost_names : string list;
  ghost_fields : string list;
  loops : Reader_facts.stretch list;
  bodies : Reader_facts.stretch list;
  loop_bodies : Reader_facts.loop_body list;
  sites : Reader_facts.charged_site list;
  cost_claims : Reader_facts.costed list;
  loop_claim_words : Tokens.index list;
  sized_functions : string list;
  declared_functions : Reader_facts.declared_function list;
  bodies_typed : Reader_facts.typed_body list;
  owned_declared : Reader_facts.owned_declaration list;
  parameter_holds : Reader_facts.parameter_holds list;
  argument_holds : Reader_facts.argument_hold list;
  owned_results : int list;
  drafted : Reader_facts.draft list;
  contracted_functions : Reader_facts.contracted list;
  typed_names : Reader_facts.typed_name list;
  signatures : Reader_facts.signature list;
  typed_parameters : Reader_facts.typed_parameter list;
  typed_fields : Reader_facts.typed_field list;
  tree_cuts : Reader_facts.tree_cut list;
  expect_keywords : Tokens.index list;
}

let nothing_built =
  {
    strip_cuts = []; uses = []; constants = []; ghost_names = [];
    ghost_fields = []; loops = []; bodies = []; loop_bodies = []; sites = []; cost_claims = []; loop_claim_words = [];
    sized_functions = []; declared_functions = []; bodies_typed = []; owned_declared = []; parameter_holds = [];
    argument_holds = []; owned_results = []; drafted = []; contracted_functions = []; typed_names = []; signatures = []; typed_parameters = [];
    typed_fields = []; tree_cuts = []; expect_keywords = [];
  }

type t = {
  file : string;
  text : string;
  tokens : Tokens.t;
  aliases : Type_aliases.t;
  mutable at : Tokens.index;
  mutable code : Reader_facts.code;
  mutable function_depth : int;
  mutable is_cut_from_tree : bool;
  mutable building : building;
}

exception Refused of Refusal.t

let create ~file ~text tokens aliases =
  { file; text; tokens; aliases; at = Tokens.first; code = Ordinary; function_depth = 0; is_cut_from_tree = false; building = nothing_built }

let file st = st.file
let text st = st.text
let tokens st = st.tokens
let aliases st = st.aliases

let at st = st.at
let set_place st index = st.at <- index
let token_at st index = Tokens.get st.tokens index
let token st = token_at st st.at
let next_token st = token_at st (Tokens.next st.at)
let previous_token st = token_at st (Tokens.previous st.at)

let advance st = match (token st).kind with Lexer.End -> () | _ -> st.at <- Tokens.next st.at

let is_punct st text : bool = match (token st).kind with Lexer.Punct p -> String.equal p text | _ -> false
let is_word st word : bool = match (token st).kind with Lexer.Name name -> String.equal name word | _ -> false

let is_closer (kind : Lexer.token_kind) : bool =
  match kind with Punct (")" | "]" | "}") | End | Template_middle _ | Template_tail _ -> true | _ -> false

let is_next_on_line st : bool =
  let next = next_token st in
  next.before = Lexer.Same_line && match next.kind with Lexer.End -> false | _ -> true

let refuse_at st index why = raise (Refused { Refusal.rule = Reader; why; position = (token_at st index).position })
let refuse st why = refuse_at st st.at why

let shaped st written =
  match Type_aliases.shape st.aliases written with
  | Ok shape -> shape
  | Error (misnamed : Written_shapes.misnamed) -> raise (Refused { Refusal.rule = Reader; why = misnamed.why; position = misnamed.position })

let one_line st (stretch : Reader_facts.stretch) = Tokens.one_line st.tokens st.text ~first:stretch.first ~past:stretch.past

let spelling st index =
  match (token_at st index).kind with
  | Lexer.End -> "the end of the program"
  | _ -> "`" ^ one_line st { first = index; past = Tokens.next index } ^ "`"

let expect_punct st text =
  if is_punct st text then advance st else refuse st ("expected `" ^ text ^ "`, found " ^ spelling st st.at)

let code st = st.code

let with_code st code read =
  let before = st.code in
  st.code <- code;
  Fun.protect ~finally:(fun () -> st.code <- before) read

let cut_from_tree st read =
  let before = st.is_cut_from_tree in
  st.is_cut_from_tree <- true;
  Fun.protect ~finally:(fun () -> st.is_cut_from_tree <- before) read

let is_out_of_tree st : bool = st.is_cut_from_tree || st.code <> Ordinary

let building st = st.building
let record st change = st.building <- change st.building

let added_since current ~mark =
  let rec newer added = function
    | rest when rest == mark -> added
    | item :: rest -> newer (item :: added) rest
    | [] -> invalid_arg "Reader_state.added_since: the mark is no earlier value of the list"
  in
  newer [] current

let add_cuts st cuts =
  match st.code with
  | Ordinary -> record st (fun b -> { b with strip_cuts = List.fold_left (fun newest_first cut -> Reader_facts.Cut_for_both cut :: newest_first) b.strip_cuts cuts })
  | Ghostly | Clausal -> ()

let delete_stretch st (stretch : Reader_facts.stretch) =
  let bytes = { Edits.start = Tokens.start_offset st.tokens stretch.first; stop = Tokens.end_offset st.tokens (Tokens.previous stretch.past) } in
  add_cuts st [ Edits.deletion st.text bytes Edits.Spaces_before ]

let delete_type st (stretch : Reader_facts.stretch) =
  let bytes = { Edits.start = Tokens.start_offset st.tokens stretch.first; stop = Tokens.end_offset st.tokens (Tokens.previous stretch.past) } in
  match st.code with
  | Ordinary -> record st (fun b -> { b with strip_cuts = Reader_facts.Cut_for_vm (Edits.deletion st.text bytes Edits.Spaces_before) :: b.strip_cuts })
  | Ghostly | Clausal -> ()

let delete_ghost st keyword =
  let start = Tokens.start_offset st.tokens keyword in
  add_cuts st [ Edits.deletion st.text { start; stop = Tokens.end_offset st.tokens (Tokens.previous st.at) } Edits.Spaces_after ]

let add_use st ~index ~name ~role =
  let met = { Reader_facts.name; index; role; code = st.code } in
  record st (fun b -> { b with uses = met :: b.uses })

let add_loop_body st ~(code : Reader_facts.code) body =
  match code with Ordinary -> record st (fun b -> { b with loop_bodies = body :: b.loop_bodies }) | Ghostly | Clausal -> ()

let open_frame st = st.function_depth <- st.function_depth + 1

let is_in_function st : bool = st.function_depth > 0

let close_frame st =
  if st.function_depth = 0 then invalid_arg "Reader_state.close_frame: no function is being read";
  st.function_depth <- st.function_depth - 1

let speculating st read =
  let at = st.at and code = st.code and function_depth = st.function_depth and is_cut_from_tree = st.is_cut_from_tree and building = st.building in
  let outcome = match read () with value -> Ok value | exception Refused refusal -> Error refusal in
  st.at <- at;
  st.code <- code;
  st.function_depth <- function_depth;
  st.is_cut_from_tree <- is_cut_from_tree;
  st.building <- building;
  outcome

let facts st : Reader_facts.t =
  let b = st.building in
  {
    file = st.file; tokens = st.tokens; text = st.text; aliases = st.aliases; strip_cuts = List.rev b.strip_cuts;
    uses = List.rev b.uses; constants = List.rev b.constants; ghost_names = List.rev b.ghost_names;
    ghost_fields = List.rev b.ghost_fields; loops = List.rev b.loops; bodies = List.rev b.bodies; loop_bodies = List.rev b.loop_bodies;
    sites = List.rev b.sites; cost_claims = List.rev b.cost_claims; loop_claim_words = List.rev b.loop_claim_words;
    sized_functions = List.rev b.sized_functions; declared_functions = List.rev b.declared_functions;
    bodies_typed = List.rev b.bodies_typed; owned_declared = List.rev b.owned_declared;
    parameter_holds = List.rev b.parameter_holds; argument_holds = List.rev b.argument_holds;
    owned_results = List.rev b.owned_results; drafted = List.rev b.drafted;
    contracted_functions = List.rev b.contracted_functions; typed_names = List.rev b.typed_names; signatures = List.rev b.signatures;
    typed_parameters = List.rev b.typed_parameters; typed_fields = List.rev b.typed_fields; tree_cuts = List.rev b.tree_cuts;
  }

let read_whole st read = match read () with () -> Ok (facts st) | exception Refused refusal -> Error refusal
