(* The reader's working state. Roc oracle: KavaState, its working half. *)

type returned = Valued | Bare
type ending = Written_semicolon of { end_offset : int } | Inserted_semicolon of { end_offset : int }
type return_site = { keyword : Tokens.index; returned : returned; ending : ending; next_token : Tokens.index }

type building = {
  strip_cuts : Edits.span list;
  checked_edits : Edits.edit list;
  body_wraps : Reader_facts.body_wrap list;
  uses : Reader_facts.use list;
  results_named : Reader_facts.use list;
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
  edge_guards : Reader_facts.edge_guarded list;
  owned_declared : Reader_facts.owned_declaration list;
  parameter_holds : Reader_facts.parameter_holds list;
  argument_holds : Reader_facts.argument_hold list;
  drafted : Reader_facts.draft list;
  contracted_functions : Reader_facts.contracted list;
  typed_names : Reader_facts.typed_name list;
  signatures : Reader_facts.signature list;
  typed_parameters : Reader_facts.typed_parameter list;
  typed_fields : Reader_facts.typed_field list;
  tree_cuts : Reader_facts.tree_cut list;
  expects : Reader_facts.expected list;
}

let nothing_built =
  {
    strip_cuts = []; checked_edits = []; body_wraps = []; uses = []; results_named = []; constants = []; ghost_names = [];
    ghost_fields = []; loops = []; bodies = []; loop_bodies = []; sites = []; cost_claims = []; loop_claim_words = [];
    sized_functions = []; declared_functions = []; bodies_typed = []; edge_guards = []; owned_declared = []; parameter_holds = [];
    argument_holds = []; drafted = []; contracted_functions = []; typed_names = []; signatures = []; typed_parameters = [];
    typed_fields = []; tree_cuts = []; expects = [];
  }

(* [frames] holds the functions being read, innermost first, each one's
   returns newest first. *)
type t = {
  file : string;
  text : string;
  tokens : Tokens.t;
  aliases : Type_aliases.t;
  mutable at : Tokens.index;
  mutable code : Reader_facts.code;
  mutable frames : return_site list list;
  mutable olds_count : int;
  mutable building : building;
}

(* Raised by [refuse] and [refuse_at] alone; caught by [speculating] and
   [read_whole] alone. *)
exception Refused of Refusal.t

let create ~file ~text tokens aliases =
  { file; text; tokens; aliases; at = Tokens.first; code = Ordinary; frames = []; olds_count = 0; building = nothing_built }

let file st = st.file
let text st = st.text
let tokens st = st.tokens
let aliases st = st.aliases

(* ---- the place ---- *)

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

(* ---- refusals ---- *)

let refuse_at st index why = raise (Refused { Refusal.rule = Reader; why; position = (token_at st index).position })
let refuse st why = refuse_at st st.at why

(* ---- text ---- *)

let one_line st (stretch : Reader_facts.stretch) =
  let out = Buffer.create 32 in
  let rec each index =
    if index < stretch.past then begin
      let start = Tokens.start_offset st.tokens index in
      if index > stretch.first && start > Tokens.end_offset st.tokens (Tokens.previous index) then Buffer.add_char out ' ';
      Buffer.add_substring out st.text start (Tokens.end_offset st.tokens index - start);
      each (Tokens.next index)
    end
  in
  each stretch.first;
  Buffer.contents out

let spelling st index =
  match (token_at st index).kind with
  | Lexer.End -> "the end of the program"
  | _ -> "`" ^ one_line st { first = index; past = Tokens.next index } ^ "`"

let expect_punct st text =
  if is_punct st text then advance st else refuse st ("expected `" ^ text ^ "`, found " ^ spelling st st.at)

(* ---- the code ---- *)

let code st = st.code

let with_code st code read =
  let before = st.code in
  st.code <- code;
  Fun.protect ~finally:(fun () -> st.code <- before) read

(* ---- recording ---- *)

let building st = st.building
let record st change = st.building <- change st.building

let added_since current ~mark =
  let rec newer added = function
    | rest when rest == mark -> added
    | item :: rest -> newer (item :: added) rest
    | [] -> invalid_arg "Reader_state.added_since: the mark is no earlier value of the list"
  in
  newer [] current

let add_edits st ~strip_cuts ~checked_edits =
  let pushed items onto = List.fold_left (fun newest_first item -> item :: newest_first) onto items in
  match st.code with
  | Ordinary ->
    record st (fun b -> { b with strip_cuts = pushed strip_cuts b.strip_cuts; checked_edits = pushed checked_edits b.checked_edits })
  | Ghostly -> record st (fun b -> { b with checked_edits = pushed checked_edits b.checked_edits })
  | Clausal -> ()

let delete_in_both st (stretch : Reader_facts.stretch) =
  let bytes = { Edits.start = Tokens.start_offset st.tokens stretch.first; stop = Tokens.end_offset st.tokens (Tokens.previous stretch.past) } in
  let cut = Edits.deletion st.text bytes Edits.Spaces_before in
  add_edits st ~strip_cuts:[ cut ] ~checked_edits:[ Edits.cut cut ]

let delete_ghost st keyword =
  let start = Tokens.start_offset st.tokens keyword in
  let whole = Edits.deletion st.text { start; stop = Tokens.end_offset st.tokens (Tokens.previous st.at) } Edits.Spaces_after in
  let word = Edits.deletion st.text { start; stop = Tokens.end_offset st.tokens keyword } Edits.Spaces_after in
  add_edits st ~strip_cuts:[ whole ] ~checked_edits:[ Edits.cut word ]

let add_use st ~index ~name ~role =
  let met = { Reader_facts.name; index; role; code = st.code } in
  if String.equal name "result" then record st (fun b -> { b with uses = met :: b.uses; results_named = met :: b.results_named })
  else record st (fun b -> { b with uses = met :: b.uses })

let add_loop_body st ~(code : Reader_facts.code) body =
  match code with Ordinary -> record st (fun b -> { b with loop_bodies = body :: b.loop_bodies }) | Ghostly | Clausal -> ()

(* ---- functions being read ---- *)

let open_frame st = st.frames <- [] :: st.frames

let add_return st site =
  match st.frames with
  | innermost :: outer -> st.frames <- (site :: innermost) :: outer
  | [] -> invalid_arg "Reader_state.add_return: no function is being read"

let is_in_function st : bool = st.frames <> []

let close_frame st =
  match st.frames with
  | innermost :: outer ->
    st.frames <- outer;
    List.rev innermost
  | [] -> invalid_arg "Reader_state.close_frame: no function is being read"

let olds_count st = st.olds_count
let set_olds_count st count = st.olds_count <- count

(* ---- control ---- *)

let speculating st read =
  let at = st.at and code = st.code and frames = st.frames and olds_count = st.olds_count and building = st.building in
  let outcome = match read () with value -> Ok value | exception Refused refusal -> Error refusal in
  st.at <- at;
  st.code <- code;
  st.frames <- frames;
  st.olds_count <- olds_count;
  st.building <- building;
  outcome

let facts st : Reader_facts.t =
  let b = st.building in
  {
    file = st.file; tokens = st.tokens; text = st.text; strip_cuts = List.rev b.strip_cuts; checked_edits = List.rev b.checked_edits;
    body_wraps = List.rev b.body_wraps; uses = List.rev b.uses; constants = List.rev b.constants; ghost_names = List.rev b.ghost_names;
    ghost_fields = List.rev b.ghost_fields; loops = List.rev b.loops; bodies = List.rev b.bodies; loop_bodies = List.rev b.loop_bodies;
    sites = List.rev b.sites; cost_claims = List.rev b.cost_claims; loop_claim_words = List.rev b.loop_claim_words;
    sized_functions = List.rev b.sized_functions; declared_functions = List.rev b.declared_functions;
    bodies_typed = List.rev b.bodies_typed; edge_guards = List.rev b.edge_guards; owned_declared = List.rev b.owned_declared;
    parameter_holds = List.rev b.parameter_holds; argument_holds = List.rev b.argument_holds; drafted = List.rev b.drafted;
    contracted_functions = List.rev b.contracted_functions; typed_names = List.rev b.typed_names; signatures = List.rev b.signatures;
    typed_parameters = List.rev b.typed_parameters; typed_fields = List.rev b.typed_fields; tree_cuts = List.rev b.tree_cuts;
    expects = List.rev b.expects;
  }

let read_whole st read = match read () with () -> Ok (facts st) | exception Refused refusal -> Error refusal
