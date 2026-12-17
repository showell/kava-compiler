(* The reader's recursive descent. Roc oracle: KavaReaderGrammar. Each
   function reads from the state's place and leaves it past what it read;
   a refusal raises (Reader_state). *)

module S = Reader_state
module F = Reader_functions
module Sy = Reader_syntax

type declaration_kind = Let | Const

(* A typed name a declaration declares, for its check after the statement. *)
type declared = { name : string; typed : Check_texts.typed; line : int }

(* What a function's head gives its body. *)
type head = { contract : Check_texts.contract; claims : Reader_facts.claim list; proves_result : bool }

(* A class's invariant, read ahead of its members, with the tokens the
   members' reading skips. *)
type class_invariant = { clause : Check_texts.clause; first : Tokens.index; past : Tokens.index }

let is_end st : bool = match (S.token st).kind with End -> true | _ -> false
let at_line st = (S.token st).position.line
let start_offset st index = Tokens.start_offset (S.tokens st) index
let end_offset st index = Tokens.end_offset (S.tokens st) index

let add_drafted st addition index = S.record st (fun b -> { b with drafted = { addition; index } :: b.drafted })

let word_deletion st index = Edits.deletion (S.text st) { start = start_offset st index; stop = end_offset st index } Edits.Spaces_after

(* ---- statements ---- *)

let rec statements st =
  while not (S.is_punct st "}" || is_end st) do
    statement st
  done

and block st =
  S.expect_punct st "{";
  statements st;
  S.expect_punct st "}"

and statement st =
  let on_line = S.is_next_on_line st in
  let next_kind = (S.next_token st).kind in
  match (S.token st).kind with
  | Punct "{" -> block st
  | Punct ";" -> S.advance st
  | Name "let" -> declaration_statement st Let
  | Name "const" -> declaration_statement st Const
  | Name "own" when on_line && (next_kind = Name "let" || next_kind = Name "const") ->
    Reader_holds.owned_marked st;
    S.advance st;
    (* `own const` is read as a `let`, as the Roc reads it: its name is no
       `constants` entry. *)
    declaration_statement st Let
  | Name "function" ->
    S.advance st;
    function_rest st
  | Name "class" ->
    S.advance st;
    class_rest st
  | Name "if" ->
    S.advance st;
    parenthesized st;
    statement st;
    if S.is_word st "else" then begin
      S.advance st;
      statement st
    end
  | Name "while" ->
    let first = S.at st in
    S.advance st;
    parenthesized st;
    loop_rest st first
  | Name "for" ->
    let first = S.at st in
    S.advance st;
    loop_head st;
    loop_rest st first
  | Name "do" -> do_while st
  | Name "return" -> return_statement st
  | Name "try" -> try_statement st
  | Name "switch" -> switch_statement st
  | Name "throw" ->
    S.advance st;
    expression st Sy.Statement_end;
    Reader_syntax.statement_end st
  | Name ("break" | "continue") -> jump st
  | Name "ghost" when on_line && Reader_syntax.is_ghost_start next_kind -> ghost_statement st
  | Name "size" when on_line && Reader_syntax.is_size_start st -> size_generator st
  | Name "expect" -> Reader_expects.refuse_misplaced st
  | Name "type" when Type_aliases.alias_name_at (S.tokens st) (S.at st) <> None -> type_alias st
  | Name (("requires" | "ensures" | "invariant") as word) when on_line && Reader_syntax.is_clause_start next_kind ->
    S.refuse st (Reader_syntax.misplaced_clause word)
  | Name "cost" when Reader_claims.is_cost_start st -> S.refuse st (Reader_syntax.misplaced_clause "cost")
  | Name word when next_kind = Punct ":" && not (Reader_words.is_keyword word) ->
    (* A label. *)
    S.advance st;
    S.advance st;
    statement st
  | _ ->
    expression st Sy.Statement_end;
    Reader_syntax.statement_end st

(* `(e)`, from its `(`: an `if`'s or a loop's test, or a group. *)
and parenthesized st =
  S.expect_punct st "(";
  expression st Sy.Close;
  S.expect_punct st ")"

(* A `break` or a `continue`, and the label it may name. *)
and jump st =
  let next = S.next_token st in
  let label = match next.kind with Name word when next.before = Lexer.Same_line -> Some word | _ -> None in
  (match label with
   | Some word when S.is_word st "continue" ->
     let why = "a labelled `continue` (`continue " ^ word ^ "`) jumps back across loops" in
     let cost = "which costs every loop's optimizations" in
     let fix =
       String.concat " "
         [ "`break` out of the inner loop instead,"; "and if the outer loop's body goes on after it,"; "set a flag before the `break`";
           "and test it there with a plain `continue`" ]
     in
     S.refuse st (why ^ ", " ^ cost ^ ": " ^ fix)
   | _ -> ());
  S.advance st;
  if label <> None then S.advance st;
  Reader_syntax.statement_end st

and try_statement st =
  S.advance st;
  block st;
  if S.is_word st "catch" then begin
    S.advance st;
    if S.is_punct st "(" then begin
      S.advance st;
      binding st;
      S.expect_punct st ")"
    end;
    block st
  end;
  if S.is_word st "finally" then begin
    S.advance st;
    block st
  end

and switch_statement st =
  S.advance st;
  parenthesized st;
  S.expect_punct st "{";
  while not (S.is_punct st "}" || is_end st) do
    if S.is_word st "case" then begin
      S.advance st;
      expression st Sy.Colon;
      S.expect_punct st ":"
    end
    else if S.is_word st "default" && (S.next_token st).kind = Punct ":" then begin
      S.advance st;
      S.advance st
    end
    else statement st
  done;
  S.expect_punct st "}"

(* A `let` or `const` statement; a checked build checks each typed name
   after it. *)
and declaration_statement st kind =
  let declared = declaration st kind in
  Reader_syntax.statement_end st;
  let check (typed : declared) =
    Check_texts.guard (Kava_types.check_text typed.typed.shape typed.name)
      { file = S.file st; what = "type " ^ typed.name ^ ": " ^ typed.typed.written; line = typed.line }
  in
  match declared with
  | [] -> ()
  | _ ->
    let line = String.concat " " (Long_lists.map check declared) in
    let inserted =
      match Reader_syntax.ended_at st with
      | Written_semicolon { end_offset } -> Edits.insertion end_offset (" " ^ line)
      | Inserted_semicolon { end_offset } -> Edits.insertion end_offset ("; " ^ line)
    in
    S.add_edits st ~strip_cuts:[] ~checked_edits:[ inserted ]

(* Past the declaration's keyword and each declarator: the typed names. *)
and declaration st kind =
  S.advance st;
  let rec declarator typed_newest_first =
    let first = S.at st in
    let first_token = S.token st in
    let name = match first_token.kind with Name word -> Some word | _ -> None in
    let uses_mark = (S.building st).uses in
    binding st;
    (match kind with
     | Const ->
       let bound = S.added_since (S.building st).uses ~mark:uses_mark in
       S.record st (fun b ->
           {
             b with
             constants =
               List.fold_left (fun newest_first (met : Reader_facts.use) -> if met.role = Bound then met.index :: newest_first else newest_first) b.constants bound;
           })
     | Let -> ());
    let typed_newest_first =
      if S.is_punct st ":" then begin
        let typed = Reader_annotations.annotation st ~is_proved:(name <> None) in
        match name with
        | Some word ->
          let fact = { Reader_facts.name_offset = start_offset st first; shape = typed.shape; written = typed.written } in
          S.record st (fun b -> { b with typed_names = fact :: b.typed_names });
          { name = word; typed; line = first_token.position.line } :: typed_newest_first
        | None -> typed_newest_first
      end
      else typed_newest_first
    in
    if S.is_punct st "=" then begin
      S.advance st;
      expression st Sy.Declarator_end
    end;
    if S.is_punct st "," then begin
      S.advance st;
      declarator typed_newest_first
    end
    else List.rev typed_newest_first
  in
  declarator []

(* `type Name = T;`, scanned and resolved before any statement was read:
   deleted whole in both modes. It stands at the top level alone. *)
and type_alias st =
  let at = S.at st in
  let name = S.one_line st { first = Tokens.next at; past = Tokens.plus at 2 } in
  if S.code st <> Ordinary || not (Type_aliases.is_declaration_start (S.aliases st) at) then
    S.refuse st ("type: an alias stands at the top level: move `type " ^ name ^ "` out of its block");
  let read = match Type_syntax.alias_type_at (S.tokens st) (Tokens.plus at 3) ~name with Ok read -> read | Error fault -> S.refuse_at st fault.at fault.why in
  let past = Tokens.next read.next in
  S.delete_in_both st { first = at; past };
  S.set_place st past

(* ---- bindings ---- *)

(* A name or a pattern that binds names, each a [Bound] use. *)
and binding st =
  match (S.token st).kind with
  | Name word when not (Reader_words.is_keyword word) ->
    S.add_use st ~index:(S.at st) ~name:word ~role:Bound;
    S.advance st
  | Punct "[" ->
    S.advance st;
    array_pattern st
  | Punct "{" ->
    S.advance st;
    object_pattern st
  | _ -> S.refuse st ("expected a name or a pattern, found " ^ S.spelling st (S.at st))

and array_pattern st =
  while not (S.is_punct st "]" || is_end st) do
    if S.is_punct st "," then S.advance st
    else begin
      if S.is_punct st "..." then S.advance st;
      binding st;
      binding_default st;
      Reader_syntax.skip_comma st "]"
    end
  done;
  S.expect_punct st "]"

and object_pattern st =
  while not (S.is_punct st "}" || is_end st) do
    if S.is_punct st "..." then begin
      S.advance st;
      binding st
    end
    else if (S.next_token st).kind = Punct ":" then begin
      S.advance st;
      S.advance st;
      binding st
    end
    else if S.is_punct st "[" then begin
      array_literal st;
      S.expect_punct st ":";
      binding st
    end
    else binding st;
    binding_default st;
    Reader_syntax.skip_comma st "}"
  done;
  S.expect_punct st "}"

(* Past a binding's default, `= e`, when it has one. *)
and binding_default st =
  if S.is_punct st "=" then begin
    S.advance st;
    expression st Sy.Element_end
  end

(* ---- expressions ---- *)

and expression st stop =
  let first = S.at st in
  while not (Reader_syntax.is_stopped st ~stop ~first) do
    term st stop
  done

(* Past one piece of an expression: a token, or a bracket and all it
   holds, or a function. *)
and term st stop =
  Reader_uses.record_site st;
  let current = S.token st in
  let next = S.next_token st in
  (* `own` or `lent` before a name, outside a call's arguments. *)
  let is_held : bool = S.is_next_on_line st && Reader_syntax.is_clause_start next.kind in
  match current.kind with
  | Punct "(" -> parenthesis st stop
  | Punct "[" -> array_literal st
  | Punct "{" -> object_literal st
  | Template_head _ -> template st
  | Name "function" ->
    S.advance st;
    function_rest st
  | Name "class" ->
    S.advance st;
    class_rest st
  | Name word when next.kind = Punct "=>" && not (Reader_words.is_keyword word) ->
    let site = S.at st in
    let parameter =
      { Check_texts.name = Named word; shape = Untyped; hold = Shared; rest = false; line = current.position.line; index = site }
    in
    S.add_use st ~index:site ~name:word ~role:Bound;
    S.set_place st (Tokens.next site);
    arrow_rest st ~parameters:[ parameter ] ~stop ~site
  | Name "own" when is_held && (S.previous_token st).kind = Punct "=" -> Reader_holds.assigned_handover st
  | Name "lent" when is_held -> S.refuse st (Reader_holds.loan_outside_call_fault st)
  | Name (("own" | "lent" | "inout") as word) when is_held -> S.refuse st ("`" ^ word ^ "` goes before a parameter or a call's argument")
  | Name word when Reader_holds.is_held_opener st word -> S.refuse st (Reader_holds.held_opener_fault word next.kind)
  | Name word when Reader_words.is_keyword word -> S.advance st
  (* `new Set<i64>(...)`: refused at its `<`, as the parser refuses it. *)
  | Name _ when (S.previous_token st).kind = Name "new" && next.kind = Punct "<" ->
    S.advance st;
    S.refuse st (Shared_refusal.refusal_text New_type_arguments)
  | Name word ->
    Reader_uses.name_met st word;
    S.advance st
  | _ -> S.advance st

(* A `(`: an arrow function's parameters, a call's arguments, or a group. *)
and parenthesis st stop =
  let is_callee : bool = (S.at st :> int) > 0 && Reader_syntax.is_callee_end (S.previous_token st).kind in
  if Reader_syntax.is_arrow st then begin
    let site = S.at st in
    let parameters = parameter_list st in
    arrow_rest st ~parameters ~stop ~site
  end
  else if is_callee then arguments st
  else parenthesized st

(* A call's arguments, from its `(`; one may be handed over (`own a`), lent
   (`lent e`) or lent for change (`inout a`). *)
and arguments st =
  S.advance st;
  while not (S.is_punct st ")" || is_end st) do
    (match Reader_holds.held_word st with
     | Own -> Reader_holds.handover st
     | Lent -> lending st
     | In_out -> Reader_holds.lending_for_change st
     | Unheld when S.is_punct st "..." ->
       Reader_uses.spread_met st;
       expression st Sy.Element_end
     | Unheld -> expression st Sy.Element_end);
    Reader_syntax.skip_comma st ")"
  done;
  S.expect_punct st ")"

(* `lent e` among a call's arguments. *)
and lending st =
  let keyword = S.at st in
  let place = S.file st ^ ", line " ^ string_of_int (at_line st) in
  S.advance st;
  let first = S.at st in
  expression st Sy.Element_end;
  Reader_holds.lent_marked st ~keyword ~first ~place

(* An array literal, or a computed key (`[k]`), from its `[`: each item,
   its spreads recorded unless it was a pattern. *)
and array_literal st =
  let opener = S.at st in
  let sites_mark = (S.building st).sites in
  S.advance st;
  while not (S.is_punct st "]" || is_end st) do
    if S.is_punct st "," then S.advance st
    else if S.is_punct st "..." then begin
      Reader_uses.spread_met st;
      expression st Sy.Element_end
    end
    else begin
      expression st Sy.Element_end;
      Reader_syntax.skip_comma st "]"
    end
  done;
  S.expect_punct st "]";
  Reader_uses.drop_pattern_spreads st ~opener ~sites_mark

and template st =
  S.advance st;
  let rec substitution () =
    expression st Sy.Close;
    match (S.token st).kind with
    | Template_middle _ ->
      S.advance st;
      substitution ()
    | Template_tail _ -> S.advance st
    | _ -> S.refuse st "a template's substitution that never closes"
  in
  substitution ()

(* An object literal, from its `{`: its keys are no names read, a shorthand
   `{ a }` reads `a`, and a method is a function. *)
and object_literal st =
  let opener = S.at st in
  let sites_mark = (S.building st).sites in
  S.advance st;
  while not (S.is_punct st "}" || is_end st) do
    let current = S.token st in
    let after = (S.next_token st).kind in
    (* A method's placing, its site at its key. *)
    let placing = { F.member = Plain_function; kind = Method; invariants = []; name = None; site = S.at st } in
    if S.is_punct st "..." then begin
      Reader_uses.spread_met st;
      expression st Sy.Element_end
    end
    else if after = Punct ":" then begin
      S.advance st;
      S.advance st;
      expression st Sy.Element_end
    end
    else if after = Punct "(" then begin
      S.advance st;
      method_rest st placing
    end
    else if S.is_punct st "[" then begin
      array_literal st;
      if S.is_punct st "(" then method_rest st placing
      else begin
        S.expect_punct st ":";
        expression st Sy.Element_end
      end
    end
    else begin
      match current.kind with
      | Name word ->
        S.add_use st ~index:(S.at st) ~name:word ~role:Shorthand;
        S.advance st;
        binding_default st
      | _ -> S.refuse st ("expected a property, found " ^ S.spelling st (S.at st))
    end;
    Reader_syntax.skip_comma st "}"
  done;
  S.expect_punct st "}";
  Reader_uses.drop_pattern_spreads st ~opener ~sites_mark

(* ---- functions ---- *)

(* A function after its `function` keyword: an optional name, then the rest
   as every function has it. *)
and function_rest st =
  let site = Tokens.previous (S.at st) in
  let name = Reader_uses.bound_name st in
  method_rest st { F.member = Plain_function; kind = Function; invariants = []; name; site }

(* A function from its parameters' `(` to its body's `}`. *)
and method_rest st (placing : F.placing) =
  let binding_name = F.binding_name st placing in
  let parameters = parameter_list st in
  let invariants = match placing.member with Plain_function -> [] | Class_constructor | Class_method -> placing.invariants in
  let head =
    contract_head st ~site:placing.site ~name:placing.name ~parameters ~invariants ~is_constructor:(placing.member = Class_constructor)
  in
  function_body st
    { F.contract = head.contract; kind = placing.kind; binding_name; name = placing.name; claims = head.claims; proves_result = head.proves_result }

(* A function's head after its parameters: their holds recorded, its
   result's type read and said, its clauses read, and its contract. *)
and contract_head st ~site ~name ~parameters ~invariants ~is_constructor =
  F.add_holds st ~site parameters;
  (* `): own T`: the type reader skips the word, so it is noted here. *)
  if S.is_punct st ":" && (S.next_token st).kind = Name "own" then begin
    let offset = Tokens.start_offset (S.tokens st) site in
    S.record st (fun b -> { b with owned_results = offset :: b.owned_results })
  end;
  let result = Reader_annotations.result_type st in
  Reader_annotations.check_result_said st ~site ~name ~parameters ~result ~is_constructor;
  Reader_annotations.add_signature st ~site ~parameters ~result;
  let claims, proved = function_clauses st in
  (* Every `requires` and `ensures` is proved (the reader reads `Proved`
     mode alone), so none is a check: the contract's own lists are empty. *)
  let contract = { Check_texts.parameters; result; required = []; ensured = []; invariants; olds = [] } in
  F.add_contracted st ~site ~name parameters proved;
  { contract; claims; proves_result = List.exists (fun (clause : Reader_facts.proved_clause) -> clause.word = Ensures) proved }

(* The rest of an arrow function, after its parameters: its result's type
   and contract, `=>`, and its body. *)
and arrow_rest st ~parameters ~stop ~site =
  let head = contract_head st ~site ~name:None ~parameters ~invariants:[] ~is_constructor:false in
  let contract = head.contract in
  let costing = { F.contract; kind = Arrow; binding_name = None; name = None; claims = head.claims; proves_result = head.proves_result } in
  S.expect_punct st "=>";
  if S.is_punct st "{" then function_body st costing
  else begin
    let first = S.at st in
    S.open_frame st;
    let results_mark = (S.building st).results_named in
    expression st stop;
    let stretch = { Reader_facts.first; past = S.at st } in
    let start = start_offset st first in
    let stop_offset = end_offset st (Tokens.previous (S.at st)) in
    ignore (F.close_body st ~stretch contract (F.costed_claims costing Unframed));
    let entry = Check_texts.entry_checks (S.file st) contract in
    let exits = Check_texts.exit_checks (S.file st) contract in
    if entry <> "" || exits <> "" then begin
      F.check_result_kept_apart st ~results_mark stretch;
      (* Recorded as add_edits records a checked edit: none inside a clause,
         whose text is written again whole. *)
      match S.code st with
      | Clausal -> ()
      | Ordinary | Ghostly ->
        let wrap =
          {
            Reader_facts.opened = Edits.insertion start ("{ " ^ entry ^ " const result = (");
            ended = Edits.insertion stop_offset ("); " ^ exits ^ " return result; }");
          }
        in
        S.record st (fun b -> { b with body_wraps = wrap :: b.body_wraps })
    end
  end

(* A function's parameters, from their `(`, each with its type and how it
   is held. *)
and parameter_list st =
  S.expect_punct st "(";
  let rec each parameters_newest_first =
    if S.is_punct st ")" || is_end st then List.rev parameters_newest_first
    else begin
      let first = S.at st in
      let is_hold_word : bool = S.is_word st "own" || S.is_word st "lent" || S.is_word st "inout" in
      let held_kind = (S.next_token st).kind in
      let is_pattern : bool = match held_kind with Punct ("{" | "[" | "...") -> true | _ -> false in
      let is_binding : bool = Reader_syntax.is_clause_start held_kind || is_pattern in
      let is_held : bool = is_hold_word && S.is_next_on_line st && is_binding in
      let hold : Kava_types.hold =
        if not is_held then Shared else if S.is_word st "own" then Owned else if S.is_word st "inout" then In_out else Lent
      in
      if is_held then begin
        let cut = word_deletion st first in
        S.add_edits st ~strip_cuts:[ cut ] ~checked_edits:[ Edits.cut cut ];
        S.advance st
      end;
      let is_rest : bool = S.is_punct st "..." in
      if is_rest then S.advance st;
      let name : Check_texts.parameter_name = match (S.token st).kind with Name word -> Named word | _ -> Patterned in
      (match (name, hold) with
       | Patterned, In_out -> S.refuse st "`inout` goes before a parameter's name, not a pattern"
       | Patterned, Lent -> S.refuse st "`lent` goes before a parameter's name, not a pattern"
       | _ -> ());
      let line = at_line st in
      let name_index = S.at st in
      binding st;
      let shape : Check_texts.parameter_type =
        if S.is_punct st ":" then Typed (Reader_annotations.annotation st ~is_proved:(name <> Patterned)) else Untyped
      in
      binding_default st;
      Reader_syntax.skip_comma st ")";
      each ({ Check_texts.name; shape; hold; rest = is_rest; line; index = name_index } :: parameters_newest_first)
    end
  in
  let parameters = each [] in
  S.expect_punct st ")";
  parameters

(* A function's contract: its `requires`, `ensures` and `cost` clauses, each
   deleted from both modes' text: its cost claims and its proved clauses. *)
and function_clauses st =
  let rec each claims proved_newest_first =
    if not (Reader_syntax.is_clause_word (S.token st).kind) then (claims, List.rev proved_newest_first)
    else if S.is_word st "cost" then begin
      if claims <> [] then S.refuse st "a function takes one `cost` clause";
      let claim = cost_clause st ~is_loop:false in
      each [ claim ] proved_newest_first
    end
    else begin
      let word : Reader_facts.clause_word = if S.is_word st "ensures" then Ensures else Requires in
      let keyword = S.at st in
      (* A proved clause is no draft: KavaContracts holds it. *)
      let (read_clause : Check_texts.clause), _olds = clause st Sy.Clause_end ~is_drafted:false in
      S.delete_in_both st { first = keyword; past = S.at st };
      each claims ({ Reader_facts.word; text = read_clause.text; word_index = keyword } :: proved_newest_first)
    end
  in
  each [] []

(* A clause's keyword and its expression: the clause as written, and as a
   check runs it. The caller deletes it, with what else ends it. *)
and clause st stop ~is_drafted =
  let keyword = S.at st in
  let first = Tokens.next keyword in
  let word = S.one_line st { first = keyword; past = first } in
  let line = at_line st in
  S.advance st;
  S.with_code st Clausal (fun () -> expression st stop);
  if S.at st = first then S.refuse_at st keyword ("`" ^ word ^ "` has no expression after it: write its condition");
  let code, olds = F.code_with_olds st { first; past = S.at st } in
  let clause = { Check_texts.text = S.one_line st { first; past = S.at st }; code; line } in
  if is_drafted then add_drafted st Invariant_clause keyword;
  (clause, olds)

(* `cost constant` or `cost <class>(e)`, read and carried: strip mode
   deletes it, and a checked build keeps it as a comment. A loop's claim is
   drafted whatever its class, so a drafted class marks no draft of its own
   there ([is_loop]). *)
and cost_clause st ~is_loop : Reader_facts.claim =
  let cost_word = S.at st in
  let class_at = Tokens.next cost_word in
  let word =
    match (S.token_at st class_at).kind with Name named -> named | _ -> S.refuse_at st class_at (Reader_claims.classes_named "`cost` takes a class")
  in
  if word = "O" then old_cost_port st;
  let named =
    match Reader_claims.class_named word with
    | Some named -> named
    | None -> S.refuse_at st class_at (Reader_claims.classes_named ("`" ^ word ^ "` is no claim's class"))
  in
  S.set_place st (Tokens.next class_at);
  let over : Reader_facts.claim_over =
    match named with
    | Constant_class ->
      if S.is_punct st "(" then S.refuse st "`constant` takes no size: write `cost constant`";
      Constant
    | Sized sized_class -> (
      let size = claim_size st word in
      match Claim_sizes.parse size with
      | Some size -> Over { sized_class; size }
      | None -> S.refuse_at st cost_word ("cost: " ^ Claim_sizes.unread_text size))
  in
  Reader_claims.carry st ~first:cost_word ~past:(S.at st) ~side:Spaces_before;
  (match over with Over { sized_class; _ } when Reader_claims.is_drafted sized_class && not is_loop -> add_drafted st Cubic_claim class_at | _ -> ());
  { over; cost_word }

(* A class's size, `(e)`, from its `(`, read as a clause's code is: its code
   on one line. *)
and claim_size st word =
  let takes = "`" ^ word ^ "` takes its size: `cost " ^ word ^ "(xs.length)`" in
  if not (S.is_punct st "(") then S.refuse st takes;
  let first = Tokens.next (S.at st) in
  S.advance st;
  S.with_code st Clausal (fun () -> expression st Sy.Where_end);
  if S.at st = first then S.refuse st takes;
  if S.is_punct st "," then
    S.refuse st ("a claim is over one size: write several as a sum, `cost " ^ word ^ "(xs.length + ys.length)`");
  let size = S.one_line st { first; past = S.at st } in
  S.expect_punct st ")";
  size

(* The refusal of a claim in the old spelling, `cost O(n) where n = e`, at
   its `cost`, naming the new spelling. *)
and old_cost_port : 'a. S.t -> 'a =
 fun st ->
  let cost_word = S.at st in
  let port written = S.refuse_at st cost_word ("`cost O(...)` is the old spelling of a claim: write " ^ written) in
  let opened = Tokens.plus cost_word 2 in
  if (S.token_at st opened).kind <> Punct "(" then port Reader_claims.enforced_spellings
  else begin
    let past_claim = Tokens.past_closing (S.tokens st) opened in
    let claim = S.one_line st { first = Tokens.plus cost_word 3; past = Tokens.previous past_claim } in
    port (Reader_claims.ported_spelling claim (old_size st past_claim))
  end

(* The code of an old claim's `where n = e`, read from [where_at], or `size`
   for none. Each `name = e` is read speculatively; the state is put back. *)
and old_size st where_at =
  let kind_at index = (S.token_at st index).kind in
  if kind_at where_at <> Name "where" then "size"
  else
    let rec each at =
      if kind_at (Tokens.next at) <> Punct "=" then "size"
      else
        let first = Tokens.plus at 2 in
        let read () =
          S.set_place st first;
          S.with_code st Clausal (fun () -> expression st Sy.Where_end);
          S.at st
        in
        match S.speculating st read with
        | Error _ -> "size"
        | Ok past ->
          if kind_at at = Name "n" then S.one_line st { first; past }
          else if kind_at past = Punct "," then each (Tokens.next past)
          else "size"
    in
    each (Tokens.next where_at)

(* A function's block body, from its `{`, then its checks. *)
and function_body st (costing : F.costing) =
  S.open_frame st;
  S.expect_punct st "{";
  let open_offset = end_offset st (Tokens.previous (S.at st)) in
  let first = S.at st in
  let results_mark = (S.building st).results_named in
  statements st;
  let closing = S.at st in
  S.expect_punct st "}";
  F.close_block_body st costing ~open_offset ~close_offset:(start_offset st closing) ~stretch:{ first; past = closing } ~results_mark

(* A `return` and its value, recorded for the function it is in. *)
and return_statement st =
  let keyword = S.at st in
  if S.code st <> Ordinary then S.refuse st "a ghost or a clause can't return";
  if not (S.is_in_function st) then S.refuse st "a `return` outside a function";
  S.advance st;
  let after = S.token st in
  let is_bare : bool = S.is_punct st ";" || S.is_closer after.kind || after.before = Lexer.New_line in
  if not is_bare then expression st Sy.Statement_end;
  Reader_syntax.statement_end st;
  S.add_return st { keyword; returned = (if is_bare then Bare else Valued); ending = Reader_syntax.ended_at st; next_token = S.at st }

(* ---- loops ---- *)

(* A `for`'s head, from its `(`. *)
and loop_head st =
  S.expect_punct st "(";
  if S.is_word st "let" then ignore (declaration st Let)
  else if S.is_word st "const" then ignore (declaration st Const)
  else if S.is_punct st ";" then ()
  else expression st Sy.Close;
  if S.is_word st "of" || S.is_word st "in" then begin
    S.advance st;
    expression st Sy.Close;
    S.expect_punct st ")"
  end
  else if S.is_punct st ")" then S.advance st
  else begin
    S.expect_punct st ";";
    expression st Sy.Close;
    S.expect_punct st ";";
    expression st Sy.Close;
    S.expect_punct st ")"
  end

(* A loop after its head, its keyword at [keyword]: its invariants and its
   cost, then its body; a checked build checks each invariant at the head
   of every pass. *)
and loop_rest st keyword =
  let rec read_clauses invariants_newest_first =
    let on_line = S.is_next_on_line st in
    let next_kind = (S.next_token st).kind in
    if S.is_word st "invariant" && on_line && Reader_syntax.is_clause_start next_kind then begin
      let first = S.at st in
      let (read_clause : Check_texts.clause), _olds = clause st Sy.Clause_end ~is_drafted:true in
      S.delete_in_both st { first; past = S.at st };
      read_clauses (read_clause :: invariants_newest_first)
    end
    else if Reader_claims.is_cost_start st then begin
      let cost_word = S.at st in
      ignore (cost_clause st ~is_loop:true);
      S.record st (fun b -> { b with loop_claim_words = cost_word :: b.loop_claim_words });
      add_drafted st Loop_cost cost_word;
      read_clauses invariants_newest_first
    end
    else List.rev invariants_newest_first
  in
  let invariants = read_clauses [] in
  if invariants <> [] then begin
    if not (S.is_punct st "{") then S.refuse st "a loop with an invariant takes a block as its body";
    let guard (each : Check_texts.clause) = Check_texts.guard each.code { file = S.file st; what = "invariant " ^ each.text; line = each.line } in
    let checked = Edits.insertion (end_offset st (S.at st)) (" " ^ String.concat " " (Long_lists.map guard invariants)) in
    S.add_edits st ~strip_cuts:[] ~checked_edits:[ checked ]
  end;
  let code = S.code st in
  let body_first = S.at st in
  statement st;
  let past = S.at st in
  S.add_loop_body st ~code { keyword; body = { first = body_first; past } };
  S.record st (fun b -> { b with loops = { first = keyword; past } :: b.loops })

and do_while st =
  let keyword = S.at st in
  let code = S.code st in
  S.advance st;
  statement st;
  if not (S.is_word st "while") then S.refuse st "expected `while` after a `do` loop's body";
  let body_past = S.at st in
  S.advance st;
  parenthesized st;
  if S.is_punct st ";" then S.advance st;
  S.add_loop_body st ~code { keyword; body = { first = Tokens.next keyword; past = body_past } };
  S.record st (fun b -> { b with loops = { first = keyword; past = S.at st } :: b.loops })

(* ---- classes ---- *)

(* A class after its `class` keyword: its name, its parent, then its
   members, its invariants read first so each method's checks hold them. *)
and class_rest st =
  let class_name = Reader_uses.bound_name st in
  if S.is_word st "extends" then begin
    S.advance st;
    while not (S.is_punct st "{" || is_end st) do
      term st Sy.Close
    done
  end;
  S.expect_punct st "{";
  (* The invariants are read before the members, then the place rewound:
     their uses and edits come first in the lists, which is the Roc's order. *)
  let invariants = class_invariants st in
  let clauses = Long_lists.map (fun (each : class_invariant) -> each.clause) invariants in
  let rec members (remaining : class_invariant list) =
    if not (S.is_punct st "}" || is_end st) then begin
      let at = S.at st in
      let rec unpassed = function (each : class_invariant) :: rest when each.first < at -> unpassed rest | rest -> rest in
      match unpassed remaining with
      | each :: rest when each.first = at ->
        S.set_place st each.past;
        members rest
      | remaining ->
        member st ~invariants:clauses ~class_name;
        members remaining
    end
  in
  members invariants;
  S.expect_punct st "}"

(* A class's invariants, read ahead of its members from the token after its
   `{`: a member that starts with `invariant` and, on its line, no `(`,
   `=`, `;` or `}`. The place is left where it was. The Roc's algorithm:
   each nested class scans its body again, quadratic only in nesting depth. *)
and class_invariants st =
  let start = S.at st in
  let rec scan at depth starts_member found_newest_first =
    let here = S.token_at st at in
    let is_open : bool = depth > 0 || match here.kind with Punct "}" | End -> false | _ -> true in
    (* A class whose brackets never close would scan for ever in the Roc;
       here End ends the scan. *)
    if not is_open || here.kind = End then List.rev found_newest_first
    else begin
      let next = S.token_at st (Tokens.next at) in
      let is_member_name : bool = match next.kind with Punct ("(" | "=" | ";" | "}") -> true | _ -> false in
      let is_clause : bool = here.kind = Name "invariant" && next.before = Lexer.Same_line && not is_member_name in
      if depth = 0 && starts_member && is_clause then begin
        S.set_place st at;
        let (read_clause : Check_texts.clause), _olds = clause st Sy.Statement_end ~is_drafted:true in
        let past = if S.is_punct st ";" then Tokens.next (S.at st) else S.at st in
        S.delete_in_both st { first = at; past };
        S.set_place st start;
        scan past depth true ({ clause = read_clause; first = at; past } :: found_newest_first)
      end
      else begin
        let depth =
          match here.kind with
          | Punct ("{" | "(" | "[") | Template_head _ -> depth + 1
          | Punct ("}" | ")" | "]") | Template_tail _ -> max 0 (depth - 1)
          | _ -> depth
        in
        let is_member_end : bool = match here.kind with Punct ("}" | ";") -> true | _ -> false in
        scan (Tokens.next at) depth (depth = 0 && is_member_end) found_newest_first
      end
    end
  in
  scan start 0 true []

(* One member of a class: a method, a constructor, a ghost field, a
   declared field, or a field the subset's parser judges. *)
and member st ~invariants ~class_name =
  if S.is_punct st ";" then S.advance st
  else begin
    let after_ghost = (S.next_token st).kind in
    let is_ghost_member : bool = after_ghost <> Punct "(" && after_ghost <> Punct "=" in
    if S.is_word st "ghost" && S.is_next_on_line st && is_ghost_member then ghost_field st
    else begin
      let is_static : bool = S.is_word st "static" && (S.next_token st).kind <> Punct "(" in
      if is_static then S.advance st;
      let is_accessor : bool = (S.is_word st "get" || S.is_word st "set") && (S.next_token st).kind <> Punct "(" in
      if is_accessor then S.advance st;
      let key = S.at st in
      let is_constructor_key : bool = S.is_word st "constructor" in
      if S.is_punct st "[" then array_literal st else S.advance st;
      if S.is_punct st "(" then begin
        let member : F.member = if is_static then Plain_function else if is_constructor_key then Class_constructor else Class_method in
        let kind : Reader_facts.function_kind = match member with Class_constructor -> Constructor | Plain_function | Class_method -> Method in
        method_rest st { F.member; kind; invariants; name = None; site = key }
      end
      else if S.is_punct st ":" && (not is_static) && not is_accessor then declared_field st ~class_name ~name_index:key
      else begin
        if S.is_punct st ":" then ignore (Reader_annotations.annotation st ~is_proved:false);
        if S.is_punct st "=" then begin
          S.advance st;
          expression st Sy.Statement_end
        end;
        Reader_syntax.statement_end st
      end
    end
  end

(* A class's declared field, `balance: number = 0;`, from its `:`: its type
   deleted in both modes, its name and value cut from the tree alone, and
   its fact recorded for the typing pass. *)
and declared_field st ~class_name ~name_index =
  let typed = Reader_annotations.annotation st ~is_proved:true in
  let type_past = S.at st in
  let value : Reader_facts.field_value =
    if S.is_punct st "=" then begin
      S.advance st;
      expression st Sy.Statement_end;
      Initialized { first = Tokens.next type_past; past = S.at st }
    end
    else Uninitialized { type_past }
  in
  Reader_syntax.statement_end st;
  (* The rest's span runs from the token after the type to the last token
     read; with no `=` and no `;` it stops before it starts, as the Roc's. *)
  let cuts =
    [ { Reader_facts.start = start_offset st name_index; stop = end_offset st name_index };
      { start = start_offset st type_past; stop = end_offset st (Tokens.previous (S.at st)) } ]
  in
  let field = { Reader_facts.class_name; name_index; shape = typed.shape; value } in
  S.record st (fun b -> { b with typed_fields = field :: b.typed_fields; tree_cuts = List.rev_append cuts b.tree_cuts })

(* ---- ghosts ---- *)

(* `ghost let x = e;`, `ghost { ... }` or `ghost <statement>`: strip mode
   deletes it whole, and a checked build deletes `ghost` alone. *)
and ghost_statement st =
  let keyword = S.at st in
  S.with_code st Ghostly (fun () ->
      S.advance st;
      let uses_mark = (S.building st).uses in
      let declared = if S.is_word st "let" then Some Let else if S.is_word st "const" then Some Const else None in
      match declared with
      | Some kind ->
        declaration_statement st kind;
        let bound = Reader_uses.bound_names st ~uses_mark in
        S.record st (fun b -> { b with ghost_names = List.rev_append bound b.ghost_names })
      | None -> statement st);
  S.delete_ghost st keyword

(* A class's `ghost f = e;`: a field only checks read. *)
and ghost_field st =
  let keyword = S.at st in
  S.with_code st Ghostly (fun () ->
      S.advance st;
      let field = match (S.token st).kind with Name word -> word | _ -> S.refuse st "expected a ghost field's name" in
      S.record st (fun b -> { b with ghost_fields = field :: b.ghost_fields });
      S.advance st;
      if S.is_punct st ":" then ignore (Reader_annotations.annotation st ~is_proved:false);
      if S.is_punct st "=" then begin
        S.advance st;
        expression st Sy.Statement_end
      end;
      Reader_syntax.statement_end st);
  S.delete_ghost st keyword

(* `size name(n) { ... }`, the generator of `name`'s arguments at size `n`:
   strip mode deletes it whole; a checked build writes it as the function
   `$kava_size_name`. *)
and size_generator st =
  let keyword = S.at st in
  let named = Tokens.next keyword in
  let name = S.one_line st { first = named; past = Tokens.next named } in
  if S.code st <> Ordinary || S.is_in_function st then S.refuse st "a `size` generator stands at the top level";
  if List.mem name (S.building st).sized_functions then S.refuse st ("a second `size` generator for `" ^ name ^ "`");
  let kept = (S.building st).strip_cuts in
  let renamed = Edits.replacement { start = start_offset st keyword; stop = end_offset st named } ("function $kava_size_" ^ name) in
  S.set_place st (Tokens.plus keyword 2);
  S.add_edits st ~strip_cuts:[] ~checked_edits:[ renamed ];
  method_rest st { F.member = Plain_function; kind = Function; invariants = []; name = None; site = keyword };
  let whole =
    Edits.deletion (S.text st) { start = start_offset st keyword; stop = end_offset st (Tokens.previous (S.at st)) } Edits.Spaces_after
  in
  (* The strip cuts made inside are dropped for the whole generator's. *)
  S.record st (fun b -> { b with strip_cuts = whole :: kept; sized_functions = name :: b.sized_functions })

