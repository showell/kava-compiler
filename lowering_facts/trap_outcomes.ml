type outcome = Checked | Kept | Elided

type t = {
  order : Trap.t list;
  outcomes : (int * Trap.operation, outcome) Hashtbl.t;
  mutable copying : int;
  copied : (int * Trap.operation, outcome) Hashtbl.t;
}

let key (trap : Trap.t) = (trap.position.offset, trap.operation)

let of_traps (traps : Trap.t list) : t = { order = traps; outcomes = Hashtbl.create 64; copying = 0; copied = Hashtbl.create 16 }

let recorded ledger (trap : Trap.t) outcome =
  if ledger.copying > 0 then begin
    (match Hashtbl.find_opt ledger.copied (key trap) with
     | Some earlier when earlier <> outcome ->
         failwith (Printf.sprintf "lowering bug: copies of the trap at line %d, column %d wrote two outcomes" trap.position.line trap.position.column)
     | _ -> ());
    Hashtbl.replace ledger.copied (key trap) outcome
  end
  else if Hashtbl.mem ledger.outcomes (key trap) then
    failwith (Printf.sprintf "lowering bug: a trap at line %d, column %d met twice" trap.position.line trap.position.column)
  else Hashtbl.replace ledger.outcomes (key trap) outcome

let copy_entered ledger = ledger.copying <- ledger.copying + 1
let copy_left ledger = ledger.copying <- ledger.copying - 1

let kept ledger trap = recorded ledger trap Kept

type counts = { traps : int; checked : int; kept : int; elided : int; trap_outcomes : (Trap.t * outcome option) list }

let counted ledger =
  Hashtbl.iter
    (fun ((offset, _) as k) outcome ->
      if Hashtbl.find_opt ledger.outcomes k <> Some outcome then
        let line = match List.find_opt (fun (trap : Trap.t) -> trap.position.offset = offset) ledger.order with Some trap -> trap.position.line | None -> 0 in
        failwith (Printf.sprintf "lowering bug: an inlined copy of the trap on line %d wrote an outcome its function didn't" line))
    ledger.copied;
  List.fold_left
    (fun counts (trap : Trap.t) ->
      match Hashtbl.find_opt ledger.outcomes (key trap) with
      | Some Checked -> { counts with traps = counts.traps + 1; checked = counts.checked + 1 }
      | Some Kept -> { counts with traps = counts.traps + 1; kept = counts.kept + 1 }
      | Some Elided -> { counts with traps = counts.traps + 1; elided = counts.elided + 1 }
      | None -> { counts with traps = counts.traps + 1 })
    { traps = 0; checked = 0; kept = 0; elided = 0; trap_outcomes = Long_lists.map (fun (trap : Trap.t) -> (trap, Hashtbl.find_opt ledger.outcomes (key trap))) ledger.order }
    ledger.order
