type limits = { bound : int; largest_hot : int; growth : int; largest_plan : int }

let limits = { bound = 77; largest_hot = 160; growth = 2; largest_plan = 1600 }

let off = { bound = 0; largest_hot = 0; growth = 0; largest_plan = 0 }

type context = Cold | Hot

type decision = Copied of context | Called

type t = { cold : (int, decision) Hashtbl.t; hot : (int, decision) Hashtbl.t; standalone : context array }

let context_index = function Cold -> 0 | Hot -> 1

let func_unit (f : Counted_tree.func) = f.func + 1

let decided ~limits (tree : Counted_tree.program) : t =
  let { bound; largest_hot; growth; largest_plan } = limits in
  let count = 1 + List.length tree.functions in
  let own = Array.make count tree.entry_size and calls = Array.make count tree.entry_calls and recursive = Array.make count false in
  List.iter
    (fun (body : Counted_tree.function_body) ->
      let u = func_unit body.signature in
      own.(u) <- body.signature.size;
      calls.(u) <- body.calls;
      recursive.(u) <- body.signature.recursive)
    tree.functions;
  let is_inlinable u : bool = u <> 0 && not recursive.(u) in
  let callee_first =
    let seen = Array.make count false and order = ref [] in
    let rec visit u =
      if not seen.(u) then begin
        seen.(u) <- true;
        List.iter (fun (s : Counted_tree.call_site) -> visit (func_unit s.callee)) calls.(u);
        order := u :: !order
      end
    in
    for u = 0 to count - 1 do visit u done;
    List.rev !order
  in
  let cold = Hashtbl.create 64 and hot = Hashtbl.create 64 in
  let sizes = [| Array.make count 0; Array.make count 0 |] in
  let hot_calls = [| Array.make count []; Array.make count [] |] in
  let listed = Array.make count false in
  let plan_size c context = sizes.(context_index context).(c) in
  List.iter
    (fun u ->
      let small context (s : Counted_tree.call_site) =
        let c = func_unit s.callee in
        if not (is_inlinable c) then Some Called
        else if plan_size c context <= bound then Some (Copied context)
        else if context = Cold || plan_size c Hot > largest_hot then Some Called
        else None
      in
      let candidates = ref [] in
      List.iter
        (fun (s : Counted_tree.call_site) ->
          if s.loops > 0 then (
            match small Hot s with
            | Some decision -> Hashtbl.replace cold s.site decision; Hashtbl.replace hot s.site decision
            | None -> candidates := s :: !candidates)
          else begin
            Hashtbl.replace cold s.site (Option.get (small Cold s));
            match small Hot s with Some decision -> Hashtbl.replace hot s.site decision | None -> candidates := s :: !candidates
          end)
        calls.(u);
      let copied_size table =
        List.fold_left
          (fun n (s : Counted_tree.call_site) -> match Hashtbl.find_opt table s.site with Some (Copied c) -> n + plan_size (func_unit s.callee) c | _ -> n)
          own.(u) calls.(u)
      in
      let with_small = copied_size hot in
      let budget = ref (max largest_hot (growth * with_small)) and planned = ref with_small in
      let ordered =
        List.stable_sort
          (fun (a : Counted_tree.call_site) (b : Counted_tree.call_site) ->
            compare
              (b.loops > 0, b.loops, - plan_size (func_unit b.callee) Hot, - b.site_at.offset)
              (a.loops > 0, a.loops, - plan_size (func_unit a.callee) Hot, - a.site_at.offset))
          !candidates
      in
      List.iter
        (fun (s : Counted_tree.call_site) ->
          let n = plan_size (func_unit s.callee) Hot in
          let decision =
            if n > !budget || !planned + n > largest_plan then Called
            else (budget := !budget - n; planned := !planned + n; Copied Hot)
          in
          Hashtbl.replace hot s.site decision;
          if s.loops > 0 then Hashtbl.replace cold s.site decision)
        ordered;
      List.iter
        (fun context ->
          let table = if context = Cold then cold else hot in
          sizes.(context_index context).(u) <- copied_size table;
          let found = ref [] in
          let add c = if not listed.(c) then begin listed.(c) <- true; found := c :: !found end in
          List.iter
            (fun (s : Counted_tree.call_site) ->
              let c = func_unit s.callee in
              match Hashtbl.find_opt table s.site with
              | Some (Copied k) -> List.iter add hot_calls.(context_index k).(c)
              | Some Called -> if context = Hot || s.loops > 0 then add c
              | None -> ())
            calls.(u);
          List.iter (fun c -> listed.(c) <- false) !found;
          hot_calls.(context_index context).(u) <- !found)
        [ Cold; Hot ])
    callee_first;
  let standalone = Array.make count Cold and called_hot = Array.make count false in
  List.iter
    (fun u ->
      if u <> 0 && (recursive.(u) || called_hot.(u)) then standalone.(u) <- Hot;
      List.iter (fun c -> called_hot.(c) <- true) hot_calls.(context_index standalone.(u)).(u))
    (List.rev callee_first);
  { cold; hot; standalone }

let standalone t (f : Counted_tree.func) = t.standalone.(func_unit f)

let copied t context (site : Counted_tree.call_site) : context option =
  match Hashtbl.find_opt (if context = Cold then t.cold else t.hot) site.site with Some (Copied c) -> Some c | _ -> None
