(* A refusal: a construct the transpiler has no rule for yet. Every refusal
   of a run is collected, then printed together, grouped by [kind]. *)

type t = {
  kind : string;  (** what has no rule, in words: "a `while` loop" *)
  needed : string;  (** what would let it translate *)
  roc_kind : string;  (** roc-ast's kind for the node *)
  node_id : int;
  span : Span.t option;
}

type collector = { mutable refusals_reversed : t list }

let collector () = { refusals_reversed = [] }

let refuse collector ~kind ~needed (node : _ Syntax.located) =
  collector.refusals_reversed <-
    { kind; needed; roc_kind = node.roc_kind; node_id = node.id; span = node.span }
    :: collector.refusals_reversed

let all collector = List.rev collector.refusals_reversed

(* The report: each kind with its count and what it needs, most frequent
   first, then each refusal's place and the Roc line it starts on. *)
let print_report ~file_name ~source_lines refusals =
  let line_text n =
    if n >= 1 && n <= Array.length source_lines then String.trim source_lines.(n - 1) else ""
  in
  let kinds = List.sort_uniq compare (List.map (fun r -> (r.kind, r.needed)) refusals) in
  let counted =
    List.map (fun (kind, needed) -> (kind, needed, List.filter (fun r -> r.kind = kind) refusals)) kinds
  in
  let by_count =
    List.stable_sort (fun (_, _, a) (_, _, b) -> compare (List.length b) (List.length a)) counted
  in
  Printf.printf "refusals in %s: %d in %d kinds\n" file_name (List.length refusals) (List.length by_count);
  List.iter
    (fun (kind, needed, instances) ->
      Printf.printf "\n%4d  %s\n      needs: %s\n" (List.length instances) kind needed;
      List.iter
        (fun r ->
          match r.span with
          | Some span ->
            Printf.printf "      %s:%s %s: %s\n" file_name (Span.to_string span) r.roc_kind
              (line_text span.start.line)
          | None -> Printf.printf "      %s: node %d (no span) %s\n" file_name r.node_id r.roc_kind)
        instances)
    by_count
