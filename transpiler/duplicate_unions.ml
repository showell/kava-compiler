(* Duplicate unions (the owner's rule, 2026-12-11: "yes to merge"): a union
   a module declares with the same shape as a union an earlier module of the
   run already declares or named is that earlier type. Same shape is the same
   tags with the same payload types, compared exactly (Equality.union_owner's
   key: each payload's text, its names qualified); earlier is the run's
   module order. The later declaration is dropped and every use of it, in
   this module and every later one, written or checked, is the earlier type,
   through the cut-over identities' rewrite (cut_over_shapes.ml): the same
   machinery that makes `Ast.Where` `Lexer.TokenPlace`. kava's Roc is left as
   it is.

   The case that asked for it: KavaChecks.Parameter's `hold` union, named
   `parameter_hold`, and KavaState's `Hold` (KavaChecks doesn't import
   KavaState, so it can't name Hold). With both, Equality.resolve found two
   owners for `[InOut, Lent, Owned, Shared]` and gave none.

   Not merged: a union of a cut-over module (its OCaml is hand-owned); a
   shape several earlier unions have (no one owner); an earlier union of a
   module that imports the later one, directly or through others (the merge
   would make a cycle). *)

open Syntax

(* One merge: [merged] (`KavaState.Hold`) is [owner] (`KavaChecks.parameter_hold`). *)
type merge = { merged : string; owner : string }

let identities merges = List.map (fun m -> { Cut_over_shapes.roc_type = m.merged; cut_over_type = m.owner }) merges

(* Whether [from] imports [target], directly or through other modules. *)
let rec imports_transitively ~imports_of ?(seen = []) from target =
  let direct = imports_of from in
  List.mem target direct
  || List.exists
       (fun i -> (not (List.mem i seen)) && imports_transitively ~imports_of ~seen:(from :: seen) i target)
       direct

(* [m] with the run's merges so far applied (the earlier modules' merged
   types are their owners), then its own declared unions that an [earlier]
   union has the same shape as merged into it. [earlier] is the declared
   and named types of the modules before [m] in the run's order, their own
   merges already gone. Gives the module and the merges it added. *)
let merged ~cut_over ~imports_of ~(earlier : Equality.declared list) ~(merges_so_far : merge list) (m : roc_module) =
  let m = Cut_over_shapes.roc_module { Cut_over_shapes.empty with identities = identities merges_so_far } m in
  if List.mem m.module_name cut_over then (m, [])
  else
    let own =
      List.filter_map
        (fun (d : type_declaration) ->
          match d.definition.shape with
          | Type_tag_union tags when d.type_parameters = [] -> (
            let candidates =
              List.filter (fun (e : Equality.declared) -> not (imports_transitively ~imports_of e.module_name m.module_name)) earlier
            in
            match Equality.union_owner candidates ~module_name:m.module_name tags with
            | Equality.Owned_by owner -> Some { merged = m.module_name ^ "." ^ d.type_name; owner }
            | Equality.Ambiguous _ | Equality.Unowned -> None)
          | _ -> None)
        m.type_declarations
    in
    (Cut_over_shapes.roc_module { Cut_over_shapes.empty with identities = identities own } m, own)

(* A module's checked types with every merge applied, in place. *)
let rename_checked merges (index : Checked_types.index) =
  if merges <> [] then begin
    let shapes = { Cut_over_shapes.empty with identities = identities merges } in
    let renamed = Hashtbl.fold (fun span typed acc -> (span, typed) :: acc) index [] in
    List.iter
      (fun (span, typed) ->
        Hashtbl.replace index span
          (List.map (fun (t : Checked_types.typed) -> { t with checked = Cut_over_shapes.checked shapes t.checked }) typed))
      renamed
  end
