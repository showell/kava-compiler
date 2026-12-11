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

   Only structural aliases merge, on both sides (`Hold : [...]`, or a union
   the transpiler named): a nominal or opaque type (`Hold := [...]`) is a
   type of its own in Roc, whose methods translate.ml finds by its name
   (`==`, `b.to_str()`), so merging one would send its calls to another
   type's methods.

   Not merged, besides: a union with type parameters; a union of a cut-over
   module (its OCaml is hand-owned); a shape several earlier unions have (no
   one owner); an earlier union of a module that imports the later one,
   directly or through others, as the imports stand after the merges so far
   (the merge would make a cycle); and any union of a module an earlier
   module imports (that module's written uses were read before the merge). *)

open Syntax

(* One merge: [merged] (`KavaState.Hold`) is [owner] (`KavaChecks.parameter_hold`). *)
type merge = { merged : string; owner : string }

let identities merges = List.map (fun m -> { Cut_over_shapes.roc_type = m.merged; cut_over_type = m.owner }) merges

(* The modules [from] imports, directly or through others, by [imports_of];
   each answer is kept in [memo], so one merge walks the graph once a module. *)
let imports_transitively ~memo ~imports_of from =
  match Hashtbl.find_opt memo from with
  | Some reached -> reached
  | None ->
    let seen = Hashtbl.create 16 in
    let rec visit m =
      List.iter
        (fun i ->
          if not (Hashtbl.mem seen i) then begin
            Hashtbl.replace seen i ();
            visit i
          end)
        (imports_of m)
    in
    visit from;
    let reached = Hashtbl.fold (fun m () acc -> m :: acc) seen [] in
    Hashtbl.replace memo from reached;
    reached

let is_alias (d : type_declaration) = d.type_kind = Alias

(* [m] with the run's merges so far applied (the earlier modules' merged
   types are their owners), then its own declared unions that an earlier
   union has the same shape as merged into it. [declared] is the run's
   declared and named types as they stand, every merge so far applied;
   [earlier_modules] the modules before [m] in the run's order; [imports_of]
   the import graph as it stands. Gives the module and the merges it added. *)
let merge_module ?(is_allowed = fun (_ : merge) -> true) ?(owners_seen_only = false) ~cut_over ~imports_of ~earlier_modules ~(declared : Equality.declared list) ~(merges_so_far : merge list) (m : roc_module) =
  let m = Cut_over_shapes.roc_module { Cut_over_shapes.empty with identities = identities merges_so_far } m in
  let imported_earlier = List.exists (fun e -> List.mem m.module_name (imports_of e)) earlier_modules in
  if List.mem m.module_name cut_over || imported_earlier then (m, [])
  else
    let memo = Hashtbl.create 16 in
    let candidates =
      List.filter
        (fun (e : Equality.declared) ->
          List.mem e.module_name earlier_modules
          && is_alias e.declaration
          && not (List.mem m.module_name (imports_transitively ~memo ~imports_of e.module_name))
          && ((not owners_seen_only) || List.mem e.module_name (imports_transitively ~memo ~imports_of m.module_name)))
        declared
    in
    let own =
      List.filter_map
        (fun (d : type_declaration) ->
          match d.definition.shape with
          | Type_tag_union tags when d.type_parameters = [] && is_alias d -> (
            match Equality.union_owner candidates ~module_name:m.module_name tags with
            | Equality.Owned_by owner ->
              let merge = { merged = m.module_name ^ "." ^ d.type_name; owner } in
              if is_allowed merge then Some merge else None
            | Equality.Ambiguous _ | Equality.Unowned -> None)
          | _ -> None)
        m.type_declarations
    in
    (Cut_over_shapes.roc_module { Cut_over_shapes.empty with identities = identities own } m, own)

(* [declared] with [merges] applied: a merged union gone, every written use
   of one its owner. *)
let declared_after merges (declared : Equality.declared list) =
  let shapes = { Cut_over_shapes.empty with identities = identities merges } in
  let rename = Cut_over_shapes.renamed shapes in
  List.filter_map
    (fun (d : Equality.declared) ->
      if List.exists (fun x -> x.merged = d.qualified) merges then None
      else
        Some
          { d with
            declaration =
              { d.declaration with definition = Cut_over_shapes.written ~rename ~module_name:d.module_name d.declaration.definition } })
    declared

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

(* The pass's one entry, over the run's modules in order. Each is merged
   (merge_module), then handed to [name_own] with the run's declared types
   as they stand (every merge so far applied, the earlier modules' named
   types included); [name_own] names the module's own types and gives its
   result and the declarations it added. Once every module is merged, each
   index's checked types are renamed. Gives each merged module with its
   [name_own] result, and the merges in the run's order. [is_allowed]
   says which merges the run makes, and [owners_seen_only] limits the
   owners to the modules the merged one imports, directly or through
   others (main.ml's second run: a local union on either side, an owner it
   sees, so a merge adds no import: Inspect's local `[After, Before,
   Same]` never merges into Edits', a module Inspect doesn't import). *)
let merge_run ?is_allowed ?owners_seen_only ~cut_over ~name_own (modules : (roc_module * Checked_types.index) list) =
  let current = Hashtbl.create 16 in
  List.iter (fun ((m : roc_module), _) -> Hashtbl.replace current m.module_name m) modules;
  let imports_of name = match Hashtbl.find_opt current name with Some (m : roc_module) -> m.imports | None -> [] in
  let rec go ~earlier_modules ~declared ~merges acc = function
    | [] -> (List.rev acc, merges)
    | ((m : roc_module), _) :: rest ->
      let merged_module, added = merge_module ?is_allowed ?owners_seen_only ~cut_over ~imports_of ~earlier_modules ~declared ~merges_so_far:merges m in
      Hashtbl.replace current merged_module.module_name merged_module;
      let declared = declared_after added declared in
      let result, named = name_own ~declared merged_module in
      go ~earlier_modules:(earlier_modules @ [ m.module_name ]) ~declared:(declared @ named) ~merges:(merges @ added)
        ((merged_module, result) :: acc) rest
  in
  let merged, merges =
    go ~earlier_modules:[] ~declared:(Equality.declared_types (List.map fst modules)) ~merges:[] [] modules
  in
  List.iter (fun (_, index) -> rename_checked merges index) modules;
  (merged, merges)

(* The declared types [m] sees (Equality.visible_to), and with them the
   owner of each union merged out of a module [m] imports: KavaOwnershipTypes.Hold
   is KavaChecks.parameter_hold, so KavaOwnershipScopes, which imports
   KavaOwnershipTypes but not KavaChecks, sees parameter_hold, and its
   `{ name, hold: Shared }` meets it instead of naming the shape again. *)
let visible_with_owners merges (m : roc_module) (declared : Equality.declared list) =
  let seen = Equality.visible_to m declared in
  let owners =
    List.filter_map
      (fun merge -> if List.mem (Cut_over_shapes.module_of merge.merged) m.imports then Some merge.owner else None)
      merges
  in
  seen @ List.filter (fun (d : Equality.declared) -> List.mem d.qualified owners && not (List.memq d seen)) declared
