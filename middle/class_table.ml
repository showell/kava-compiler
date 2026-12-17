(* What typing knows of a program's classes. Roc oracle: KavaClasses. *)

type position = Lexer.source_position

type method_place = { method_name : string; position : position }

type class_facts = {
  class_name : string;
  parent_name : string option;
  fields : (string * Kava_types.shape) list;
  methods : method_place list;
  constructor_position : position;
  is_typed : bool;
}

type declared_field = { owner : string; field_name : string; shape : Kava_types.shape }

module String_map = Map.Make (String)

(* A class's members and its ancestors', the nearest of each name kept. *)
type members = { field_types : Kava_types.shape String_map.t; method_places : method_place String_map.t }

type t = {
  in_order : class_facts list;
  by_name : (string, class_facts) Hashtbl.t;
  members : (string, members) Hashtbl.t;
  typed_members : (string, unit) Hashtbl.t;
}

let empty_members = { field_types = String_map.empty; method_places = String_map.empty }

(* A list's entries by name, the first of each name kept. *)
let first_by_name name_of_entry value_of_entry entries =
  List.fold_left (fun map entry -> let key = name_of_entry entry in if String_map.mem key map then map else String_map.add key (value_of_entry entry) map) String_map.empty entries

(* Each class's members, flattened once: a class's own over its parent's,
   each class after its ancestors. The walk up a chain stops at a class
   already flattened, at a parent the table doesn't hold, or at a class met
   twice on one walk (a cycle, which `extends` can't write), so each class
   is flattened once and no walk is longer than the classes. *)
let flattened (by_name : (string, class_facts) Hashtbl.t) classes =
  let members = Hashtbl.create (max 1 (List.length classes)) in
  let flatten (facts : class_facts) =
    let parents_members = match facts.parent_name with Some parent -> Option.value (Hashtbl.find_opt members parent) ~default:empty_members | None -> empty_members in
    let own_fields = first_by_name fst snd facts.fields in
    let own_methods = first_by_name (fun (place : method_place) -> place.method_name) Fun.id facts.methods in
    let nearest _ own _ = Some own in
    Hashtbl.replace members facts.class_name
      { field_types = String_map.union nearest own_fields parents_members.field_types;
        method_places = String_map.union nearest own_methods parents_members.method_places }
  in
  List.iter
    (fun (facts : class_facts) ->
      let met = Hashtbl.create 8 in
      let rec unflattened (at : class_facts) chain =
        if Hashtbl.mem members at.class_name || Hashtbl.mem met at.class_name then chain
        else begin
          Hashtbl.replace met at.class_name ();
          let chain = at :: chain in
          match Option.bind at.parent_name (Hashtbl.find_opt by_name) with Some parent -> unflattened parent chain | None -> chain
        end
      in
      List.iter flatten (unflattened facts []))
    classes;
  members

let indexed classes =
  let by_name = Hashtbl.create (max 1 (List.length classes)) in
  List.iter
    (fun (facts : class_facts) ->
      if Hashtbl.mem by_name facts.class_name then invalid_arg (Printf.sprintf "Class_table.indexed: two classes named `%s`" facts.class_name);
      Hashtbl.replace by_name facts.class_name facts)
    classes;
  let typed_members = Hashtbl.create 16 in
  List.iter
    (fun (facts : class_facts) ->
      if facts.is_typed then begin
        List.iter (fun (field_name, _) -> Hashtbl.replace typed_members field_name ()) facts.fields;
        List.iter (fun (place : method_place) -> Hashtbl.replace typed_members place.method_name ()) facts.methods
      end)
    classes;
  { in_order = classes; by_name; members = flattened by_name classes; typed_members }

(* Each function's position by its number, for the functions a top-level
   class declarator holds: its value (the constructor, the maker, a static
   method) or its methods table's values. *)
let class_functions (declarators : Ast.declarator list) positions =
  let add (definition : Ast.function_definition) = Hashtbl.replace positions definition.number definition.position in
  List.iter
    (fun (declarator : Ast.declarator) ->
      match declarator.init with
      | Some (Function definition) -> add definition
      | Some (Object_lit (parts, _)) -> List.iter (fun (part : Ast.object_part) -> match part with Field { value = Function definition; _ } -> add definition | _ -> ()) parts
      | _ -> ())
    declarators

(* The roots of the classes' parent edges: each class's representative,
   one per connected lineage (a union-find over names). *)
let lineage_root roots name =
  let rec root name = match Hashtbl.find_opt roots name with Some parent when parent <> name -> root parent | _ -> name in
  let top = root name in
  (* Every name on the way points at the root after: each later walk from
     them is one step (path compression). *)
  let rec compressed name =
    match Hashtbl.find_opt roots name with
    | Some parent when parent <> top && parent <> name ->
      Hashtbl.replace roots name top;
      compressed parent
    | _ -> ()
  in
  compressed name;
  top

let table (tree : Ast.program) (classes : Class_desugaring.class_table) ~fields ~mentioned ~signed =
  (* The top-level classes, in written order, by their keywords' offsets. *)
  let positions = Hashtbl.create 16 in
  let keys_met = Hashtbl.create 16 in
  let keys_newest_first =
    List.fold_left
      (fun keys (statement : Ast.statement) ->
        match statement with
        | Declare (_, declarators) ->
          let class_declarators =
            List.filter
              (fun (declarator : Ast.declarator) -> declarator.position.origin = Lexer.Desugared && Class_desugaring.Offset_map.mem declarator.position.offset classes)
              declarators
          in
          class_functions class_declarators positions;
          List.fold_left (fun keys (declarator : Ast.declarator) -> let key = declarator.position.offset in
              if Hashtbl.mem keys_met key then keys
              else begin
                Hashtbl.replace keys_met key ();
                key :: keys
              end) keys class_declarators
        | _ -> keys)
      [] tree.statements
  in
  let position_numbered number =
    match Hashtbl.find_opt positions number with
    | Some position -> position
    | None -> invalid_arg (Printf.sprintf "Class_table.table: function %d of a class is in none of its declarators" number)
  in
  let own_fields = Hashtbl.create 16 in
  List.iter (fun field -> Hashtbl.replace own_fields field.owner ((field.field_name, field.shape) :: Option.value (Hashtbl.find_opt own_fields field.owner) ~default:[])) fields;
  let named = Hashtbl.create 16 in
  List.iter (fun class_name -> Hashtbl.replace named class_name ()) mentioned;
  let signs = Hashtbl.create 16 in
  List.iter (fun offset -> Hashtbl.replace signs offset ()) signed;
  let is_signed (position : position) : bool = position.origin = Lexer.Written && Hashtbl.mem signs position.offset in
  let read =
    List.rev_map
      (fun key ->
        let entry = Class_desugaring.Offset_map.find key classes in
        let methods =
          List.filter_map
            (fun (own : Class_desugaring.class_method) -> if own.is_static then None else Some { method_name = own.method_name; position = position_numbered own.method_number })
            entry.own_methods
        in
        let constructor_position = position_numbered entry.constructor_number in
        let fields = List.rev (Option.value (Hashtbl.find_opt own_fields entry.class_name) ~default:[]) in
        let is_typed : bool =
          fields <> [] || Hashtbl.mem named entry.class_name || is_signed constructor_position
          || List.exists (fun (place : method_place) -> is_signed place.position) methods
        in
        { class_name = entry.class_name; parent_name = entry.parent_name; fields; methods; constructor_position; is_typed })
      keys_newest_first
  in
  (* A typed class types its whole lineage, parents and children alike
     (KavaClasses.typed_along's fixed point, in one pass). *)
  let roots = Hashtbl.create 16 in
  List.iter (fun facts -> Hashtbl.replace roots facts.class_name facts.class_name) read;
  List.iter
    (fun facts ->
      match facts.parent_name with
      | Some parent when Hashtbl.mem roots parent -> Hashtbl.replace roots (lineage_root roots facts.class_name) (lineage_root roots parent)
      | _ -> ())
    read;
  let typed_roots = Hashtbl.create 16 in
  List.iter (fun facts -> if facts.is_typed then Hashtbl.replace typed_roots (lineage_root roots facts.class_name) ()) read;
  indexed (Long_lists.map (fun facts -> { facts with is_typed = Hashtbl.mem typed_roots (lineage_root roots facts.class_name) }) read)

let classes_in_order classes = classes.in_order

let class_named classes class_name = Hashtbl.find_opt classes.by_name class_name

let class_members classes class_name = Option.value (Hashtbl.find_opt classes.members class_name) ~default:empty_members

let field_type classes ~class_name name = String_map.find_opt name (class_members classes class_name).field_types

let inherited_method classes ~class_name name = String_map.find_opt name (class_members classes class_name).method_places

let descends classes ~child ~ancestor : bool =
  let limit = Hashtbl.length classes.by_name in
  let rec up at steps =
    if steps > limit then false
    else if at = ancestor then true
    else match Option.bind (class_named classes at) (fun facts -> facts.parent_name) with Some parent -> up parent (steps + 1) | None -> false
  in
  up child 0

let has_typed_member classes name : bool = Hashtbl.mem classes.typed_members name
