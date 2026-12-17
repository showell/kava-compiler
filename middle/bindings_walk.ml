(* The bindings walk. Roc oracle: KavaBindings.of and its walk. Its working
   state is one mutable record; its order is the Roc's, task by task: a
   node's own records are made where the Roc's are, before or after the
   walks of its parts. *)

open Bindings_facts

(* A write as the walk is given it: a value's; one write a value, each in
   order (a `for ... of` item over an array written out, given each of its
   items); or none (a declaration with no value, a parameter, a `catch`'s
   binding: Bare in the Roc). *)
type write = Writes of assigned | Each of assigned list | Bare

type state = {
  origins : origin option array;
  writes : assigned list array;  (* each newest first, until the end *)
  scopes : scope_kind option array;
  names : (int, Binding.t) Hashtbl.t;
  mutable declared_functions : function_declared list;
  mutable defaults : defaulted list;  (* newest first, as each list below *)
  mutable math_uses : math_use list;
  mutable builtin_calls : builtin_call list;
  mutable member_writes : member_write list;
  mutable search_names : position list;
  mutable written_methods : Names.t;
  mutable reflective_uses : reflective_use list;
  (* The place of the pattern the walk is in: a declarator's, a function's,
     a loop's, a `catch`'s or a destructuring's, where a refused default or
     a written member with no place of its own is placed. Set where the
     Roc sets it; only a function's end restores it. *)
  mutable pattern_position : position;
}

(* A step of the walk: a node, or an action at its place in the order. *)
type task = Expression of Ast.expression | Statement of Ast.statement | Action of (unit -> unit)

let binding_index (slot : Ast.slot) = match slot with Local { binding; _ } -> Some (Binding.to_int binding) | Unresolved | Global _ | Undeclared -> None

(* A Written name occurrence placed at its binding, as the Roc's
   place_name places it; a global's, and a Desugared one, are not. *)
let name_placed st (slot : Ast.slot) (position : position) =
  match (slot, position.origin) with
  | Local { binding; _ }, Written -> Hashtbl.replace st.names position.offset binding
  | (Unresolved | Global _ | Undeclared), _ | Local _, Desugared -> ()

let record_write st (slot : Ast.slot) (write : write) =
  match (binding_index slot, write) with
  | Some index, Writes assigned -> st.writes.(index) <- assigned :: st.writes.(index)
  | Some index, Each listed -> st.writes.(index) <- List.rev_append listed st.writes.(index)
  | Some _, Bare | None, _ -> ()

(* The names a scope of [kind] declares are its locals, each at [base]
   plus its index; a parameter or a declared function is marked so after. *)
let locals_declared st kind base (names : string list) =
  List.iteri
    (fun index _ ->
      let at = Binding.to_int (Binding.nth base index) in
      st.origins.(at) <- Some Local;
      st.scopes.(at) <- Some kind)
    names

let scope_declared st kind (scope : Ast.scope option) = match scope with Some declared -> locals_declared st kind declared.base declared.names | None -> ()

(* A method call's receiver, by what is written. *)
let method_receiver (receiver : Ast.expression) =
  match receiver with
  | Array_lit _ -> Array_written
  | Text _ | Template _ -> Text_written
  | Name (_, Local { binding; _ }, _) -> Of_variable binding
  | _ -> Unread

let is_global (slot : Ast.slot) : bool = match slot with Global _ | Undeclared -> true | Local _ | Unresolved -> false

(* The place of the first name a pattern binds or writes, if any. *)
let rec first_place (pattern : Ast.pattern) : position option =
  let rest_place rest = match rest with Some inner -> first_place inner | None -> None in
  match pattern with
  | Leaf (To_name (_, _, position)) -> Some position
  | Leaf (To_member _ | To_index _) -> None
  | Array_pattern (items, rest) -> (
    match List.find_map (fun (item : Ast.array_item) -> match item with Item inner -> first_place inner.pattern | Hole -> None) items with
    | Some position -> Some position
    | None -> rest_place rest)
  | Object_pattern (properties, rest) -> (
    match List.find_map (fun (property : Ast.property_pattern) -> first_place property.value.pattern) properties with
    | Some position -> Some position
    | None -> rest_place rest)

(* Whether a pattern's default is one kava takes: nothing, or a literal. *)
let is_literal_default (default : Ast.expression option) : bool =
  match default with
  | None | Some (Number _ | Text _ | Boolean _ | Null | Undefined | Unary { operator = Negate; operand = Number _; _ }) -> true
  | Some _ -> false

(* A key known before the run: a string, or a template with no
   substitutions. *)
let constant_key (key : Ast.expression) : string option = match key with Text named | Template ([ named ], [], _) -> Some named | _ -> None

(* Each class's name by its constructor's function number, from the class
   table (F8), built once. *)
let class_names_by_constructor (classes : Class_desugaring.class_table) : (Ast.function_number, string) Hashtbl.t =
  let named = Hashtbl.create (max 1 (Class_desugaring.Offset_map.cardinal classes)) in
  Class_desugaring.Offset_map.iter (fun _ (entry : Class_desugaring.class_entry) -> Hashtbl.replace named entry.constructor_number entry.class_name) classes;
  named

let facts (resolved : Resolve.resolved_program) =
  let count = resolved.binding_count in
  let constructed_classes = class_names_by_constructor resolved.classes in
  let start : position = { line = 1; column = 1; offset = 0; origin = Written } in
  let st =
    { origins = Array.make count None; writes = Array.make count []; scopes = Array.make count None; names = Hashtbl.create 64; declared_functions = [];
      defaults = []; math_uses = []; builtin_calls = []; member_writes = []; search_names = []; written_methods = Names.empty; reflective_uses = [];
      pattern_position = start }
  in
  let tasks = Stack.create () in
  (* [listed] to be walked next, in order. *)
  let next listed = List.iter (fun task -> Stack.push task tasks) (List.rev listed) in
  let expressions listed = Long_lists.map (fun e -> Expression e) listed in
  let elements (listed : Ast.element list) = Long_lists.map (fun (element : Ast.element) -> match element with Single e | Spread (e, _) -> Expression e) listed in
  let statements listed = Long_lists.map (fun s -> Statement s) listed in
  (* A use of a global a rule judges: `Math` used other than as a member
     read, and every use of `indexOfFrom`. *)
  let globals_met name (slot : Ast.slot) position =
    match (name, slot) with
    | "Math", Global _ -> st.math_uses <- { position; reading = Other } :: st.math_uses
    | "indexOfFrom", (Global _ | Undeclared) -> st.search_names <- position :: st.search_names
    | _ -> ()
  in
  (* The spellings past the builtins' rules: a member key `__proto__` on
     any receiver; a member of the global `Object` its allow-list doesn't
     hold, read, written or destructured; and the names `globalThis`,
     `Reflect` and `Function`, read, written or declared, global or local
     alike, since a reader can't tell a local `globalThis.Array` from the
     global. *)
  let reflective position reached = st.reflective_uses <- { position; reached } :: st.reflective_uses in
  let object_key key position =
    if key = "assign" then reflective position Object_assign
    else if not (List.mem key Builtin_table.object_members) then reflective position (Object_member key)
  in
  let member_key (receiver : Ast.expression) key position =
    if key = "__proto__" then reflective position Prototype_key
    else match receiver with Name ("Object", slot, _) when is_global slot -> object_key key position | _ -> ()
  in
  let name_met name position =
    match name with
    | "globalThis" -> reflective position Global_object
    | "Reflect" -> reflective position Reflect_object
    | "Function" -> reflective position Function_maker
    | _ -> ()
  in
  (* A destructuring of the global `Object` reads each key it names. *)
  let object_destructured (bound : Ast.pattern) (value : Ast.expression) =
    match (bound, value) with
    | Object_pattern (properties, _), Name ("Object", slot, _) when is_global slot ->
      List.iter
        (fun (property : Ast.property_pattern) ->
          object_key property.key (match first_place property.value.pattern with Some position -> position | None -> st.pattern_position))
        properties
    | _ -> ()
  in
  let builtin_called (callee : Ast.expression) (arguments : Ast.element list) position =
    let named =
      match callee with
      | Member { receiver = Name ("Math", Global _, _); key; position = member_position; _ } -> Some (Math_named key, member_position)
      | Member { receiver = Name (_, (Global _ | Undeclared), _); _ } -> None
      | Member { receiver; key; position = member_position; _ } | Optional_member { receiver; key; position = member_position; _ } ->
        Some (Method_named { method_name = key; receiver = method_receiver receiver; spelled = Coercions.receiver_spelled receiver }, member_position)
      | Name (name, (Global _ | Undeclared), name_position) -> Some (Global_named name, name_position)
      | _ -> None
    in
    match named with
    | Some (callee, callee_position) ->
      let has_spread : bool = List.exists (fun (argument : Ast.element) -> match argument with Spread _ -> true | Single _ -> false) arguments in
      st.builtin_calls <- { position; callee_position; callee; argument_count = List.length arguments; has_spread } :: st.builtin_calls
    | None -> ()
  in
  (* A property write recorded, when it is one: to a global's prototype, to
     a member of a global whose members are builtins (a local of its name
     is no global), or to a named property of a receiver whose kind may be
     known. *)
  let member_written (aimed : Ast.target) position =
    let key, receiver =
      match aimed with
      | To_member (receiver, named) -> (Some named, receiver)
      | To_index { receiver; key; _ } -> (constant_key key, receiver)
      | To_name _ -> invalid_arg "Bindings_walk.member_written: a name is no member; the walk records a name's write"
    in
    let written =
      match (receiver, key) with
      | Member { receiver = Name (name, slot, _); key = "prototype"; _ }, _ when is_global slot -> Some (Of_prototype name)
      | Name (name, slot, _), Some "prototype" when is_global slot -> Some (Of_prototype name)
      | Name (name, slot, _), key when is_global slot && Builtin_table.is_builtin_global name -> Some (Of_builtin_global { name; key })
      | _, Some named -> ( match method_receiver receiver with Unread -> None | receiver -> Some (Property_of { key = named; receiver }))
      | _, None -> None
    in
    match written with Some written -> st.member_writes <- { position; written } :: st.member_writes | None -> ()
  in
  (* A target an assignment or an update writes, at [position]. *)
  let target (aimed : Ast.target) (write : write) position =
    match aimed with
    | To_name (name, slot, name_position) -> name_met name name_position; name_placed st slot name_position; record_write st slot write
    | To_member (receiver, named) -> member_key receiver named position; member_written aimed position; next [ Expression receiver ]
    | To_index { receiver; key; _ } ->
      (match constant_key key with Some named -> member_key receiver named position | None -> ());
      member_written aimed position;
      next [ Expression receiver; Expression key ]
  in
  let pattern_default (pattern : Ast.pattern) (default : Ast.expression option) =
    if not (is_literal_default default) then
      let position = match first_place pattern with Some position -> position | None -> st.pattern_position in
      st.defaults <- { position; owner = Pattern_default } :: st.defaults
  in
  (* A pattern's walk, each name it binds or writes given [write]. *)
  let rec pattern (bound : Ast.pattern) (write : write) =
    match bound with
    | Leaf (To_name (name, slot, name_position)) -> name_met name name_position; name_placed st slot name_position; record_write st slot write
    | Leaf ((To_member (receiver, _) | To_index { receiver; _ }) as aimed) ->
      let position = st.pattern_position in
      (match aimed with
       | To_member (_, named) -> member_key receiver named position
       | To_index { key; _ } -> (match constant_key key with Some named -> member_key receiver named position | None -> ())
       | To_name _ -> ());
      member_written aimed position;
      next (Expression receiver :: (match aimed with To_index { key; _ } -> [ Expression key ] | _ -> []))
    | Array_pattern (items, rest) ->
      let parts = Long_lists.concat_map (fun (item : Ast.array_item) -> match item with Hole -> [] | Item inner -> defaulted_tasks inner write) items in
      next (Long_lists.append parts (rest_tasks rest write))
    | Object_pattern (properties, rest) ->
      List.iter
        (fun (property : Ast.property_pattern) ->
          if property.key = "__proto__" then
            reflective (match first_place property.value.pattern with Some position -> position | None -> st.pattern_position) Prototype_key)
        properties;
      let parts = Long_lists.concat_map (fun (property : Ast.property_pattern) -> defaulted_tasks property.value write) properties in
      next (Long_lists.append parts (rest_tasks rest write))
  and rest_tasks rest write = match rest with Some inner -> [ Action (fun () -> pattern inner write) ] | None -> []
  (* An item's pattern, then its default recorded, then the default walked. *)
  and defaulted_tasks (item : Ast.defaulted_pattern) write =
    let walked = match item.default with Some default -> [ Expression default ] | None -> [] in
    Action (fun () -> pattern item.pattern write) :: Action (fun () -> pattern_default item.pattern item.default) :: walked
  in
  (* A function's walk; [constructed] names the class whose constructor it
     is, so its own parameters' unnamed defaults are the constructor's. *)
  let function_walk ~(name : string option) ?(constructed : string option) (definition : _ Ast.function_shape) =
    let outer_position = st.pattern_position in
    (* A function's own name is no binding here: a method's is a property
       key, and a named function expression's self-name is declared by the
       parser's wrapper, walked as a declarator. A declaration's is met at
       the statement. *)
    (match definition.parameters.binding with
     | Plain -> List.iter (fun (bound : Ast.parameter_name) -> name_met bound.name bound.position) definition.parameters.names
     | Patterned _ -> ());
    locals_declared st Function_scope definition.base definition.locals;
    List.iteri (fun index _ -> st.origins.(Binding.to_int (Binding.nth definition.base index)) <- Some Parameter) definition.parameters.names;
    let parameters =
      match definition.parameters.binding with
      | Plain -> []
      | Patterned { items; rest } ->
        let item_tasks (item : Ast.defaulted_pattern) =
          [ Action (fun () -> pattern item.pattern Bare);
            Action
              (fun () ->
                match item.default with
                | None -> ()
                | Some _ ->
                  let position = match first_place item.pattern with Some position -> position | None -> definition.position in
                  let parameter = match item.pattern with Leaf (To_name (name, _, _)) -> Some name | _ -> None in
                  let function_name =
                    match (name, constructed) with
                    | Some named, _ when named <> "" -> Named named
                    | _, Some class_name -> Constructor_of class_name
                    | _ -> Unnamed
                  in
                  st.defaults <- { position; owner = Parameter_default { function_name; parameter } } :: st.defaults) ]
        in
        Action (fun () -> st.pattern_position <- definition.position) :: Long_lists.append (Long_lists.concat_map item_tasks items) (rest_tasks rest Bare)
    in
    next (Long_lists.append parameters (Long_lists.append (statements definition.statements) [ Action (fun () -> st.pattern_position <- outer_position) ]))
  in
  let expression (e : Ast.expression) =
    match e with
    | Number _ | Text _ | Boolean _ | Null | Undefined -> ()
    | Template (_, parts, _) -> next (expressions parts)
    | Name (name, slot, position) -> name_met name position; name_placed st slot position; globals_met name slot position
    | Array_lit (items, _) -> next (elements items)
    | Object_lit (parts, _) ->
      next
        (Long_lists.map
              (fun (part : Ast.object_part) ->
                match part with
                | Field { key; value } ->
                  Action
                    (fun () ->
                      (* A field has no place of its own: a shorthand's is its
                         name's, a method's its function's (the parser refuses
                         `__proto__:` itself). *)
                      (if key = "__proto__" then
                         match value with
                         | Name (_, _, position) -> reflective position Prototype_key
                         | Function definition -> reflective definition.position Prototype_key
                         | _ -> ());
                      (match value with Function _ -> st.written_methods <- Names.add key st.written_methods | _ -> ());
                      next [ Expression value ])
                | Object_spread (source, _) -> Expression source)
              parts)
    | Unary { operand; _ } -> next [ Expression operand ]
    | Binary { left; right; _ } | Logical (_, left, right) | Instance_of (left, right, _, _) -> next [ Expression left; Expression right ]
    | Conditional (test, yes, no) -> next [ Expression test; Expression yes; Expression no ]
    | Assign { target = aimed; operator; value; position; _ } ->
      let write = match operator with Set | Logically _ -> Given value | Combine operator -> Combined { operator; position } in
      next [ Expression value; Action (fun () -> target aimed (Writes write) position) ]
    | Update { target = aimed; step; position; _ } -> target aimed (Writes (Stepped { step; position })) position
    | Member { receiver = Name ("Math", Global _, position); key; _ } -> st.math_uses <- { position; reading = Read key } :: st.math_uses
    | Member { receiver; key; position; _ } | Optional_member { receiver; key; position; _ } -> member_key receiver key position; next [ Expression receiver ]
    | Index { receiver; key; position; _ } | Optional_index { receiver; key; position; _ } ->
      (match constant_key key with Some named -> member_key receiver named position | None -> ());
      next [ Expression receiver; Expression key ]
    | Call { callee; arguments; position; _ } -> builtin_called callee arguments position; next (Expression callee :: elements arguments)
    | Optional_call { callee; arguments; _ } | New (callee, arguments, _) -> next (Expression callee :: elements arguments)
    | Chain inner -> next [ Expression inner ]
    | Function definition -> function_walk ~name:definition.name definition
    | Destructure (bound, value, position) ->
      st.pattern_position <- position;
      object_destructured bound value;
      next [ Expression value; Action (fun () -> pattern bound (Writes (Destructured position))) ]
    | Instance (_, table) -> next [ Expression table ]
  in
  let statement (s : Ast.statement) =
    match s with
    | Expression e | Return e | Throw (e, _) -> next [ Expression e ]
    | Declare (_, declarators) ->
      next
        (Long_lists.map
              (fun (declarator : Ast.declarator) ->
                Action
                  (fun () ->
                    st.pattern_position <- declarator.position;
                    (* A class's constructor, the function the class table
                       names by its number: its own parameters' defaults are
                       named for the class, and no function's written inside
                       it (the Roc names every unnamed default met in the
                       declarator, KavaBindings.constructor_named, a
                       callback's too). *)
                    let value_walked value =
                      match value with
                      | Ast.Function definition -> (
                        match Hashtbl.find_opt constructed_classes definition.number with
                        | Some class_name -> Action (fun () -> function_walk ~name:definition.name ~constructed:class_name definition)
                        | None -> Expression value)
                      | _ -> Expression value
                    in
                    let bound =
                      match (declarator.pattern, declarator.init) with
                      | Leaf _, Some value -> [ value_walked value; Action (fun () -> pattern declarator.pattern (Writes (Given value))) ]
                      | _, Some value ->
                        object_destructured declarator.pattern value;
                        [ Expression value; Action (fun () -> pattern declarator.pattern (Writes (Destructured declarator.position))) ]
                      | _, None -> [ Action (fun () -> pattern declarator.pattern Bare) ]
                    in
                    next bound))
              declarators)
    | Function_declaration { definition; slot } ->
      name_met definition.name definition.position;
      (match binding_index slot with Some index -> st.origins.(index) <- Some Declared_function | None -> ());
      let binding = match slot with Local { binding; _ } -> Some binding | Unresolved | Global _ | Undeclared -> None in
      st.declared_functions <- { name = definition.name; position = definition.position; binding } :: st.declared_functions;
      function_walk ~name:(Some definition.name) definition
    | If (test, yes, no) -> next [ Expression test; Statement yes; Statement no ]
    | While loop -> next [ Expression loop.test; Statement loop.body ]
    | For loop ->
      locals_declared st Block_scope loop.base loop.names;
      let optional made = function Some e -> [ made e ] | None -> [] in
      next (Statement loop.init :: Long_lists.append (optional (fun e -> Expression e) loop.test) (Long_lists.append (optional (fun e -> Expression e) loop.update) [ Statement loop.body ]))
    | For_of loop ->
      locals_declared st Block_scope loop.base loop.names;
      (* An item of an array written out is given each of its items in
         turn, so its kind is theirs, not the array's (the Roc gives it the
         array itself, KavaBindings.roc:1698, so an item of `[1, 2]` was an
         array); a spread's items are unread. Any other item is an item of
         the array walked. *)
      let write =
        match (loop.pattern, loop.iterable) with
        | Leaf _, Array_lit (items, _) ->
          Each (Long_lists.map (fun (item : Ast.element) -> match item with Single value -> Given value | Spread _ -> Item_of loop.position) items)
        | _ -> Writes (Item_of loop.position)
      in
      next
        [ Expression loop.iterable;
          Action (fun () -> st.pattern_position <- loop.position; pattern loop.pattern write);
          Statement loop.body ]
    | Block_statement b -> scope_declared st Block_scope b.scope; next (statements b.statements)
    | Try t ->
      let handler =
        match t.handler with
        | Some clause ->
          let bound_names = [ Action (fun () -> scope_declared st Block_scope (Option.map snd clause.bound); scope_declared st Block_scope clause.body.scope) ] in
          let bound = match clause.bound with Some (bound, _) -> [ Action (fun () -> st.pattern_position <- clause.position; pattern bound Bare) ] | None -> [] in
          Long_lists.append bound_names (Long_lists.append bound (statements clause.body.statements))
        | None -> []
      in
      let blocked (b : Ast.block) = Action (fun () -> scope_declared st Block_scope b.scope) :: statements b.statements in
      let finalizer = match t.finalizer with Some final_block -> blocked final_block | None -> [] in
      next (Long_lists.append (blocked t.block) (Long_lists.append handler finalizer))
    | Switch s ->
      scope_declared st Block_scope s.scope;
      next
        (Expression s.discriminant
        :: Long_lists.concat_map (fun (c : Ast.case) -> Long_lists.append (match c.test with Some test -> [ Expression test ] | None -> []) (statements c.statements)) s.cases)
    | Labelled (_, inner) -> next [ Statement inner ]
    | Break _ | Continue _ | Empty -> ()
  in
  scope_declared st Program_scope resolved.tree.scope;
  next (statements resolved.tree.statements);
  while not (Stack.is_empty tasks) do
    match Stack.pop tasks with Expression e -> expression e | Statement s -> statement s | Action act -> act ()
  done;
  { variables = variables_copied st.origins (Array.map List.rev st.writes) st.scopes; defaults = List.rev st.defaults; math_uses = List.rev st.math_uses;
    builtin_calls = List.rev st.builtin_calls; member_writes = List.rev st.member_writes; search_names = List.rev st.search_names;
    written_methods = st.written_methods; reflective_uses = List.rev st.reflective_uses; names = names_copied st.names;
    declared_functions = List.rev st.declared_functions }
