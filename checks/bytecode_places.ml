(* Hand-written, not generated. The places the compiler's bytecode carries,
   printed in the `.places` oracles' format (this printer is its home), for the places
   compare (checks/compare_places.ml): each code's form, its declarations'
   places, each instruction's OWN place where it carries one (MakeClosure's
   is its function's), then the program's frame. Places nested in a
   payload are NOT printed: Construct's callee, Iter_start's and
   Append_spread's source, the `Written expr` origins (Destructure_items,
   Check_destructurable) and Check_destructurable's property patterns:

     code <n>[ (main)]: form <Ordinary|MakesInstances|Method>
     declaration <slot> <line>:<column>
     <pc>  <Tag> <line>:<column>
     frame Slot <n> | frame Boxed <n> | frame none

   This is what holds the bytecode's places (docs/VM.md), the bytecode
   oracle (`.dump`) having retired at the cutover's S8. *)

open Roc

let form_text : Ast.form -> string = function
  | Ordinary -> "Ordinary"
  | Makes_instances -> "MakesInstances"
  | Method -> "Method"

let where_text (at : Lexer.source_position) = Printf.sprintf "%d:%d" at.line at.column

(* An instruction's tag and place, or None for one that carries none. Every
   tag is named, so a new instruction is a decision here. *)
let instruction_place (op : Bytecode.op) : (string * Lexer.source_position) option =
  match op with
  | Push_number _ | Push_text _ | Push_boolean _ | Push_null | Push_undefined | Pop | Duplicate | Duplicate_pair | Nip | Swap | Rotate
  | Load_local _ | Store_local _ | Set_local _ | Peek_boxed _ | Set_boxed _ | New_box _ | Copy_box _ | Load_builtin _ | Refuse _ | Jump _
  | Loop _ | Jump_if_false _ | Skip_if_falsy _ | Skip_if_truthy _ | Skip_if_defined _ | Skip_if_not_undefined _ | Jump_if_same _
  | Short_if_nullish _ | New_array | Append_item | New_object | New_instance _ | Instance_of _ | Set_field _ | Iter_next _ | Item_of _
  | Items_from _ | Enter_try _ | Leave_try | Rethrow | Return | Finish ->
    None
  | Load_boxed named -> Some ("LoadBoxed", named.at)
  | Store_boxed assigned -> Some ("StoreBoxed", assigned.at)
  | Missing_name { at; _ } -> Some ("MissingName", at)
  | Throw_unready { at; _ } -> Some ("ThrowUnready", at)
  | Throw_constant at -> Some ("ThrowConstant", at)
  | Append_local { at; _ } -> Some ("AppendLocal", at)
  | Update_local { step; _ } -> Some ("UpdateLocal", step.at)
  | Update_boxed { step; _ } -> Some ("UpdateBoxed", step.at)
  | Update_fixed at -> Some ("UpdateFixed", at)
  | Update_property { step; _ } -> Some ("UpdateProperty", step.at)
  | Update_index step -> Some ("UpdateIndex", step.at)
  | Unary (_, at) -> Some ("Unary", at)
  | Binary (_, at) -> Some ("Binary", at)
  | Template_part (_, at) -> Some ("TemplatePart", at)
  | Make_array { at; _ } -> Some ("MakeArray", at)
  | Append_spread { at; _ } -> Some ("AppendSpread", at)
  | Spread_fields at -> Some ("SpreadFields", at)
  | Get_property (_, at) -> Some ("GetProperty", at)
  | Get_index at -> Some ("GetIndex", at)
  | Set_property (_, at) -> Some ("SetProperty", at)
  | Set_index at -> Some ("SetIndex", at)
  | Make_closure { definition; _ } -> Some ("MakeClosure", definition.position)
  | Call site -> Some ("Call", site.at)
  | Call_spread { at; _ } -> Some ("CallSpread", at)
  | Method_lookup (_, at) -> Some ("MethodLookup", at)
  | Call_method { site; _ } -> Some ("CallMethod", site.at)
  | Call_indexed site -> Some ("CallIndexed", site.at)
  | Call_method_spread { at; _ } -> Some ("CallMethodSpread", at)
  | Construct { at; _ } -> Some ("Construct", at)
  | Array_of_length at -> Some ("ArrayOfLength", at)
  | Iter_start { at; _ } -> Some ("IterStart", at)
  | Destructure_items { at; _ } -> Some ("DestructureItems", at)
  | Check_destructurable { at; _ } -> Some ("CheckDestructurable", at)
  | Properties_left { at; _ } -> Some ("PropertiesLeft", at)
  | Throw at -> Some ("Throw", at)

let program_text (program : Bytecode.program) : string =
  let out = Buffer.create 4096 in
  List.iteri
    (fun index (code : Bytecode.code) ->
      let name = if index = program.main then Printf.sprintf "code %d (main)" index else Printf.sprintf "code %d" index in
      Printf.bprintf out "%s: form %s\n" name (form_text code.form);
      List.iter
        (fun (declaration : Bytecode.declaration) -> Printf.bprintf out "declaration %d %s\n" declaration.slot (where_text declaration.at))
        (Rlist.to_list code.declarations);
      List.iteri
        (fun pc op ->
          match instruction_place op with
          | Some (tag, at) -> Printf.bprintf out "%d  %s %s\n" pc tag (where_text at)
          | None -> ())
        (Array.to_list code.ops))
    (Array.to_list program.codes);
  (match program.frame with
   | Some (Slot slot) -> Printf.bprintf out "frame Slot %d\n" slot
   | Some (Boxed slot) -> Printf.bprintf out "frame Boxed %d\n" slot
   | None -> Buffer.add_string out "frame none\n");
  Buffer.contents out

(* The program's places, or, as Error, the refusal's line, as js-vm
   prints it. *)
let program_places (text : string) (library : Ast.library) : (string, string) result =
  match Front_end.resolved_program text library with
  | Error (fault : Lexer.fault) ->
    Error (Printf.sprintf "js: %s (line %d, column %d)\n" fault.why fault.position.line fault.position.column)
  | Ok resolved -> (
    match Compile.program resolved.tree with
    | Ok program -> Ok (program_text program)
    | Error (Compile.Unsupported why) -> Error ("js: " ^ why ^ "\n"))
