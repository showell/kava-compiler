(* Reading a written type from the tokens. Roc oracle: KavaTypes.shape_at
   and the readers under it (kava/roc/KavaTypes.roc):

     type    := [own | lent] primary ("[" "]")*
     primary := number | i32 | i64 | string | boolean | bigint
              | Map "<" key "," type ">" | Set "<" key ">"
              | Name | "{" [field ("," field)* [","]] "}" | "(" type ")"
     field   := Name ":" type
     key     := string | i32 | i64 *)

(* A type read, and the index of the token after it. *)
type reading = { shape : Kava_types.shape; next : Tokens.index }

(* Why a type can't be read, at the token [at] (End at or past the end).
   The reader refuses with it at that token (its refuse_at), and the arrow
   test drops it. *)
type fault = { at : Tokens.index; why : string }

(* The type that starts at the token [at]. *)
val shape_at : Tokens.t -> Tokens.index -> (reading, fault) result
