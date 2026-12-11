(* Generated from kava/roc/KavaCoercions.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc

type argument_rule = Index | Text | Number | Scalar | Convertible | Passed

type conversion = Concatenated | Arithmetic | Signed | Argument of argument_rule | Slot | Compared | Key | Joined

type builtin_call = Of_array of Rstr.t | Of_text of Rstr.t | Of_global of Rstr.t | Of_math of Rstr.t

type builtin_signature = argument_rule Rlist.t

type evidence = Shaped of Kava_types.shape | Literal | A_function | Unproved

type operand = { evidence : evidence; text : (Rstr.t) }

type spelling = Spelled of Rstr.t | Unspelled

type call_given = { count : int; spread : bool; receiver : spelling }


