(* A number's text as JavaScript's Number#toString writes it (number_text.ml). *)

(* A number's significant digits, no leading or trailing zeros, and where
   the decimal point falls among them: the value is 0.digits × 10^point. *)
type digits = { digits : string; point : int }

(* The significant digits of a positive, finite number. *)
val significant_digits : float -> digits

(* The number's text: `NaN`, `Infinity`, digits laid out by JavaScript's
   rules, a `-` before a negative one. *)
val number_text : float -> string
