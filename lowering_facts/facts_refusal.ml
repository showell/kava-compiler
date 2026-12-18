exception Refused of string

let refuse what = raise (Refused what)
