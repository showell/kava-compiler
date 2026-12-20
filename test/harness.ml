let failures = ref 0
let checks = ref 0
let is_counted_out : bool ref = ref false

let counted what =
  if !is_counted_out then failwith ("harness: the case \"" ^ what ^ "\" runs after finish, which has counted the cases: move finish to the file's end");
  incr checks

let check what ok =
  counted what;
  if not ok then begin
    incr failures;
    Printf.printf "FAIL %s\n" what
  end

let same what got expected =
  counted what;
  if got <> expected then begin
    incr failures;
    Printf.printf "FAIL %s\n  got      %S\n  expected %S\n" what got expected
  end

let finish label =
  is_counted_out := true;
  Printf.printf "%s: %d of %d cases\n" label (!checks - !failures) !checks;
  if !failures > 0 || !checks = 0 then exit 1
