let failures = ref 0
let checks = ref 0

let check what ok =
  incr checks;
  if not ok then begin
    incr failures;
    Printf.printf "FAIL %s\n" what
  end

let same what got expected =
  incr checks;
  if got <> expected then begin
    incr failures;
    Printf.printf "FAIL %s\n  got      %S\n  expected %S\n" what got expected
  end

let finish label =
  Printf.printf "%s: %d of %d cases\n" label (!checks - !failures) !checks;
  if !failures > 0 then exit 1
