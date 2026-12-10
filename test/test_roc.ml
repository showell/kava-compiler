(* Tests for the support library: each builtin in docs/builtins.md, with its
   edge cases. *)

open Roc

let failures = ref 0
let checks = ref 0

let check name ok =
  incr checks;
  if not ok then begin
    incr failures;
    Printf.printf "FAIL: %s\n" name
  end

let crashes name f =
  incr checks;
  match f () with
  | _ ->
    incr failures;
    Printf.printf "FAIL (no crash): %s\n" name
  | exception Crash.Crash _ -> ()

let () =
  crashes "Crash.crash raises Crash" (fun () -> Crash.crash "a reason");
  check "past_63_bits names the gap"
    (match Crash.past_63_bits "U64.plus" with
     | _ -> false
     | exception Crash.Crash reason ->
       reason = "U64.plus: past 63 bits: not supported by the port yet");
  Printf.printf "%d of %d checks passed\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
