// refused: type: `throw` is refused in typed KavaScript, since a typed program catches nothing: return a value that says what went wrong, or let a trap stop the program (line 5, column 3)
// General policy: typed code has no exceptions (the campfire port, canvas/campfire/campfire.kava, uses none).
function first(xs       )      {
  for (const x of xs) return x;
  throw new Error("empty");
}
print_line(`${first([1])}`);
