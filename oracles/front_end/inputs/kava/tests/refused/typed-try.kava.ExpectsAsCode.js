// refused: type: `try` is refused in typed KavaScript, since a trap can't be caught: return a value that says what went wrong, and test it where it is called (line 6, column 5)
// General policy: typed code has no exceptions (the campfire port, canvas/campfire/campfire.kava, uses none).
function add(a     , b     )      {
  try {
    return a + b;
  } catch (e) {
    return 0;
  }
}
print_line(`${add(1, 2)}`);
