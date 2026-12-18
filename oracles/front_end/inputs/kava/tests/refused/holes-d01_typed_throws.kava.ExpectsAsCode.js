// refused: type: `throw` is refused in typed KavaScript, since a typed program catches nothing: return a value that says what went wrong, or let a trap stop the program (line 4, column 3)
const XS        = [];
function t()       {
  throw XS;
}
function u() {
  try {
    t();
  } catch (e) {
    e.length = 9;
  }
}
u();
print_line(`${XS.length}`);
