// refused: type: `XS` is i64[], and the object it goes in has no type, so untyped code could change it: write it with a type: `const written: <its type> = ...` (line 4, column 37)
const XS        = [];
function u() {
  const e = new Error("x", { cause: XS });
  e.cause.length = 9;
}
u();
print_line(`${XS.length}`);
