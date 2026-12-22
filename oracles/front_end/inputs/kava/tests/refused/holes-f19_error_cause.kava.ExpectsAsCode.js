const XS        = [];
function u() {
  const e = new Error("x", { cause: XS });
  e.cause.length = 9;
}
u();
print_line(`${XS.length}`);
