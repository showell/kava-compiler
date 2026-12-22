const XS        = [];
function u() {
  const m = new Map();
  m.set("a", XS);
  m.get("a")[3] = 1;
}
u();
print_line(`${XS.length}`);
