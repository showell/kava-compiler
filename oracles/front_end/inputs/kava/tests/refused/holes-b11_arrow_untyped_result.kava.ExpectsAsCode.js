const XS: i64[] = [];
function u() {
  const f = () => XS;
  f()[3] = 1;
}
u();
print_line(`${XS.length}`);
