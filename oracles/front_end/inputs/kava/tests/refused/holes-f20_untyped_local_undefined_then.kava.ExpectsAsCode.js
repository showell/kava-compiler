const XS        = [];
function u(c) {
  let a;
  if (c) a = XS;
  a.length = 9;
}
u(true);
print_line(`${XS.length}`);
