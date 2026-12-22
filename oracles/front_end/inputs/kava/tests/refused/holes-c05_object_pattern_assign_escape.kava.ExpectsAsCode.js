const XS        = [];
function u() {
  let a;
  ({ a } = { a: XS });
  a[3] = 1;
}
u();
print_line(`${XS.length}`);
