const XS: i64[] = [];
function u() {
  let a = XS;
  const f = () => {
    a = [];
    a[5] = 1;
  };
  f();
  a.length = 9;
}
u();
print_line(`${XS.length}`);
