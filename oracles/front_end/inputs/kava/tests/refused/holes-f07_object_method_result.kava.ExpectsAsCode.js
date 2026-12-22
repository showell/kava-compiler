const XS        = [];
function u() {
  const o = {
    f() {
      return XS;
    },
  };
  o.f().length = 9;
}
u();
print_line(`${XS.length}`);
