const XS: i64[] = [];
const f = (a = XS) => {
  a.length = 9;
};
f();
print_line(`${XS.length}`);
