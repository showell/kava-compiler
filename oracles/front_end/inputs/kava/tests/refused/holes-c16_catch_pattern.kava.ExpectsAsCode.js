const XS        = [];
function u() {
  try {
    throw { a: XS };
  } catch ({ a }) {
    a.length = 9;
  }
}
u();
print_line(`${XS.length}`);
