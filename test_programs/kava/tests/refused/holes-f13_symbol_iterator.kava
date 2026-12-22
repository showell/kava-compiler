const XS: i64[] = [];
function u() {
  const it = {
    [Symbol.iterator]() {
      return [XS][Symbol.iterator]();
    },
  };
  for (const a of it) a.length = 9;
}
u();
print_line(`${XS.length}`);
