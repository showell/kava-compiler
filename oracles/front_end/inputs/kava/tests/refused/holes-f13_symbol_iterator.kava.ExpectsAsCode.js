// refused: the program without its additions is not in the JavaScript subset: unsupported: computed property names (line 5, column 5)
const XS        = [];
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
