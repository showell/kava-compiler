// refused: the program without its additions is not in the JavaScript subset: unsupported: async functions (line 3, column 1)
const XS        = [];
async function u() {
  const a = await XS;
  a[0] = "s";
  a.length = 9;
}
u().then(() => print_line(`${XS.length}`));
