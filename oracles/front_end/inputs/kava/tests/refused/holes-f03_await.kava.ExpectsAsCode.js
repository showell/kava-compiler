const XS        = [];
async function u() {
  const a = await XS;
  a[0] = "s";
  a.length = 9;
}
u().then(() => print_line(`${XS.length}`));
