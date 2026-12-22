const XS        = [];
async function u() {
  return XS;
}
async function w() {
  const a = await u();
  a.length = 9;
  print_line(`${XS.length}`);
}
w();
