// refused: the program without its additions is not in the JavaScript subset: unsupported: tagged templates (line 8, column 13)
const XS        = [];
function tag(strings, a) {
  a.length = 9;
  return "";
}
function u() {
  return tag`${XS}`;
}
u();
print_line(`${XS.length}`);
