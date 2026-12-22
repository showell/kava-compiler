const XS        = [1];
const YS        = [];
function u() {
  XS.reduce((acc, v) => {
    acc.length = 9;
    return acc;
  }, YS);
}
u();
print_line(`${YS.length}`);
