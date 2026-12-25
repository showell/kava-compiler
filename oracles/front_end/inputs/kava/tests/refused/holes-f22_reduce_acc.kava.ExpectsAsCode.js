const XS: i64[] = [1];
const YS: i64[] = [];
function u() {
  XS.reduce((acc, v) => {
    acc.length = 9;
    return acc;
  }, YS);
}
u();
print_line(`${YS.length}`);
