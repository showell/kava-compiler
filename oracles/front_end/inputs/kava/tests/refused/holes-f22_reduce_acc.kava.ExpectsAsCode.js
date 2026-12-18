// refused: type: `YS` is i64[], and it would be `reduce`'s accumulator, an untyped parameter, so untyped code could change it: type that value as the type it holds, or keep `YS` from it (line 8, column 6)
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
