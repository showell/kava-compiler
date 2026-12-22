// A known array's builtin method may not be replaced: a call of `slice`
// means what kava's table says.
const xs = [1, 2];
xs.slice = function (a) {
  return a;
};
print_line(`${xs.slice(1)}`);
