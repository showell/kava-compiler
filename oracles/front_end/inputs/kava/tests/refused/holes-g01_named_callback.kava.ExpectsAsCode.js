function u(v, i, arr) {
  arr.length = 9;
}
function g()      {
  const xs        = [1];
  xs.for_each(u);
  return xs.length;
}
print_line(`${g()}`);
