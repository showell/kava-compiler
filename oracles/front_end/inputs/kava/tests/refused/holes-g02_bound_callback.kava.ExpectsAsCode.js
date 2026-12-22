function u(t, v, i, arr) {
  arr.length = 9;
}
function g()      {
  const xs        = [1];
  xs.for_each(u.bind(null, 0));
  return xs.length;
}
print_line(`${g()}`);
