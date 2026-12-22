function u(a) {
  a[3] = 1;
}
function g()      {
  const xs        = [];
  u(xs);
  return xs.length;
}
print_line(`${g()}`);
