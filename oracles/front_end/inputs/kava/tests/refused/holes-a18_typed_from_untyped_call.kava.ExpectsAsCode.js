function mk() {
  const a = [];
  a[3] = 1;
  return a;
}
function g()      {
  const xs        = mk();
  return xs.length;
}
print_line(`${g()}`);
