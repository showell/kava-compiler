function f(...xs       )      {
  return xs.length;
}
function u() {
  const a = [];
  a[2] = 1;
  return f(...a);
}
print_line(`${u()}`);
