function u(n = 0) {
  return n;
}
function f(xs        = [], k      = 3)      {
  xs[k] = 1;
  return xs.length;
}
print_line(`${f()}`);
