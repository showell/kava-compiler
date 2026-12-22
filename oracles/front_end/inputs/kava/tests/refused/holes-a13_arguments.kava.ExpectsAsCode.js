function f(xs       )       {
  arguments[0][3] = 1;
}
function g()      {
  const xs        = [];
  f(xs);
  return xs.length;
}
print_line(`${g()}`);
