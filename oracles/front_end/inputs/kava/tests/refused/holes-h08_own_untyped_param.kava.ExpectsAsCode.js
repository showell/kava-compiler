function f(    a) {
  a.length = 9;
}
function g()      {
      const xs        = [];
  f(    xs);
  return 0;
}
print_line(`${g()}`);
