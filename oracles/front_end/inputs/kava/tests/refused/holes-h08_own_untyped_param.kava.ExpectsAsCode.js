// refused: type: `xs` is i64[], and `f`'s parameters have no type, so untyped code could change it: type that parameter as `i64[]` (line 7, column 9)
function f(    a) {
  a.length = 9;
}
function g()      {
      const xs        = [];
  f(    xs);
  return 0;
}
print_line(`${g()}`);
