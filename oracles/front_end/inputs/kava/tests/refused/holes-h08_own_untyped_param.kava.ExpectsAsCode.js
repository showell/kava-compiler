function f(own a) {
  a.length = 9;
}
function g(): i64 {
      const xs: i64[] = [];
  f(    xs);
  return 0;
}
print_line(`${g()}`);
