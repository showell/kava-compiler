function g(): i64 {
  const xs: i64[] = [];
  const f = (a = xs) => {
    a.length = 9;
  };
  f();
  return xs.length;
}
print_line(`${g()}`);
