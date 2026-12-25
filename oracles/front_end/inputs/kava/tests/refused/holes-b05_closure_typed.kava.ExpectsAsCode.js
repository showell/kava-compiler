function g(): i64 {
  const xs: i64[] = [];
  const put = (k: i64): void => {
    xs[k] = "s";
  };
  put(0);
  return xs.length;
}
print_line(`${g()}`);
