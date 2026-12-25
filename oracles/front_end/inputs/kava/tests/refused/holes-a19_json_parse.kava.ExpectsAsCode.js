function g(): i64 {
  const xs: i64[] = JSON.parse("[1, null]");
  return xs.length;
}
print_line(`${g()}`);
