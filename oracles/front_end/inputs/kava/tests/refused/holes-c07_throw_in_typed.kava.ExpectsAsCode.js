function g(): i64 {
  const xs: i64[] = [];
  try {
    throw xs;
  } catch (e) {
    e.length = 9;
  }
  return xs.length;
}
print_line(`${g()}`);
