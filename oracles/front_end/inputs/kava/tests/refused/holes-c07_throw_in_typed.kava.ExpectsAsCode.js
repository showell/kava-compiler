function g()      {
  const xs        = [];
  try {
    throw xs;
  } catch (e) {
    e.length = 9;
  }
  return xs.length;
}
print_line(`${g()}`);
