function g()      {
  const xs        = JSON.parse("[1, null]");
  return xs.length;
}
print_line(`${g()}`);
