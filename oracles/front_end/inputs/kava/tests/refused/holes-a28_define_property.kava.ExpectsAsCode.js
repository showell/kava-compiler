function g()      {
  const xs        = [];
  Object.defineProperty(xs, "length", { value: 4 });
  return xs.length;
}
print_line(`${g()}`);
