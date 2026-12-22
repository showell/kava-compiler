function g()      {
  const xs        = [1];
  xs.for_each((...args) => {
    args[2].length = 9;
  });
  return xs.length;
}
print_line(`${g()}`);
