function g()      {
  const xs        = [1];
  xs.for_each(((v, i) => {
    print_line(`${v + i}`);
  }));
  return xs.length;
}
print_line(`${g()}`);
