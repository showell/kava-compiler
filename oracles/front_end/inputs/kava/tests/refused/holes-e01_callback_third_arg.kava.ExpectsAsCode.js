function g()      {
  const xs        = [1, 2];
  xs.for_each((v, i, arr) => {
    arr[9] = 1;
  });
  return xs.length;
}
print_line(`${g()}`);
