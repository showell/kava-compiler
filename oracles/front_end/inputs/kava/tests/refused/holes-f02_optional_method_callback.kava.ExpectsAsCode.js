function g()      {
  const xs        = [1];
  xs?.for_each((v, i, arr) => {
    arr.length = 9;
  });
  return xs.length;
}
print_line(`${g()}`);
