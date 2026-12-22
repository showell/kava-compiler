function g()      {
  const xs        = [1, 2];
  const ys        = xs.filter((v, i, arr) => {
    arr.length = 9;
    return true;
  });
  return xs.length + ys.length;
}
print_line(`${g()}`);
