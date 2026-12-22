function g()      {
  const xs        = [1];
  const cb = (v, i, arr) => {
    arr.length = 9;
  };
  xs.for_each(cb);
  return xs.length;
}
print_line(`${g()}`);
