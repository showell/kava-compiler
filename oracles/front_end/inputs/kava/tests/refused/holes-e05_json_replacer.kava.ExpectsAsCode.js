function g()      {
  const xs        = [1, 2];
  JSON.stringify(xs, (k, v) => {
    if (k === "") v.length = 9;
    return v;
  });
  return xs.length;
}
print_line(`${g()}`);
