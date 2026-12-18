function g()      {
  const xs        = [];
  const put = (k     )       => {
    xs[k] = 1;
  };
  put(3);
  return xs.length;
}
print_line(`${g()}`);
