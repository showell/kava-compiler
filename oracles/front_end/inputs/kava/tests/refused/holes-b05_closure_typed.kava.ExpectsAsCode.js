function g()      {
  const xs        = [];
  const put = (k     )       => {
    xs[k] = "s";
  };
  put(0);
  return xs.length;
}
print_line(`${g()}`);
