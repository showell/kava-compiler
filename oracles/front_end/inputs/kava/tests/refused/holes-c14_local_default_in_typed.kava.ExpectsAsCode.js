function g()      {
  const xs        = [];
  const f = (a = xs) => {
    a.length = 9;
  };
  f();
  return xs.length;
}
print_line(`${g()}`);
