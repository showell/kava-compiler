function g()          {
  const xs        = [1, 2];
  return xs.some((v, i, arr) => {
    arr.length = 9;
    return false;
  });
}
print_line(`${g()}`);
