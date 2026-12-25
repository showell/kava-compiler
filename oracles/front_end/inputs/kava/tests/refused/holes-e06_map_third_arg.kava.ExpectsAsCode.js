function g(): i64 {
  const xs: string[] = ["a"];
  xs.map((v, i, arr) => {
    arr[4] = "b";
    return v;
  });
  return xs.length;
}
print_line(`${g()}`);
