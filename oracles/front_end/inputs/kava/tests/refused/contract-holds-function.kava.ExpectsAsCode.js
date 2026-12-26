function f(xs: i32[]): i32 requires xs.every((x) => x > 0) {
  return xs.length;
}
print_line(`${f([1, 2])}`);
