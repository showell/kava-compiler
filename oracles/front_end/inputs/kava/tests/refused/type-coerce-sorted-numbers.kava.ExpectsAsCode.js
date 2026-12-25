function f(xs: number[]): number[] {
  return xs.slice(0, xs.length).sort();
}
print_line(`${f([10, 9, 1])}`);
