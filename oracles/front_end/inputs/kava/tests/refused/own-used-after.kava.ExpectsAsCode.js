function push(    xs: number[], x: number): own number[] {
  xs.push(x);
  return xs;
}

    let a = [1, 2, 3];
let b = push(    a, 4);
print_line(`${a}`);
print_line(`${b}`);
