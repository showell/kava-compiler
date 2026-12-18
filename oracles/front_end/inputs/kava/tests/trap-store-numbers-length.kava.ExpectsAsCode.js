// An item store into an i64[] (an array of numbers to js-x86) tests its
// bounds once, in line, and that test's cold way runs kava's test before
// the append: stores in range, in a loop that keeps the length, and at the
// length, which appends, then one past the length stops the program.
function put(xs       , i     , v     )      {
  xs[i] = v;
  return xs.length;
}
function doubled(xs       )       {
  let i      = 0;
  while (i < xs.length) {
    xs[i] = xs[i] * 2;
    i = i + 1;
  }
}
// The array is made in a function, so js-x86 keeps it an array of numbers.
function main()       {
  const xs        = [4, 5];
  print_line(`${put(xs, 0, 7)} ${put(xs, 2, 8)} ${xs.join(",")}`);
  doubled(xs);
  print_line(xs.join(","));
  print_line(`${put(xs, 4, 9)}`);
}
main();
