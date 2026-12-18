// An item read of an i64[] (an array of numbers to js-x86) tests its
// bounds once, in line, and that test's cold way is kava's trap: reads in
// range, in a loop and by a call, then one past the length stops the program.
function at(xs       , i     )      {
  return xs[i];
}
function sum(xs       )      {
  let total      = 0;
  let i      = 0;
  while (i < xs.length) {
    total = total + xs[i];
    i = i + 1;
  }
  return total;
}
// The array is made in a function, so js-x86 keeps it an array of numbers.
function main()       {
  const xs        = [4, 5, 6];
  print_line(`${at(xs, 0)} ${at(xs, 2)} ${sum(xs)}`);
  print_line(`${at(xs, 5)}`);
}
main();
