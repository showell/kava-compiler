// A store past the end of an array of records traps in checked mode;
// strip mode, plain JavaScript, makes the hole and prints the length it
// left.
function g()      {
  const xs               = [];
  xs[2] = { a: 1 };
  return xs.length;
}
print_line(`${g()}`);
