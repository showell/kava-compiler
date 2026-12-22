// `Math` read as `Math.<name>`, a name on kava's list (KavaCost.math_members),
// the near miss of refused/math-*.kava; and a program's own `Math`, a
// local, is its own, whatever it holds.
const x = 2;
print_line(`${math_sqrt(x)} ${math_floor(math_pi)} ${math_max(1, x)}`);
function ownMath() {
  const Math = { pow: (a, b) => a * b };
  return Math.pow(3, 4);
}
print_line(`${ownMath()}`);
