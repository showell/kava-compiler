// Booleans passed to functions and returned from them, and kept in a
// top-level constant a function reads.
function is_even(n     )          {
  return n % 2 === 0;
}
function choose(flag         , a     , b     )      {
  if (flag) return a;
  return b;
}
function both(x         , y         )          {
  return x && y;
}
function negate(b         )          {
  return !b;
}
const DEBUG          = 3 > 4;
function debugging()          {
  return DEBUG;
}
let evens      = 0;
for (let i      = 0; i < 10; i++) {
  const even          = is_even(i);
  if (even) evens++;
}
print_line(`${evens} ${is_even(4)} ${is_even(7)}`);
print_line(`${choose(true, 1, 2)} ${choose(false, 1, 2)} ${choose(is_even(3), 5, 6)}`);
print_line(`${both(true, true)} ${both(true, false)} ${negate(false)} ${negate(negate(true))}`);
print_line(`${debugging()} ${!debugging()}`);
