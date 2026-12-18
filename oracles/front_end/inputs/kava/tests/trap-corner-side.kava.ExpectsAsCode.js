// A chain's second `+` past 2^53, the product and the first sum in
// range: its range test, moved to the length compare's cold way, traps
// with its own message, the earlier tests passing first.
function below(xs           , n     , w     , a     , b     )      {
  const s      = n * w + a;
  const t      = s + b;
  if (t < xs.length) return t;
  return -1;
}
const xs            = [true, false, true];
print_line(`${below(xs, 1, 2, 0, 0)}`);
print_line(`${below(xs, 9007199254740990, 1, 1, 1)}`);
print_line(`${below(xs, 0, 0, 0, 0)}`);
