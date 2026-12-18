// A chain's first `+` past 2^53, the product in range: its range test,
// moved to the length compare's cold way, traps with its own message.
function below(xs           , n     , w     , a     , b     )      {
  const s      = n * w + a;
  const t      = s + b;
  if (t < xs.length) return t;
  return -1;
}
const xs            = [true, false, true];
print_line(`${below(xs, 1, 2, 0, 0)}`);
print_line(`${below(xs, 9007199254740991, 1, 1, 0)}`);
print_line(`${below(xs, 0, 0, 0, 0)}`);
