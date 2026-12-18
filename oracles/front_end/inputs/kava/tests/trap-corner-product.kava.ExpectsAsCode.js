// A chain's `*` past 2^53 but within int64, its range test moved to the
// length compare's cold way (x86/roc/TypedLowering.roc, `chain_moved`),
// still traps with the product's message, after what was printed before.
function below(xs           , n     , w     , a     , b     )      {
  const s      = n * w + a;
  const t      = s + b;
  if (t < xs.length) return t;
  return -1;
}
const xs            = [true, false, true];
print_line(`${below(xs, 1, 2, 0, 0)}`);
print_line(`${below(xs, 1000000000, 1000000000, 7, 3)}`);
print_line(`${below(xs, 0, 0, 0, 0)}`);
