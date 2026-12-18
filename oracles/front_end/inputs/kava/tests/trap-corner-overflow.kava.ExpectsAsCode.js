// A chain's `*` past int64: its `jo` stays in line and throws the
// product's message (x86/roc/TypedLowering.roc, `chain_moved`).
function below(xs           , n     , w     , a     , b     )      {
  const s      = n * w + a;
  const t      = s + b;
  if (t < xs.length) return t;
  return -1;
}
const xs            = [true, false, true];
print_line(`${below(xs, 1, 2, 0, 0)}`);
print_line(`${below(xs, 4000000000, 4000000000, 1, 1)}`);
print_line(`${below(xs, 0, 0, 0, 0)}`);
