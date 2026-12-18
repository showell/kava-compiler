// A chain whose added slots may be negative (within the bound, so its
// tests move to the length compare's cold way): sums that pass, one of
// them negative, which takes the cold way and then the compare's true
// way, then a product below -2^53 that the added values would bring back
// under the length, which traps with the product's message. The negative
// values are made in the function: a parameter some call passes a negative
// literal to reaches it a double, which keeps its tests in line.
function below(xs           , k     , w     , c     , d     )      {
  const n      = k - 1000000000;
  const a      = c - 5;
  const b      = d - 5;
  const s      = n * w + a;
  const t      = s + b;
  if (t < xs.length) return t;
  return -1;
}
const xs            = [true, false, true];
print_line(`${below(xs, 1000000002, 1, 4, 4)}`);
print_line(`${below(xs, 999999997, 1, 7, 4)}`);
print_line(`${below(xs, 0, 10000000, 10, 0)}`);
print_line(`${below(xs, 1000000000, 0, 5, 5)}`);
