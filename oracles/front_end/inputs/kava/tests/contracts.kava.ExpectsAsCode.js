// Contracts kava proves (LANGUAGE.md, "Contracts"): a `requires` proved at
// every call, an `ensures` at every `return`, over integer intervals and the
// differences of pairs of variables. Strip and checked modes print the same,
// and neither writes a check of them: the proof is the enforcement.
function clamp(x: i32, lo: i32, hi: i32): i32                                                        {
  if (x < lo) return lo;
  if (x > hi) return hi;
  return x;
}

// A span of a row, `0 <= from <= to <= width`, as the rasterizer's fill
// will take it.
function fill(from: i32, to: i32, width: i32): i32
                                                 
                     
{
  let count: i32 = 0;
  for (let x: i32 = from; x < to; ++x) ++count;
  return count;
}

// Each end clipped to the row: the `if`s prove the span's order and bounds.
function span(a: i32, b: i32, width: i32): i32                                        {
  let from: i32 = a;
  if (from < 0) from = 0;
  let to: i32 = b;
  if (to > width) to = width;
  if (from <= to) return fill(from, to, width);
  return 0;
}

// `from = to - 1` relates the two: an interval alone can't prove the order.
function before(to: i32, width: i32): i32                                                     {
  let from: i32 = to - 1;
  if (from < 0) from = 0;
  return fill(from, to, width);
}

// `math_min` and `math_max` relate their value to each argument.
function clipped(a: i32, b: i32, width: i32): i32                                         {
  const from: i32 = math_max(0, math_min(a, b));
  const to: i32 = math_min(width, math_max(a, b));
  if (from <= to) return fill(from, to, width);
  return 0;
}

function next(n: i32): i32                                                {
  return n + 1;
}

// A loop's counter keeps its lower bound, and its test its upper one.
function total(n: i32): i32                             {
  let sum: i32 = 0;
  for (let i: i32 = 0; i < n; ++i) sum += next(i);
  return sum;
}

// A value the loop only moves toward zero (`divTrunc` or `%` by a literal
// at least 1) keeps the 0 it starts at or above.
function digit16(d: i32): i32                           {
  return d;
}
function digit_sum(n: i32): i32                 {
  let v: i32 = n;
  let sum: i32 = 0;
  while (v > 0) {
    sum += digit16(v % 16);
    v = div_trunc(v, 16);
  }
  return sum;
}

print_line(`${clamp(5, 0, 3)} ${clamp(-2, 0, 3)} ${span(2, 7, 10)} ${span(8, 3, 10)}`);
print_line(`${before(4, 10)} ${next(41)} ${total(10)} ${fill(0, 3, 3)}`);
print_line(`${clipped(7, 2, 10)} ${clipped(-4, 30, 10)} ${clipped(20, 30, 10)}`);
print_line(`${digit_sum(255)} ${digit_sum(0)}`);
