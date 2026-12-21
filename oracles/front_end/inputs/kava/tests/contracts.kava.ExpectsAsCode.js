// Contracts kava proves (LANGUAGE.md, "Contracts"): a `requires` proved at
// every call, an `ensures` at every `return`, over integer intervals and the
// differences of pairs of variables. Strip and checked modes print the same,
// and neither writes a check of them: the proof is the enforcement.
function clamp(x     , lo     , hi     )                                                             {
  if (x < lo) return lo;
  if (x > hi) return hi;
  return x;
}

// A span of a row, `0 <= from <= to <= width`, as the rasterizer's fill
// will take it.
function fill(from     , to     , width     )     
                                                 
                     
{
  let count      = 0;
  for (let x      = from; x < to; ++x) ++count;
  return count;
}

// Each end clipped to the row: the `if`s prove the span's order and bounds.
function span(a     , b     , width     )                                             {
  let from      = a;
  if (from < 0) from = 0;
  let to      = b;
  if (to > width) to = width;
  if (from <= to) return fill(from, to, width);
  return 0;
}

// `from = to - 1` relates the two: an interval alone can't prove the order.
function before(to     , width     )                                                          {
  let from      = to - 1;
  if (from < 0) from = 0;
  return fill(from, to, width);
}

// `Math.min` and `Math.max` relate their value to each argument.
function clipped(a     , b     , width     )                                              {
  const from      = Math.max(0, Math.min(a, b));
  const to      = Math.min(width, Math.max(a, b));
  if (from <= to) return fill(from, to, width);
  return 0;
}

function next(n     )                                                     {
  return n + 1;
}

// A loop's counter keeps its lower bound, and its test its upper one.
function total(n     )                                  {
  let sum      = 0;
  for (let i      = 0; i < n; ++i) sum += next(i);
  return sum;
}

// A value the loop only moves toward zero (`divTrunc` or `%` by a literal
// at least 1) keeps the 0 it starts at or above.
function digit16(d     )                                {
  return d;
}
function digit_sum(n     )                      {
  let v      = n;
  let sum      = 0;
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
