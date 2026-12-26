// A claim with no `size` generator is refused first, before its untyped
// parameter: typing it would only meet this refusal next.
function outer(ys: i64[]): i64 {
  function inner(xs): i64 cost linear(xs.length) {
    let s: i64 = 0;
    for (const x of xs) s += x;
    return s;
  }
  return inner(ys);
}

print_line(`${outer([1, 2])}`);
