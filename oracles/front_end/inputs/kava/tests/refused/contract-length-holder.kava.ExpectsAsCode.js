// refused: contracts: `positive`'s `requires n >= 1` isn't proved at this call (it passes `to_i32(...)` for `n`): here `n` is known only as 0..2147483647: add an `if` before the call, a `requires` to `main`, or an `ensures` to what the value comes from (line 13, column 27)
                           
function positive(n     )                      {
  return n;
}
function drop(h        )       {
  h.a.pop();
}
function main(xs       )       {
  const holder         = { a: xs };
  if (xs.length >= 1) {
    drop(holder);
    print_line(`${positive(to_i32(xs.length))}`);
  }
}
main([1]);
