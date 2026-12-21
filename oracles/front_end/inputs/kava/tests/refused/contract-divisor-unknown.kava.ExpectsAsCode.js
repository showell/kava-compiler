// refused: contracts: `small`'s `requires q <= 100` isn't proved at this call (it passes `div_trunc(...)` for `q`): `div_trunc(...)` is outside what kava proves: its divisor isn't known to be at least 1: add an `if` before the call, a `requires` to `share`, or an `ensures` to what the value comes from (line 6, column 15)
function small(q     )                        {
  return q;
}
function share(a     , b     )                                  {
  return small(div_trunc(a, b));
}
print_line(`${share(50, 2)}`);
