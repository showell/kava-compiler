// refused: contracts: `small`'s `requires q <= 100` isn't proved at this call (it passes `divTrunc(...)` for `q`): `divTrunc(...)` is outside what kava proves: its divisor isn't known to be at least 1: add an `if` before the call, a `requires` to `share`, or an `ensures` to what the value comes from (line 6, column 15)
function small(q     )                        {
  return q;
}
function share(a     , b     )                                  {
  return small(divTrunc(a, b));
}
print_line(`${share(50, 2)}`);
