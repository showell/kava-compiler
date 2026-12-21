// refused: contracts: `scale`'s `requires x > 0` isn't proved at this call (it passes `0.5` for `x`): `0.5` isn't an integer: add an `if` before the call, or an `ensures` to what the value comes from (line 5, column 20)
function scale(x        )                        {
  return x;
}
print_line(`${scale(0.5)}`);
