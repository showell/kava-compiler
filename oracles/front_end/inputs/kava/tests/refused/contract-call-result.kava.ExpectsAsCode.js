// refused: contracts: `index`'s `requires n >= 0` isn't proved at this call (it passes `source(...)` for `n`): here `n` is known only as -2147483648..2147483647: add an `if` before the call, or an `ensures` to what the value comes from (line 8, column 20)
function index(n     )                      {
  return n;
}
function source()      {
  return 3;
}
print_line(`${index(source())}`);
