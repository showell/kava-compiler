// refused: type: `q`'s parameter `y` is i64, and this call gives it no value (line 5, column 15)
function q(x     , y     )                      {
  return x % 4;
}
print_line(`${q(5)}`);
