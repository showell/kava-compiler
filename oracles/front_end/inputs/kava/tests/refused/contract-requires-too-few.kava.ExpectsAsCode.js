// refused: type: `q`'s parameter `y` is i64, and this call gives it no value (line 5, column 13)
function q(x     , y     )                      {
  return x % 4;
}
console.log(q(5));
