// refused: type: `b * 2` multiplies boolean and number: convert one (`toNumber(2)`) (line 3, column 13)
function f(xs          , b         )      {
  const z = b * 2;
  return 1;
}
console.log(f([1], true));
