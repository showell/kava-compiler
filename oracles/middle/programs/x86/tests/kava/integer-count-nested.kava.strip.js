// refused: the function `twice`, instruction 3: a call with 2 arguments to 1 parameter
// The same call from an arrow, of a typed function declared in the
// function around it: refused as the plain one is (it prints 18 in checked
// mode).
function outer(x) {
  function sq(n) {
    return n * n;
  }
  const twice = () => {
    return sq(x, 4) + sq(x);
  };
  return twice();
}
console.log(outer(3));
