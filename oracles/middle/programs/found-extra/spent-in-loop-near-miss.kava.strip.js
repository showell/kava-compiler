// A move in a loop's body that gives `s` a new value after it: walked more than once, listed once.
function f(n) {
  let s = "x";
  let last = "";
  for (let i = 0; i < n; i++) {
    last = s;
    s = "y";
  }
  return last;
}
console.log(`${f(3)}`);
