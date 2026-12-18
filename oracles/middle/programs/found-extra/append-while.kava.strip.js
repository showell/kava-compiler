// An append in a `while` loop's body, listed once, and the string moved by `return`.
function grow(n) {
  let s = "";
  let i = 0;
  while (i < n) {
    s += "ab";
    i++;
  }
  return s;
}
console.log(`${grow(2)}`);
