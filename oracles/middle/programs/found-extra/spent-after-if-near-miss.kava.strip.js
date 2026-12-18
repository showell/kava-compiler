// spent-after-if's near miss: the arm that moves `s` gives it a new value, so its use after the `if` is held.
let s = "a";
let t = "";
if (t === "") {
  t = s;
  s = "b";
}
console.log(`${s} ${t}`);
