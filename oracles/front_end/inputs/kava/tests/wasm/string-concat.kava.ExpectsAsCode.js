// Strings built by `+` and `+=` in loops, and a string and a number added
// either way round, the number spelled as node spells it.
let s: string = "";
for (let i: i32 = 0; i < 10; ++i) {
  s = s + i;
}
print_line(s);
let t: string = "x";
for (let i: i32 = 0; i < 200; ++i) {
  t += "ab";
}
print_line(`${t.length}`);
let u: string = "";
let n: i32 = 0;
while (n < 5) {
  u += to_number(n) * 1.5;
  u += ",";
  ++n;
}
print_line(u);
print_line(`${1 + "a"} ${"a" + 1} ${0.1 + 0.2 + "!"} ${"" + -0} ${"" + 1e21} ${"" + 1 / 0}`);
print_line(1 + 2 + "3" + 4 + 5);
