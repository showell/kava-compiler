// An expect only reads: each here reads a value that the refused
// programs beside it (kava/tests/refused/expect-*.kava) write.
function kept(    t) {
  return t.length;
}

function measured(xs) {
  return xs.length;
}

let x: i32 = 1;
let total: i32 = 0;
let n: i32 = 1;
    let s = "a";
let xs = [1, 2];
const m = new Map();
m.set("a", 1);

expect x + 4 === 5;
expect total + 1 === 1;
expect n + 1 === 2;
expect s.length === 1;
expect measured(xs) === 2;
expect xs.slice(1, xs.length).length === 1;
expect m.get("a") === 1;
print_untyped(x, total, n, kept(    s), xs.length, m.size);
function print_untyped(...values) {
  print_line(values.join(" "));
}
