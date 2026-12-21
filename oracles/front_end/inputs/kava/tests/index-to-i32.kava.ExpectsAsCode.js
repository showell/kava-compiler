// The near misses of refused/index-number-*.kava: a number made an index by
// to_i32, which traps when it holds a fraction, and a loop's counter.
const t = "abc";
const n         = 2;
const xs        = [1, 2, 3];
print_line(`${t.char_at(to_i32(n))} ${t[to_i32(n)]} ${xs.slice(0, to_i32(n))}`);
for (let i = 0; i < t.length; ++i) print_line(`${t[i]} ${t.char_at(i)}`);
