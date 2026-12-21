// The near misses of refused/index-number-*.kava: a number made an index by
// to_i32, which traps when it holds a fraction, and a loop's counter.
const t = "abc";
const n = 2;
const xs = [1, 2, 3];
console.log(`${t.charAt((n))} ${t[(n)]} ${xs.slice(0, (n))}`);
for (let i = 0; i < t.length; ++i) console.log(`${t[i]} ${t.charAt(i)}`);
