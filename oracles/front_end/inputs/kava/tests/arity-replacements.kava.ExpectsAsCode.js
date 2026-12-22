// Each form kava refuses for its count (kava/tests/refused/arity-*.kava)
// beside the one it takes: a slice with both ends or a copy by `[...xs]`,
// one push a call or a loop of them, a join with its separator, and a
// search from a position by `indexOfFrom` or a loop, a sort with its
// comparator, `math_max` and `math_min` of two (nested for three), one array
// a `concat`, one value an `unshift`, and `fill` of the whole array. kava
// holds a spread literal only in a typed place, so the copy is named.
const xs        = [1, 2, 3, 1];
const s         = "abcabc";
const copy        = [...xs];
print_line(`${copy.join(",")} ${xs.slice(1, xs.length).join(",")} ${s.slice(2, s.length)}`);
const ys        = [5, 6];
const out        = [];
out.push(1);
out.push(2);
for (const y of ys) out.push(y);
print_line(`${out.join(",")} ${out.join("-")}`);
print_line(`${index_of_starting_at(s, "b", 2)} ${index_of_starting_at(s, "b", 2) >= 0} ${s.index_of("c")} ${s.includes("ca")}`);
let found      = -1;
for (let i      = 1; i < xs.length && found < 0; ++i) if (xs[i] === 1) found = i;
print_line(`${found} ${xs.index_of(3)} ${xs.includes(2)}`);
const sorted        = [...xs];
sorted.sort((a, b) => a - b);
const a      = 1;
const b      = 3;
const c      = 2;
print_line(`${sorted.join(",")} ${math_max(a, math_max(b, c))} ${math_min(a, math_min(b, c))}`);
const zs        = [9];
const joined        = xs.concat(ys).concat(zs);
const front        = [3];
front.unshift(2);
front.unshift(1);
const filled        = [0, 0];
filled.fill(7);
print_line(`${joined.join(",")} ${front.join(",")} ${filled.join(",")} ${parse_int("42", 10)}`);
