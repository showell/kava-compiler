// `Math` of an i64 that gives a number needs the i64 converted first, for
// the reason an i64 never widens (kava/LANGUAGE.md, 2.5; the campfire
// port's typed `Math`).
const n: i64 = 16;
const r: number = math_sqrt(n);
print_line(`${r}`);
