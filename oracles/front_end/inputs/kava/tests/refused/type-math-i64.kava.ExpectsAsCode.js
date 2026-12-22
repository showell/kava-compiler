// `Math` of an i64 that gives a number needs the i64 converted first, for
// the reason an i64 never widens (kava/LANGUAGE.md, 2.5; the campfire
// port's typed `Math`).
const n      = 16;
const r         = math_sqrt(n);
print_line(`${r}`);
