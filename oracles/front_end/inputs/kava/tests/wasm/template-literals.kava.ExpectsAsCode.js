// Template literals with numbers, booleans and strings interpolated,
// exactly as node writes them: integers, fractions, -0, NaN, the
// infinities, 1e21, a boolean of a comparison, the empty template, a
// template with no substitution, adjacent substitutions, one nested in
// another, one in a function and one grown in a loop.
const n: i32 = 42;
const s: string = "str";
print_line(`n is ${n}, s is ${s}, ok is ${n > 1}`);
print_line(`${0.1 + 0.2}|${-0}|${0 / 0}|${1 / 0}|${-1 / 0}|${1e21}|${123456789012}`);
print_line(`${true}${false}${n === 42}`);
print_line(`${``.length} plain ${`${""}`.length} ${s}${s}${s}`);
print_line(`a${`b${n}c`}d`);
print_line(`é${"ü"}😀${n} ${`é${"ü"}😀${n}`.length}`);
function label(x: number, big: boolean): string {
  return `[${x}:${big}]`;
}
let row: string = "";
for (let i: i32 = 0; i < 5; ++i) row = `${row}${label(to_number(i) * 1.5, i > 2)}`;
print_line(row);
print_line(`${label(-0, false)} ${`${`${n}`}`}`);
