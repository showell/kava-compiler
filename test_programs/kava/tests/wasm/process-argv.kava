// arguments: alpha 12 -3 7
// process.argv: two items before the program's own arguments, each a
// string, and `Number` of a whole number's text, whitespace and empty text
// among them.
const args: string[] = process.argv;
print_line(`${args.length}`);
for (let i: i64 = 2; i < args.length; ++i) print_line(args[i]);
let total: number = 0;
for (let i: i64 = 3; i < args.length; ++i) total += Number(args[i]);
print_line(`${total}`);
print_line(`${Number(" 42 ") + Number("") + Number("-0")}`);
