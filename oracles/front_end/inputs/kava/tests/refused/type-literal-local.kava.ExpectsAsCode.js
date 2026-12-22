// A local that starts as an integer literal takes its type from its uses
// (Steve 12-20): here its write, `i += 0.5`, asks a number and its read
// into an i32 place asks an i32, and no one type holds both. Its uses agreeing,
// `let i = 0; ++i; const n: i32 = i;`, is accepted (test_middle).
let i = 0;
i += 0.5;
const n      = i;
print_line(`${n}`);
