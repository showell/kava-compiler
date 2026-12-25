// A record update spreads a record of the type it makes.
type A = { x: i64, y: i64 };
type B = { x: i64 };
const b: B = { x: 1 };
const a: A = { ...b, y: 2 };
print_line(`${a}`);
