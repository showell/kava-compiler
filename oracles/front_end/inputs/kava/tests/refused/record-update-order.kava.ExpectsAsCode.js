// A record update spreads one record first, then its new fields.
type P = { x: i64, y: i64 };
const p: P = { x: 1, y: 2 };
const q: P = { x: 3, ...p };
print_line(`${q}`);
