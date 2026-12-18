// refused: type: a record update spreads one record first, then its new fields: write `{ ...a, f: v }` (line 5, column 22)
// A record update spreads one record first, then its new fields.
                            
const p    = { x: 1, y: 2 };
const q    = { x: 3, ...p };
print_line(`${q}`);
