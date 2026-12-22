// A record update spreads one record first, then its new fields.
                            
const p    = { x: 1, y: 2 };
const q    = { x: 3, ...p };
print_line(`${q}`);
