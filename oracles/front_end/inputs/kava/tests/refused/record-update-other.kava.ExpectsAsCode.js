// refused: type: a record update spreads a record of the type it makes: `b` is { x: i64 }, not { x: i64, y: i64 }: spread a { x: i64, y: i64 }, or write each field out (line 6, column 16)
// A record update spreads a record of the type it makes.
                            
                    
const b    = { x: 1 };
const a    = { ...b, y: 2 };
print_line(`${a}`);
