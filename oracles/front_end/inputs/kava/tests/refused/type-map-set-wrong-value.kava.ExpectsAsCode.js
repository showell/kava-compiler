// refused: type: `"one"` is string, and the Map<string, number[]>'s value is number[]: type the Map<string, number[]>'s value as `string` (line 3, column 6)
    const m                        = new Map();
m.set("a", "one");
print_line(`${m.size}`);
