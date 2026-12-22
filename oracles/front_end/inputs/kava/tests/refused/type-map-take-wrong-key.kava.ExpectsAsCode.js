// refused: type: `1` is a number, and the Map<string, number[]>'s key is string: a Map's key or a Set's item can't be a number: write its text as a template: `${1}` (line 3, column 29)
    const m                        = new Map();
const row           = m.take(1);
print_line(`${row.length}`);
