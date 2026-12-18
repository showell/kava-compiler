// refused: type: `key` is string, and `n` is i64: type `n` as `string` (line 4, column 18)
    const m                        = new Map();
for (const [key, row] of m) {
  const n      = key;
}
print_line(`${m.size}`);
