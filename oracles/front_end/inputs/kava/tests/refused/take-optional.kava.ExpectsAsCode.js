// refused: a `take` is called with its arguments at once: write `m.take(k)` (line 3, column 16)
    const m = new Map();
print_line(`${m.take?.("a")}`);
