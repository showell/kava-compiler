// A typed Map's `take` of a key it doesn't hold traps in checked mode, as
// `get`'s does (trap-missing.kava): a typed Map holds no `undefined`.
    const m: Map<string, number[]> = new Map();
    let a: number[] = [1];
m.set("a",     a);
const row: number[] = m.take("b");
print_line(row.join(","));
