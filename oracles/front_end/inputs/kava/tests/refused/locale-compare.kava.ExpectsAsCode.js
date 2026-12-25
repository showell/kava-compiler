// `localeCompare` orders by the locale's collation (node's ICU), which no
// compiled backend has, so typed code compares code units instead. The
// near miss is string-order.kava.
const words: string[] = ["c", "a", "b"];
words.sort((a, b) => a.localeCompare(b));
print_line(`${words.join(",")}`);
