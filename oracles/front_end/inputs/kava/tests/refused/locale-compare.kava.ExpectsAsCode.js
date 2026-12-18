// refused: type: `localeCompare` orders by the locale's collation, which the compiled backends don't have: compare the strings' code units, `a < b ? -1 : a > b ? 1 : 0` (line 6, column 37)
// `localeCompare` orders by the locale's collation (node's ICU), which no
// compiled backend has, so typed code compares code units instead. The
// near miss is string-order.kava.
const words           = ["c", "a", "b"];
words.sort((a, b) => a.localeCompare(b));
print_line(`${words.join(",")}`);
