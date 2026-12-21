// A string's `indexOf` and `includes` over ASCII and 2-, 3- and 4-byte
// characters, each answer a count of UTF-16 units: a `from` inside 😀's
// pair, at the end and past it; empty text sought; not found.
const t         = "aé€😀z€";
print_line(`${t.index_of("a")} ${t.index_of("é")} ${t.index_of("€")} ${t.index_of("😀")} ${t.index_of("z")} ${t.index_of("q")}`);
print_line(`${indexOfFrom(t, "€", 3)} ${indexOfFrom(t, "€", 4)} ${indexOfFrom(t, "z", 4)} ${t.index_of("")} ${indexOfFrom(t, "", 4)} ${indexOfFrom(t, "", 99)}`);
print_line(`${t.includes("😀z")} ${t.includes("zz")} ${"".includes("")} ${"".index_of("a")} ${indexOfFrom("abc", "c", 2)} ${indexOfFrom("abc", "c", 3)}`);
print_line(`${"a,b\nc".includes("\n")} ${"hello. world.".index_of(".") + 1} ${indexOfFrom(t, "€", 6) >= 0} ${indexOfFrom(t, "€", 7) >= 0}`);
