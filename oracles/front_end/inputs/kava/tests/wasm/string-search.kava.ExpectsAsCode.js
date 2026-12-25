// A string's `indexOf` and `includes` over ASCII and 2-, 3- and 4-byte
// characters, each answer a count of UTF-16 units: a `from` inside 😀's
// pair, at the end and past it; empty text sought; not found.
const t: string = "aé€😀z€";
print_line(`${t.index_of("a")} ${t.index_of("é")} ${t.index_of("€")} ${t.index_of("😀")} ${t.index_of("z")} ${t.index_of("q")}`);
print_line(`${index_of_starting_at(t, "€", 3)} ${index_of_starting_at(t, "€", 4)} ${index_of_starting_at(t, "z", 4)} ${t.index_of("")} ${index_of_starting_at(t, "", 4)} ${index_of_starting_at(t, "", 99)}`);
print_line(`${t.includes("😀z")} ${t.includes("zz")} ${"".includes("")} ${"".index_of("a")} ${index_of_starting_at("abc", "c", 2)} ${index_of_starting_at("abc", "c", 3)}`);
print_line(`${"a,b\nc".includes("\n")} ${"hello. world.".index_of(".") + 1} ${index_of_starting_at(t, "€", 6) >= 0} ${index_of_starting_at(t, "€", 7) >= 0}`);
