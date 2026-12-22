// Only a call of the global `indexOfFrom` is kava's search, written as
// JavaScript's in every build; a property of that name is an object's own,
// called or read, and left as written.
const o = { index_of_starting_at: (a, b, c) => 7 };
print_line(`${o.index_of_starting_at("ab", "b", 0)}`);
const kept = o.index_of_starting_at;
print_line(`${kept("ab", "b", 0)}`);
print_line(`${index_of_starting_at("abcabc", "b", 2)}`);
