// `indexOfFrom` has no JavaScript of its own but a call's, so a read of it
// as a value is refused.
const f = index_of_starting_at;
print_line(`${f("abcabc", "b", 2)}`);
