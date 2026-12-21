// refused: search: `index_of_from` is kava's own search from a position, written only as a call, `index_of_from(s, t, start)`: call it where the search is made (line 4, column 11)
// `indexOfFrom` has no JavaScript of its own but a call's, so a read of it
// as a value is refused.
const f = index_of_from;
print_line(`${f("abcabc", "b", 2)}`);
