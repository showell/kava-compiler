// refused: search: `index_of_from` is kava's own search from a position, written only as a call, `index_of_from(s, t, start)`: call it where the search is made (line 6, column 24)
// `indexOfFrom` passed on as a value is refused, as an alias of it is.
function searched(g) {
  return g("abcabc", "b", 2);
}
print_line(`${searched(index_of_from)}`);
