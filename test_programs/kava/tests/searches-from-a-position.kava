// Searches from a position, kava's own `indexOfFrom(s, t, start)`, which
// every build writes as JavaScript's `s.indexOf(t, start)` and js-x86
// compiles as that call. Moved here from x86/tests/methods.kava and
// places-made-numbers.kava, whose programs strip byte for byte and so hold
// no `indexOfFrom`; an `includes` from a position is `indexOfFrom(...) >= 0`.

// A position inside, past the end, and an empty search there.
const s = "Hello, World";
print_line(`${index_of_starting_at(s, "l", 4)} ${index_of_starting_at(s, "", 99)} ${index_of_starting_at(s, "lo, ", 5) >= 0} ${index_of_starting_at("aaa", "aa", 1)}`);

// Places that are not numbers, each made a number as node makes it
// (ToNumber: a string by its digits, null 0, a boolean 0 or 1, undefined
// NaN, so 0 as a place).
for (const p of ["1", "-1", null, true, false, undefined, " 2 ", ""]) {
  print_line(`${"[" + p + "]"} ${index_of_starting_at("abab", "a", p)} ${index_of_starting_at("abab", "a", p) >= 0}`);
}

// Text that is no number at all is NaN, so a place of 0 (x86 once kept a
// stale register for it in the search from a position).
print_line(`${index_of_starting_at("abc", "a", "q")} ${index_of_starting_at("abc", "a", "q") >= 0} ${index_of_starting_at("abc", "c", "q")}`);
