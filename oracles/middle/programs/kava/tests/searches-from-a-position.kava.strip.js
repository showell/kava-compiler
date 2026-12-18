// Searches from a position, kava's own `indexOfFrom(s, t, start)`, which
// every build writes as JavaScript's `s.indexOf(t, start)` and js-x86
// compiles as that call. Moved here from x86/tests/methods.kava and
// places-made-numbers.kava, whose programs strip byte for byte and so hold
// no `indexOfFrom`; an `includes` from a position is `indexOfFrom(...) >= 0`.

// A position inside, past the end, and an empty search there.
const s = "Hello, World";
console.log(`${(s).indexOf( "l", 4)} ${(s).indexOf( "", 99)} ${(s).indexOf( "lo, ", 5) >= 0} ${("aaa").indexOf( "aa", 1)}`);

// Places that are not numbers, each made a number as node makes it
// (ToNumber: a string by its digits, null 0, a boolean 0 or 1, undefined
// NaN, so 0 as a place).
for (const p of ["1", "-1", null, true, false, undefined, " 2 ", ""]) {
  console.log(`${"[" + p + "]"} ${("abab").indexOf( "a", p)} ${("abab").indexOf( "a", p) >= 0}`);
}

// Text that is no number at all is NaN, so a place of 0 (x86 once kept a
// stale register for it in the search from a position).
console.log(`${("abc").indexOf( "a", "q")} ${("abc").indexOf( "a", "q") >= 0} ${("abc").indexOf( "c", "q")}`);
