// stops: x86: `starts_with` or `ends_with` of a value that is not a string, or from a place, is not compiled yet
// A value that is not a string, which node makes text first ("1"): the
// routine takes only a string. (A place to start from, the other case, is
// refused by kava first: `startsWith` takes exactly one argument.)
console.log("before");
console.log(`${"a1c".startsWith(1)}`);
