// refused: arity: `an array's sort` takes exactly 1 argument, and is given 0: kava's sort wants a comparator, written at the call (line 4, column 25)
// An inferred array's sort is held to the same count as a typed one's.
const names = ["b", "a"];
print_line(`${names.sort().join(",")}`);
