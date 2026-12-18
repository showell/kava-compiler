// `new Set(xs)` at a place typed `Set<T>`, `xs` a `T[]`, is a fresh Set of
// the array's items: the items are copied in, so the array and the Set
// change apart. An array written out there is held to `T` item by item.
// The near miss, an array of another type, is
// refused/set-of-array-other-type.kava.
function distinct(xs       )      {
  const seen           = new Set([...xs]);
  seen.add(100);
  return seen.size;
}

const words           = ["a", "b", "a"];
const kept              = new Set(words);
words.push("c");
const small           = new Set([1, 2, 2]);
print_line(`${distinct([1, 2, 2, 3])} ${kept.size} ${kept.has("c")} ${small.size} ${words.length}`);
