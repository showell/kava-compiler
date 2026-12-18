// refused: not compiled yet: `done` has no type kava proves: type it (`done: Map<K, V>` or `done: Set<T>`) (line 2, column 7)
const done = new Set();
done.add("a");
console.log(`${done.size}`);
