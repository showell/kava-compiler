// Only a call of the global `indexOfFrom` is kava's search, written as
// JavaScript's in every build; a property of that name is an object's own,
// called or read, and left as written.
const o = { index_of_starting_at: (a, b, c) => 7 };
console.log(`${o.index_of_starting_at("ab", "b", 0)}`);
const kept = o.index_of_starting_at;
console.log(`${kept("ab", "b", 0)}`);
console.log(`${("abcabc").indexOf( "b", 2)}`);
