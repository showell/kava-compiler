// holds: sort with a comparator that writes what it sorts: the array
// itself (an element the sort then writes back over), and the objects the
// array holds (a field each, which stays). The corpus never writes the
// array under a running sort; when the heap's cells become mutable (P6),
// sorting in place while the comparator writes the same cells is where an
// aliasing mistake shows.

const b = [4, 2, 8, 6];
b.sort((x, y) => { b[0] = 99; return x - y; });
console.log("sorted while written", b.join(","));

const c = [30, 10, 20];
c.sort((x, y) => { c[2] = -5; c[1] = -6; return y - x; });
console.log("sorted down while written", c.join(","));

// The comparator writes a field of each object it compares; the sort moves
// the objects, the fields stay written.
const people = [{ name: "c", age: 3, seen: false }, { name: "a", age: 1, seen: false }, { name: "b", age: 2, seen: false }];
people.sort((p, q) => { p.seen = true; q.seen = true; return p.age - q.age; });
console.log(people.map(p => p.name + p.age + (p.seen ? "+" : "-")).join(" "));

// Another name for the same array sees the sorted order.
const alias = b;
alias.sort((x, y) => y - x);
console.log("alias", b.join(","), alias === b);
