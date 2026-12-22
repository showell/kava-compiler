// A `sort` with a comparator written at the call, on a value that is no
// typed array: the comparator's rule is a typed array's, found by the
// receiver's proved type, never by the method's name, so these parameters
// take no type. The near miss is sort-records.kava.
const shelf = { sort(compare) { return compare(1, 2); } };
const order: i32 = shelf.sort((a, b) => a - b);
print_line(`${order}`);
