// refused: type: a comparator takes exactly two plain parameters, the two items it compares: write `(a, b) => ...`, and read the items' parts inside it (line 8, column 13)
// A comparator that takes its items apart in its parameters: the pattern's
// names would be typed as whole items. The fix reads the parts inside the
// body. The near miss is sort-records.kava.
                                    

const people           = [{ id: 2, age: 30 }, { id: 1, age: 40 }];
people.sort(({ age }, b) => age - b.age);
print_line(`${people.length}`);
