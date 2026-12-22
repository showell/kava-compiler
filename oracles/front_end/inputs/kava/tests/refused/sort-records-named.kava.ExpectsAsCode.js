// A named comparator over typed records: the rules don't see its parameters
// at the call. The near miss is sort-records.kava.
                                    

function byAge(a, b) {
  return a.age - b.age;
}

const people           = [{ id: 2, age: 30 }, { id: 1, age: 40 }];
people.sort(byAge);
print_line(`${people.length}`);
