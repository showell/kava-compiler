// refused: type: a comparator answers a number, which `sort` orders by, and `nameOf(a)` isn't one: write `(a, b) => a - b`, or `a < b ? -1 : 1` (line 11, column 23)
// A comparator's answer must be a number: the near miss of
// comparator-integer.kava.
                                        

function nameOf(a        )         {
  return a.name;
}

const people           = [{ id: 2, name: "bo" }, { id: 1, name: "ada" }];
people.sort((a, b) => nameOf(a));
print_line(`${people.length}`);
