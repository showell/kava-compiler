// A comparator's answer must be a number: the near miss of
// comparator-integer.kava.
                                        

function nameOf(a        )         {
  return a.name;
}

const people           = [{ id: 2, name: "bo" }, { id: 1, name: "ada" }];
people.sort((a, b) => nameOf(a));
print_line(`${people.length}`);
