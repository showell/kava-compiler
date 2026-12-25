// A comparator's answer must be a number: the near miss of
// comparator-integer.kava.
type Person = { id: i64, name: string };

function nameOf(a: Person): string {
  return a.name;
}

const people: Person[] = [{ id: 2, name: "bo" }, { id: 1, name: "ada" }];
people.sort((a, b) => nameOf(a));
print_line(`${people.length}`);
