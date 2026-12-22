// An item read at a property of an object written with no type: the object
// is why the read has no type, so the refusal names it. The near miss,
// the object typed, is record-index.kava.
type Person = { name: string, age: i32 };

function greet(name: string): string {
  return `hello ${name}`;
}

const people: Person[] = [{ name: "ada", age: 40 }];
const stats = { oldestAt: 0 };
print_line(`${greet(people[stats.oldestAt].name)}`);
