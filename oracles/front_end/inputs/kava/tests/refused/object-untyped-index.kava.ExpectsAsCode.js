// refused: type: `people[stats.oldestAt].name` has no known type (`stats` is an object written with no type), and `greet`'s parameter `name` is string: give `stats` a record type where it is written: `const stats: { <field>: <type>, ... } = { ... }` (line 13, column 21)
// An item read at a property of an object written with no type: the object
// is why the read has no type, so the refusal names it. The near miss,
// the object typed, is record-index.kava.
                                         

function greet(name        )         {
  return `hello ${name}`;
}

const people           = [{ name: "ada", age: 40 }];
const stats = { oldestAt: 0 };
print_line(`${greet(people[stats.oldestAt].name)}`);
