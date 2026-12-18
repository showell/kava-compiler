// An item read at a typed record's field: the near miss of
// refused/object-untyped-index.kava.
                                         
                               

function greet(name        )         {
  return `hello ${name}`;
}

const people           = [{ name: "ada", age: 40 }];
const stats        = { oldestAt: 0 };
print_line(greet(people[stats.oldestAt].name));
