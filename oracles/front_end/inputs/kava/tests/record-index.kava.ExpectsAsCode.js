// An item read at a typed record's field: the near miss of
// refused/object-untyped-index.kava.
                                         
                               

function greet(name        )         {
  return `hello ${name}`;
}

const people           = [{ name: "ada", age: 40 }];
const stats        = { oldestAt: 0 };
console.log(greet(people[stats.oldestAt].name));
