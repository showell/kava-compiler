// refused: type: `people[0]` is { name: string, age: i32 }, and `compare` is a function value, which Kava can't type yet, so untyped code could change it: call the function by its own name, or keep a closure's state in a record and pass it to named functions (line 12, column 15)
// A function passed as an argument and called by its parameter's name,
// given a typed record. The near miss is closure-state.kava, whose `byAge`
// is called by its own name.
                                         

function byAge(a, b) {
  return a.age - b.age;
}

function first(people          , compare)         {
  if (compare(people[0], people[1]) <= 0) return people[0].name;
  return people[1].name;
}

const people           = [{ name: "ada", age: 40 }, { name: "bo", age: 30 }];
print_line(`${first(people, byAge)}`);
