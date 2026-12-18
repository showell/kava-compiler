// refused: a `cost` claim on a method isn't enforced yet, so a program can't use it (line 5, column 18)
// A claim on a method isn't enforced yet: its call isn't found by a
// name, so no claim of a method is measured. Refused by name.
class Bag {
  total(xs)                             {
    let s      = 0;
    for (const x of xs) s += x;
    return s;
  }
}

print_line(`${new Bag().total([1, 2])}`);
