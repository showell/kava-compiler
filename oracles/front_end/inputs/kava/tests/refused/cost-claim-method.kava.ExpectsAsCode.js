// A claim on a method isn't enforced yet: its call isn't found by a
// name, so no claim of a method is measured. Refused by name.
class Bag {
  total(xs): i64                        {
    let s: i64 = 0;
    for (const x of xs) s += x;
    return s;
  }
}

print_line(`${new Bag().total([1, 2])}`);
