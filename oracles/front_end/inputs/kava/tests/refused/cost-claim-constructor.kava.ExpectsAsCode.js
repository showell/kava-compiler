// A claim on a constructor isn't enforced yet, refused by name.
class Bag {
  constructor(xs)                        {
    let s: i64 = 0;
    for (const x of xs) s += x;
    this.s = s;
  }
}

print_line(`${new Bag([1, 2]).s}`);
