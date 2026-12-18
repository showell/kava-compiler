// refused: a `cost` claim on a constructor isn't enforced yet, so a program can't use it (line 4, column 19)
// A claim on a constructor isn't enforced yet, refused by name.
class Bag {
  constructor(xs)                        {
    let s      = 0;
    for (const x of xs) s += x;
    this.s = s;
  }
}

print_line(`${new Bag([1, 2]).s}`);
