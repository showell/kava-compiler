// refused: `invariant` isn't enforced yet, so a program can't use it (line 3, column 3)
class Counter {
                            
  constructor() {
    this.count = 0;
  }
}
console.log(new Counter().count);
