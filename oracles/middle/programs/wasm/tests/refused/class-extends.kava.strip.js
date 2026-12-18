// refused: not compiled yet: a value that is not a number, an integer, a boolean, a string, an array, an object, a Map or a Set (line 2, column 1)
class P {
  constructor(x) {
    this.x = x;
  }
}
class Q extends P {
  constructor(x) {
    super(x);
    this.y = 2;
  }
}
console.log(`${new Q(1).y}`);
