// refused: not compiled yet: a value that is not a number, an integer, a boolean, a string, an array, an object, a Map or a Set (line 3, column 1)
// A class with no methods: its instance's one field, set by its constructor and read.
class P {
             
  constructor(x     ) {
    this.x = x;
  }
}
print_line(`${new P(1).x}`);
