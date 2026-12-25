// A class with no methods: its instance's one field, set by its constructor and read.
class P {
             
  constructor(x: i32) {
    this.x = x;
  }
}
print_line(`${new P(1).x}`);
