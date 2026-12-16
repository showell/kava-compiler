// The method path: a class with 3 fields, 100,000 method calls that read and
// write this.x.
class Counter {
  constructor() {
    this.x = 0;
    this.y = 1;
    this.z = 2;
  }
  step(k) {
    this.x = this.x + k;
    this.y = this.y + (this.x % 7);
    this.z = this.z + this.y - this.x;
    return this.x;
  }
}
const counter = new Counter();
let last = 0;
for (let i = 0; i < 100000; i++) last = counter.step(i % 13);
console.log(last, counter.x, counter.y, counter.z);
