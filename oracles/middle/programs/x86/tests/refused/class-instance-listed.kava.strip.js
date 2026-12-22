// stops: x86: a class's instance listed or spread is not compiled yet
class Point {
  constructor(x) {
    this.x = x;
  }
}
const copy = { ...new Point(1) };
console.log(`${copy.x}`);
