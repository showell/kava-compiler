class Counter {
  constructor(start = 0) {
    this.count = start;
  }
}
print_line(`${new Counter(2).count}`);
