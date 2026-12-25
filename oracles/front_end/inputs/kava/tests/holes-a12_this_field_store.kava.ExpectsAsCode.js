class Box {
                    
  put(k: i64): void {
    this.items[k] = 1;
  }
}
function g(): i64 {
  const b: Box = new Box();
  b.put(3);
  return b.items.length;
}
print_line(`${g()}`);
