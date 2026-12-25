class Box {
                    
  put(k: i64): void {
    this.items[k] = "s";
  }
}
function g(): i64 {
  const b: Box = new Box();
  b.put(0);
  return b.items.length;
}
print_line(`${g()}`);
