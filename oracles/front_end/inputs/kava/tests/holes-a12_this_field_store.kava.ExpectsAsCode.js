class Box {
                    
  put(k     )       {
    this.items[k] = 1;
  }
}
function g()      {
  const b      = new Box();
  b.put(3);
  return b.items.length;
}
print_line(`${g()}`);
