class Box {
                    
  put(k     )       {
    this.items[k] = "s";
  }
}
function g()      {
  const b      = new Box();
  b.put(0);
  return b.items.length;
}
print_line(`${g()}`);
