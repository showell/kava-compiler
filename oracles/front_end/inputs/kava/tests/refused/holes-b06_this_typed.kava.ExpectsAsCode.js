// refused: type: `"s"` is string, and the i64[]'s item is i64: type the i64[]'s item as `string` (line 5, column 5)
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
