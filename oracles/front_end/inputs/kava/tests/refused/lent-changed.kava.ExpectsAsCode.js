function count(     cart: string[], item: string): i64 {
  cart.push(item);
  return cart.length;
}
    let cart: string[] = [];
print_line(`${count(     cart, "apples")}`);
