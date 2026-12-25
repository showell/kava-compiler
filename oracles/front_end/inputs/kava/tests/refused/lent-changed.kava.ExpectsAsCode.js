function count(lent cart: string[], item: string): i64 {
  cart.push(item);
  return cart.length;
}
own let cart: string[] = [];
print_line(`${count(lent cart, "apples")}`);
