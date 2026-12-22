function count(     cart          , item        )      {
  cart.push(item);
  return cart.length;
}
    let cart           = [];
print_line(`${count(     cart, "apples")}`);
