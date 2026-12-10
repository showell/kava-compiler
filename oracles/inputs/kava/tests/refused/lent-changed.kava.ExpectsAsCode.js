// refused: `cart` is lent, and `push` would change it: lend it for change instead (`inout cart`) (line 3, column 3)
function count(     cart          , item        )      {
  cart.push(item);
  return cart.length;
}
    let cart           = [];
console.log(count(     cart, "apples"));
