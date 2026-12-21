// Kava: own, lent and inout
// kava knows who owns each array. `own` hands a value over, and the giver
// may not touch it again; `lent` lends it to read, and `inout` lends it to
// change in place. kava proves before the program runs that no value is used
// after it was handed over and that no loan is misused, then strips the words
// out, and the interpreter runs the plain JavaScript that is left.
//
// Scan down to the CHANGE markers: each names a one-line edit kava refuses.

// Puts an item in the cart, which it borrows to change.
function add(cart, item) {
  cart.push(item);
}

// How many times the item is in the cart, which it borrows to read.
function count(cart, item) {
  let n = 0;
  // CHANGE: `n++` to `cart.push(item)`, and kava refuses: `cart` is lent
  // to read here, and a push would change it.
  for (const c of cart) if (c === item) ++n;
  return n;
}

// The cart, which it takes for good, as one line.
function checkout(cart) {
  let receipt = "";
  for (const c of cart) receipt += c + " ";
  return receipt;
}

let cart = [];
add(cart, "apples");
add(cart, "bread");
add(cart, "apples");
console.log(`apples: ${count(cart, "apples")}`);
console.log(`the cart holds ${cart.length} items`);
// CHANGE: drop `own`, and kava refuses: a handover is said at the call,
// so the reader sees the cart go.
const receipt = checkout(cart);
// CHANGE: add `, cart.length` after `receipt`, and kava refuses: `checkout`
// took the cart, so it is spent here and no longer ours to read.
console.log(`receipt: ${receipt}`);
