// refused: type: `arr.index_of(2)` has no known type (it is a method called on `arr`, which has no known type), and `n` is i32: type `arr` where it comes from, as the type it holds (line 9, column 16)
// A method called on a value of no known type: the value is why, and
// nothing says what type it holds. The near miss is
// method-typed-receiver.kava.
function made() {
  return [1, 2, 3];
}
const arr = made();
const n      = arr.index_of(2);
print_line(`${n}`);
