// A method called on a value of no known type: the value is why, and
// nothing says what type it holds. The near miss is
// method-typed-receiver.kava.
function made() {
  return [1, 2, 3];
}
const arr = made();
const n: i32 = arr.index_of(2);
print_line(`${n}`);
