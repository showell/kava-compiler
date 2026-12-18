// A method called on a typed array: the near miss of
// refused/method-untyped-receiver.kava.
const arr        = [1, 2, 3];
const n      = arr.indexOf(2);
print_line(`${n}`);
