// An object's own `push` is its own: it exempts no known array's `push`
// from the array's arity.
const box = { push: (x) => x };
print_line(`${box.push(5)}`);
const xs = [1];
xs.push(1, 2);
print_line(`${xs}`);
