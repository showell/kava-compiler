// A function body is walked after the code it can see, so its write to a
// local declared below it is held to the local's type, `number` from its
// initializer, like any other write.
function f(): void {
  x = "s";
}
let x = 1.5;
f();
const y: number = x;
print_line(`${y}`);
