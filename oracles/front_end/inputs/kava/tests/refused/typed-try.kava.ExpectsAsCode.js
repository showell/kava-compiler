// General policy: typed code has no exceptions (the campfire port, canvas/campfire/campfire.kava, uses none).
function add(a: i32, b: i32): i32 {
  try {
    return a + b;
  } catch (e) {
    return 0;
  }
}
print_line(`${add(1, 2)}`);
