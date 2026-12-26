function index(n: i32): i32 requires n >= 0 {
  return n;
}
function source(): i32 {
  return 3;
}
print_line(`${index(source())}`);
