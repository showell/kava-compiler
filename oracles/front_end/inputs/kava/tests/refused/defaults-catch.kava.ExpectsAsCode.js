function g() {
  return 1;
}
try {
  throw [];
} catch ([a = g()]) {
  print_line(`${a}`);
}
