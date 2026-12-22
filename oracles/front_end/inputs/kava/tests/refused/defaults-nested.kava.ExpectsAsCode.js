function g() {
  return 1;
}
const [[a = g()] = []] = [];
print_line(`${a}`);
