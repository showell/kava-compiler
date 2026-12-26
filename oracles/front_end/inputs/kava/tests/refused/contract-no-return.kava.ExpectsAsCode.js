function settle(x) ensures result >= 0 {
  if (x >= 0) return 1;
}
print_line(`${settle(1)}`);
