class C {
  f(a = 1) {
    return a;
  }
}
print_line(`${new C().f(2)}`);
