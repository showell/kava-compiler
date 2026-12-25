function f(s: string): string {
  const z = encodeURIComponent(s);
  return s;
}
print_line(`${f("a b")}`);
