class C {
             
}
function g(): i64 {
  const c: C = new C();
  [c.n] = ["s"];
  return c.n + 1;
}
print_line(`${g()}`);
