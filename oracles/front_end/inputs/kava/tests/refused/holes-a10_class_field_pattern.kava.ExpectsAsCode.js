class C {
             
}
function g()      {
  const c    = new C();
  [c.n] = ["s"];
  return c.n + 1;
}
print_line(`${g()}`);
