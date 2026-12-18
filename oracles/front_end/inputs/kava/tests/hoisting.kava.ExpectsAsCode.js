// Functions and type aliases are hoisted, so a call or a type may come
// before its declaration; a function's body may read a `const` declared
// after it, since it runs when it is called (general policy: only
// straight-line reads before a declaration are refused).
const first       = { a: 2, b: 3 };
print_line(`${double(first.a)}`);
                               
function double(x     )      {
  return x * 2;
}
function sum(p      )      {
  return p.a + p.b + extra;
}
const extra      = 1;
print_line(`${sum(first)}`);
