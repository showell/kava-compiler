// A subclass's field of its parent's name keeps its parent's type: `a.n` of
// an `A` is proved an i32.
class A {
             
}
class B extends A {
                  
}
function f(a   )      {
  return a.n;
}
print_line(`${f(new B())}`);
