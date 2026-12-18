// refused: type: `B()` is B, and `a` is A: type `a` as `B` (line 8, column 18)
class A {
                
}
class B {
                
}
const a    = new B();
print_line(`${a}`);
