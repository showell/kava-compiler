// Each typed place takes `2`, spelled as an integer: the near miss of
// refused/literal-*.kava, where `2.0`, `2.` and `2e0` are refused.
const i      = 2;
let j      = 2;
j = j + 1;
function f(n     )      {
  return n;
}
class C {
             
}
function g()      {
  return 2;
}
const xs        = [1, 2];
const k      = 3;
print_line(`${i} ${j} ${f(2)} ${new C().n} ${g()} ${xs.length} ${k < 2}`);
