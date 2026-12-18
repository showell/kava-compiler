// A program with no types has a method's count judged only where its
// receiver is known to be an array or a string (KavaRules.arity_held):
// a receiver of any other kind, or of none kava can read, is never
// judged by the method's name.
function tail(v) {
  return v.slice(1);
}
print_line(`${tail({ slice: (a) => a + 1 })}`);
const o = { slice: (a) => a };
o.slice = function (a) {
  return a * 2;
};
print_line(`${o.slice(1)}`);
const n = 255;
print_line(`${n.toString(16)}`);
let t = [1, 2, 3];
t = "abc";
print_line(`${t.slice(1)}`);
