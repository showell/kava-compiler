// A method's count is judged by its name, on any receiver
// (Builtin_table.signature), but a name the program writes as a method
// of its own (`slice` here) is the program's: a call of it may be its own.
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
print_line(`${n.to_string(16)}`);
