// An inferred array may reach untyped code, so it fits no typed place: the
// near miss of inferred-array.kava.
function first(xs          )         {
  return xs.join("");
}
const words = ["a", "b"];
print_line(`${first(words)}`);
