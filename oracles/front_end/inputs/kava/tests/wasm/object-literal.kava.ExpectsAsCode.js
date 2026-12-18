// Object literals holding each kind a field holds, read back: numbers,
// booleans, strings, arrays of numbers and objects, and a key written
// twice, which keeps its first place and its last value.
const point                           = { x: 3, y: -0.5 };
print_line(`${point.x} ${point.y} ${point.x * point.y}`);
const flags                                = { on: true, off: false };
if (flags.on) print_line("on");
if (!flags.off) print_line("not off");
print_line(`${flags.on === true ? "same" : "not"} ${flags.off === flags.on ? "same" : "not"}`);
const named                                  = { name: "ada", empty: "" };
print_line(`${named.name} ${named.name.length} ${named.empty.length} ${named.name + "!"}`);
const st                                = { items: [1, 2, 3], none: [] };
print_line(`${st.items.length} ${st.items[2]} ${st.none.length}`);
const outer                                                                = { inner: { depth: 2, deeper: { depth: 3 } }, depth: 1 };
print_line(`${outer.depth} ${outer.inner.depth} ${outer.inner.deeper.depth}`);
const twice                     = { a: 1, b: 2, a: 3 };
print_line(`${twice.a} ${twice.b}`);
const empty     = {};
if (empty) print_line("an empty object is truthy");
