// refused: `m.get(...)` is lent by `m`, and this use would keep it: use it in place, or take it out (`m.take(k)`) (line 8, column 13)
function first(     m) {
  return 0;
}
    const m = new Map();
    let row = [1];
m.set("a",     row);
const got = m.get("a");
print_line(`${got} ${first(     m)}`);
