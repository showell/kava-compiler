Array.prototype.push = function (v) {
  this[this.length + 2] = v;
  return this.length;
};
function g(): i64 {
  const xs: i64[] = [];
  xs.push(1);
  const v: i64 = xs[0];
  return v + xs.length;
}
print_line(`${g()}`);
