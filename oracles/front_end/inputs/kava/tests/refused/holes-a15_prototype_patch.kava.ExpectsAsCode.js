Array.prototype.push = function (v) {
  this[this.length + 2] = v;
  return this.length;
};
function g()      {
  const xs        = [];
  xs.push(1);
  const v      = xs[0];
  return v + xs.length;
}
print_line(`${g()}`);
