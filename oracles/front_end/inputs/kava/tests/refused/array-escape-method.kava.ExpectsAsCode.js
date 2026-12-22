function f(o) {
  const xs           = [1];
  o.keep(xs);
}
f({ keep: (v) => v });
