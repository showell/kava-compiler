function f(o) {
  const xs: number[] = [1];
  o.keep(xs);
}
f({ keep: (v) => v });
