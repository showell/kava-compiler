function f(xs          )         {
  return xs.slice(0, xs.length).sort((p, q) => p > q).join(",");
}
print_line(`${f([5, 1, 4])}`);
