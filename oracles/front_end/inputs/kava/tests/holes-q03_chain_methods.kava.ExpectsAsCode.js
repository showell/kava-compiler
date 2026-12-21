function grow(xs       )      {
  xs?.push(1);
  const n      = xs?.length;
  return n + xs?.index_of(1);
}
print_line(`${grow([0])}`);
