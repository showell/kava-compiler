function append(      xs          , ys          )       {
  for (const y of ys) xs.push(y);
}
    let items           = [1];
append(      items, items);
