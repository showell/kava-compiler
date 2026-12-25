function append(      xs: number[], ys: number[]): void {
  for (const y of ys) xs.push(y);
}
    let items: number[] = [1];
append(      items, items);
