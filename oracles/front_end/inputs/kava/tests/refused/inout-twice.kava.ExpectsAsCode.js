function append(inout xs: number[], ys: number[]): void {
  for (const y of ys) xs.push(y);
}
own let items: number[] = [1];
append(inout items, items);
