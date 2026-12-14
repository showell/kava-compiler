function grow(xs       )      {
  xs?.push(1);
  const n      = xs?.length;
  return n + xs?.indexOf(1);
}
console.log(grow([0]));
