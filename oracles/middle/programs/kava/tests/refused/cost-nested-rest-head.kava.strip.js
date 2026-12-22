function main(grid) {
  let t = 0;
  for (const [...rest] of grid) ++t;
  return t;
}



console.log(`${main([[1, 2], [3]])}`);
