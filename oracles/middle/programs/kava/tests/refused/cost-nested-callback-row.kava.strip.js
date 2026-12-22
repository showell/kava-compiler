function main(grid) {
  let t = 0;
  grid.forEach((row) => {
    for (const c of row) ++t;
  });
  return t;
}



console.log(`${main(["ab", "c"])}`);
