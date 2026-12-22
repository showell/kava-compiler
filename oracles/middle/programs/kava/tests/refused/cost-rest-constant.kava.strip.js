function main(xs) {
  const [a, ...rest] = xs;
  return rest.length;
}




console.log(`${main([1, 2, 3])}`);
