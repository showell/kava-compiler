// refused: not compiled yet: `points` has no type kava proves: type it (`points: T[]`, T the type its items hold) (line 4, column 7)
// Objects of two shapes in one array: each item's shape would be known only
// as the program runs.
const points = [];
points.push({ x: 1, y: 2 });
points.push({ x: 1, z: 2 });
console.log(`${points.length}`);
