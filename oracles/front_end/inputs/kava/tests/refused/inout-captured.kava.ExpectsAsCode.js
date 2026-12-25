function later(inout xs) {
  return () => xs.length;
}
let items = [1];
later(      items);
