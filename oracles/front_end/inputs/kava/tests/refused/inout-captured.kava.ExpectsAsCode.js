function later(      xs) {
  return () => xs.length;
}
let items = [1];
later(      items);
