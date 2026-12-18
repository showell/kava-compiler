// An owned string appended in its own function, then appended in a closure that captures it: the closure's is no append of the string's owner.
let s = "";
s += "a";
const add = () => {
  s += "b";
  return s.length;
};
console.log(`${add()}`);
