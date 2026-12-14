// Appends and a move at the top level and in a function declared between them: the order says when the walk reaches a function's body.
let top = "";
top += "t";
function inner() {
  let s = "";
  s += "i";
  return s;
}
top = top + inner();
console.log(top);
