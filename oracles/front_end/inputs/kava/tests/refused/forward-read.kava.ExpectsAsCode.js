// General policy: a `let`'s, a `const`'s or a class's read before its declaration, in straight-line code, throws in node.
function clamp(x: i32, most: i32): i32 {
  return math_min(x, most);
}
print_line(`${clamp(5, limit)}`);
const limit: i32 = 3;
