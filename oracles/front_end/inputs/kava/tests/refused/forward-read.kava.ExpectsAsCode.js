// General policy: a `let`'s, a `const`'s or a class's read before its declaration, in straight-line code, throws in node.
function clamp(x     , most     )      {
  return math_min(x, most);
}
print_line(`${clamp(5, limit)}`);
const limit      = 3;
