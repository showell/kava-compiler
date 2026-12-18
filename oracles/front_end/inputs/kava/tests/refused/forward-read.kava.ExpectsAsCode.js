// refused: `limit` is read here, but it is declared at line 7; JavaScript throws if it's read before then: move the declaration above this read (line 6, column 24)
// General policy: a `let`'s, a `const`'s or a class's read before its declaration, in straight-line code, throws in node.
function clamp(x     , most     )      {
  return Math.min(x, most);
}
print_line(`${clamp(5, limit)}`);
const limit      = 3;
