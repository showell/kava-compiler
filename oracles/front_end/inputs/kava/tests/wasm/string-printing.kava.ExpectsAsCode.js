// Strings and numbers printed in one template, the empty string, text that
// isn't ASCII, and a string with spaces and a tab inside.
print_line(`a ${1} b ${-0} ${NaN}`);
print_line(`${1} two ${3}`);
print_line("");
print_line(` `);
print_line(`x `);
print_line(`héllo wörld 日本 😀`);
print_line(`tab\there   spaced  `);
let total      = 0;
for (let i      = 1; i <= 3; ++i) {
  total += i;
  print_line(`${"step " + i + ":"} ${total}`);
}
