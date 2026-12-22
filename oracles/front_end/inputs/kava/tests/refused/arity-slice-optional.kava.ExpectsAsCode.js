// An optional call `xs?.slice(1)` of a known array is judged as `xs.slice(1)` is.
const xs = [1, 2];
print_line(`${xs?.slice(1)}`);
