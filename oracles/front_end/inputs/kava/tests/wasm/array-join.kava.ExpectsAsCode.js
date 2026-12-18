// An array of strings' `join` of a string separator: none, one and many
// items, an empty separator and a long one, items pushed in a loop, items
// and separators past ASCII (each `.length` the UTF-16 units the joined
// string counts), and a joined string joined again.
function digits(n     )           {
  const parts           = [];
  for (let i      = 0; i < n; i++) parts.push("" + i);
  return parts;
}

const words           = ["one", "two", "three"];
print_line(`${words.join(", ")} ${words.join("").length} ${words.join(" -- ")}`);
print_line(`${["solo"].join("+")} ${["", ""].join("|")} ${["", "", ""].join("").length}`);
const empty           = digits(0);
print_line(`${"[" + empty.join(",") + "]"} ${empty.join(",").length}`);
print_line(`${digits(12).join("")} ${digits(12).join("").length}`);
print_line(digits(5).join(" < "));
const odd           = ["é", "日本", "😀", "a"];
print_line(`${odd.join("·")} ${odd.join("·").length} ${odd.join("😀").length}`);
const twice           = [words.join("/"), odd.join(""), digits(3).join("")];
print_line(`${twice.join(" | ")} ${twice.join(" | ").length}`);
