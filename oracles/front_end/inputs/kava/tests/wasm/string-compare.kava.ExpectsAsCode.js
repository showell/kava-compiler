// `===` and `!==` of strings: the same text made two ways, texts of one
// length that differ, a prefix, and a number written as a string.
let a         = "abc";
let b         = "ab" + "c";
print_line(`${a === b ? 1 : 0} ${a !== b ? 1 : 0}`);
print_line(`${"abd" === a ? 1 : 0} ${"ab" === a ? 1 : 0} ${"" === "" ? 1 : 0}`);
print_line(`${"1" === `${1}` ? 1 : 0} ${`${1}` !== "1" ? 1 : 0}`);
let hits      = 0;
let word         = "";
for (let i      = 0; i < 6; i++) {
  word += "z";
  if (word === "zzzz") hits = hits + 10;
  if (word !== "zz") hits++;
}
print_line(`${hits}`);
switch (b) {
  case "ab":
    print_line("no");
    break;
  case "abc":
    print_line("yes");
    break;
}
