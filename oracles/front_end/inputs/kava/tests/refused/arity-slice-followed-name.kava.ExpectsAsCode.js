// `t` is written only with `s`, which is written only with a string
// literal, so `t` is a known string.
const s = "abc";
const t = s;
print_line(`${t.slice(1)}`);
