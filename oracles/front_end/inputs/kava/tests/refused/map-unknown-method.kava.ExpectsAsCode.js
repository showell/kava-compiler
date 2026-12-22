// A Map's methods the type rules don't know are refused, naming those they do.
const m                   = new Map();
m.for_each((v, k) => print_line(`${k} ${v}`));
