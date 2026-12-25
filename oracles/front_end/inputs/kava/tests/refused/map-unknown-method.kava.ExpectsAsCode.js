// A Map's methods the type rules don't know are refused, naming those they do.
const m: Map<string, i32> = new Map();
m.for_each((v, k) => print_line(`${k} ${v}`));
