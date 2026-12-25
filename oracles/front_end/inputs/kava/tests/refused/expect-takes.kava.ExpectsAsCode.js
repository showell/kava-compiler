const m = new Map();
m.set("a", 1);
expect m.take("a") === 1;
print_line(`${m.size}`);
