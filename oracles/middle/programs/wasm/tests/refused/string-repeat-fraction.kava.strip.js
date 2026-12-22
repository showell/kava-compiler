// A fraction at repeat's count is refused at compile time, as any number loose code only infers is at an index or a count; the VM stops on it (JavaScript truncates it).
console.log("ab".repeat(2));
console.log("ab".repeat(1.5));
