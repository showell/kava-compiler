// refused: not compiled yet: `"ab".repeat(1.5)` reads at `1.5`, which is number, no integer: an index is a whole number, and a read outside the string or array traps: type the index `i32` where it is declared, or convert it: `to_i32(...)` (line 4, column 23)
// A fraction at repeat's count is refused at compile time, as any number loose code only infers is at an index or a count; the VM stops on it (JavaScript truncates it).
console.log("ab".repeat(2));
console.log("ab".repeat(1.5));
