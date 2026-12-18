// refused: unsupported: calling the builtin `Object` (line 3)
// node calls it ([String: '3']); a `try` must not catch a TypeError node never throws.
try { console.log(Object("3")); } catch (e) { console.log("caught", e.message); }
