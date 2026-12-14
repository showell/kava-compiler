// refused: `xs` is owned, and this use would share it: hand it over (`own xs`) or lend it (`lent xs`) (line 4, column 6)
function size(list) { return list.length; }
    let xs = [1, 2];
size(xs);
