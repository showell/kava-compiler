// refused: `keep` takes its parameter `list`, so a loan won't do: hand `items` over (`own items`) (line 4, column 25)
function keep(    list) { return list.length; }
    let items = [1, 2];
print_line(`${keep(     items)}`);
