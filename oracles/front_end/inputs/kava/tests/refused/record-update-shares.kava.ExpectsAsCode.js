// refused: type: a record update of `one` would share its field `items`, which can change, between the two records: build the new record's fields out (line 5, column 20)
// A record update would share a field that can change.
                                        
const one      = { items: [1], count: 1 };
const two      = { ...one, count: 2 };
print_line(`${two}`);
