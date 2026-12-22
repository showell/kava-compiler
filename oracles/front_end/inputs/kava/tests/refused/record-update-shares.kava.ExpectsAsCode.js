// A record update would share a field that can change.
                                        
const one      = { items: [1], count: 1 };
const two      = { ...one, count: 2 };
print_line(`${two}`);
