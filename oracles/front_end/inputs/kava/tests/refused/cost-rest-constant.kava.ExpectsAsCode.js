function main(xs)               {
  const [a, ...rest] = xs;
  return rest.length;
}

              
                    
 
print_line(`${main([1, 2, 3])}`);
