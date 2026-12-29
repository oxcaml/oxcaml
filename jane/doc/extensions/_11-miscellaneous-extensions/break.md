---
layout: documentation-page
collectionName: Miscellaneous extensions
title: Break
---

# Break

The _loop control_ extension allows you to use `break_` to immediately exit from
`for` and `while` loops. For example:

```ocaml
let find a p =
  let mutable found = None in
  for i = 0 to Array.length a - 1 do
    if p a.(i) then (found <- Some a.(i); break_)
  done;
  found
```

When loop execution reaches the `break_`, it jumps to the `found` after the end
of the loop, rather than moving on to the next iteration.

Note that `break_` can have any type, so this example will typecheck and print
just one `"outer"`.

```ocaml
let () =
  for i = 0 to 10 do
    print_endline "outer";
    for j = break_ to 10 do
      print_endline "inner"
    done
  done
```

There are some restrictions on where you can write `break_`: it must be inside a
loop, and it cannot be separated from that loop by a closure. For example, each
of the usages of `break_` in this example is rejected:

```ocaml
let () =
  break_;
  for i = break_ to 10 do
    let f () = break_ in
    f ()
  done
```
