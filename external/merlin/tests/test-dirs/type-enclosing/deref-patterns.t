Test hovering over the variables bound by dereference patterns.

  $ file="test.ml"

  $ print_merlin_result () {
  >   result="$1"
  >   line=$(echo "$result" | jq '.start.line')
  >   start=$(echo "$result" | jq '.start.col')
  >   end=$(echo "$result" | jq '.end.col')
  >   
  >   start_for_cut=$((start + 1))
  >   end_for_cut=$((end))
  >   value=$(sed -n "${line}p" "$file" | cut -c "${start_for_cut}-${end_for_cut}")
  >   type=$(echo "$result" | jq '.type' -r)
  >   echo "\"$value\" : \"$type\""
  > }

Print the two innermost enclosings.

  $ hover () {
  >   line="$1"
  >   col="$2"
  >   
  >   # Print the location we are hovering
  >   sed -n "${line}p" "$file"
  >   printf '%*s^\n' "$col" ''
  >   
  >   # Then print the output from Merlin
  >   $MERLIN single type-enclosing -position "$line:$col" -filename "$file" < "$file" \
  >     | jq -c ".value[]" \
  >     | head -n 2 \
  >     | while read -r result; do
  >         print_merlin_result "$result"
  >       done
  > }

  $ cat > "$file" << EOF
  > type t = { x : int }
  > let f t = match t with { x = deref_ a } -> a
  > let g t = match t with { x = 0 as deref_ a } -> Some a | _ -> None
  > EOF

The variable of a dereference pattern is an address.

  $ hover 2 36
  let f t = match t with { x = deref_ a } -> a
                                      ^
  "deref_ a" : "int"
  "{ x = deref_ a }" : "t"

  $ hover 3 41
  let g t = match t with { x = 0 as deref_ a } -> Some a | _ -> None
                                           ^
  "0 as deref_ a" : "int"
  "{ x = 0 as deref_ a }" : "t"

The dereference pattern itself has the type of the value it matches.

  $ hover 2 31
  let f t = match t with { x = deref_ a } -> a
                                 ^
  "deref_ a" : "int"
  "{ x = deref_ a }" : "t"
