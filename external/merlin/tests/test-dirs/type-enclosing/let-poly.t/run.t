Test type-enclosing inside the bodies of [let poly_] bindings.

  $ file="let_poly.ml"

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
  >     | jq -r '.value[] | "\(.start.line):\(.start.col)-\(.end.line):\(.end.col) : \(.type)"'
  > }

The parameter and body of a top-level [let poly_] function:

  $ hover 1 13
  let poly_ id x = x
               ^
  1:13-1:14 : 'a
  1:13-1:18 : 'a -> 'a
  1:13-1:18 : 'a -> 'a

  $ hover 1 17
  let poly_ id x = x
                   ^
  1:17-1:18 : 'a
  1:13-1:18 : 'a -> 'a
  1:13-1:18 : 'a -> 'a

  $ hover 2 22
  let poly_ apply f x = f x
                        ^
  2:22-2:23 : 'a -> 'b
  2:22-2:25 : 'a
  2:16-2:25 : ('a -> 'b) -> 'a -> 'b
  2:16-2:25 : ('a -> 'b) -> 'a -> 'b

The body of a local [let poly_] function, and a use of it:

  $ hover 4 20
    let poly_ id' x = x in
                      ^
  4:20-4:21 : 'a
  4:16-4:21 : 'a -> 'a
  4:16-4:21 : 'a -> 'a
  4:2-5:8 : int
  3:10-5:8 : unit -> int

  $ hover 5 3
    id' 42
     ^
  5:2-5:5 : 'a -> 'a
  5:2-5:5 : int -> int
  5:2-5:5 : int -> int
  5:2-5:8 : int
  4:2-5:8 : int
  3:10-5:8 : unit -> int

A [let poly_] function written with an explicit [fun], with a [let] in its
body:

  $ hover 7 6
    let y = (x, 1) in
        ^
  7:6-7:7 : 'a * int
  7:2-8:3 : 'a * int
  6:14-8:3 : 'a -> 'a * int
  6:14-8:3 : 'a -> 'a * int

  $ hover 7 11
    let y = (x, 1) in
             ^
  7:11-7:12 : 'a
  7:10-7:16 : 'a * int
  7:2-8:3 : 'a * int
  6:14-8:3 : 'a -> 'a * int
  6:14-8:3 : 'a -> 'a * int

  $ hover 8 2
    y
    ^
  8:2-8:3 : 'a * int
  7:2-8:3 : 'a * int
  6:14-8:3 : 'a -> 'a * int
  6:14-8:3 : 'a -> 'a * int
