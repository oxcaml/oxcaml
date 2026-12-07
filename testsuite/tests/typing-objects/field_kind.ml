(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

type _ t = Int : int t;;
[%%expect.type {|

type _ t = Int : int t
|}]

let o =
  object (self)
    method private x = 3
    method m : type a. a t -> a = fun Int -> (self#x : int)
  end;;
[%%expect.type {|
val o : < m : 'a. 'a t -> 'a >
|}]

let o' =
  object (self : 's)
    method private x = 3
    method m : type a. a t -> 's -> a = fun Int other -> (other#x : int)
  end;;

let aargh = assert (o'#m Int o' = 3);;
[%%expect.warn {|
Lines 2-5, characters 2-5:
2 | ..object (self : 's)
3 |     method private x = 3
4 |     method m : type a. a t -> 's -> a = fun Int other -> (other#x : int)
5 |   end..
Warning 15 [implicit-public-methods]: the following private methods were made
  public implicitly: "x".
|}]
[%%expect.type {|
val o' : < m : 'a. 'a t -> 'b -> 'a; x : int > as 'b
val aargh : unit
|}]

let o2 =
  object (self : 's)
    method private x = 3
    method m : 's -> int = fun other -> (other#x : int)
  end;;
[%%expect.warn {|
Lines 2-5, characters 2-5:
2 | ..object (self : 's)
3 |     method private x = 3
4 |     method m : 's -> int = fun other -> (other#x : int)
5 |   end..
Warning 15 [implicit-public-methods]: the following private methods were made
  public implicitly: "x".
|}]
[%%expect.type {|
val o2 : < m : 'a -> int; x : int > as 'a
|}]

let o3 =
  object (self : 's)
    method private x = 3
    method m : 's -> int = fun other ->
      let module M = struct let other = other end in (M.other#x : int)
  end;;

let aargh = assert (o3#m o3 = 3);;
[%%expect.warn {|
Lines 2-6, characters 2-5:
2 | ..object (self : 's)
3 |     method private x = 3
4 |     method m : 's -> int = fun other ->
5 |       let module M = struct let other = other end in (M.other#x : int)
6 |   end..
Warning 15 [implicit-public-methods]: the following private methods were made
  public implicitly: "x".
|}]
[%%expect.type {|
val o3 : < m : 'a -> int; x : int > as 'a
val aargh : unit
|}]
