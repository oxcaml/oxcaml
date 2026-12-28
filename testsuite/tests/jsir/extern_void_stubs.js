//Provides: void_to_void
function void_to_void() {
  if (arguments.length !== 0) throw new Error("void_to_void: bad arguments");
  return 0;
}

//Provides: void_to_seven
function void_to_seven() {
  if (arguments.length !== 0) throw new Error("void_to_seven: bad arguments");
  return 7;
}

//Provides: seven_to_void
function seven_to_void(seven) {
  if (arguments.length !== 1 || seven !== 7)
    throw new Error("seven_to_void: bad arguments");
  return 0;
}

//Provides: six_to_seven
function six_to_seven(six) {
  if (arguments.length !== 1 || six !== 6)
    throw new Error("six_to_seven: bad arguments");
  return 7;
}

//Provides: six_to_seven_to_eight
function six_to_seven_to_eight(six, seven) {
  if (arguments.length !== 2 || six !== 6 || seven !== 7)
    throw new Error("six_to_seven_to_eight: bad arguments");
  return 8;
}
