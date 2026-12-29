#include <caml/mlvalues.h>

value gc_ptrtoint_seventh(value a1, value a2, value a3, value a4, value a5,
                          value a6, value a7)
{
  return a7;
}

value gc_ptrtoint_seventh_byte(value *argv, int argn) { return argv[6]; }
