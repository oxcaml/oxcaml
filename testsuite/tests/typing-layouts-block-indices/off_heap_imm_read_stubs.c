#include "caml/mlvalues.h"

static int64_t cell;

intnat test_acquire(value unit)
{
  cell = 42;
  return (intnat) &cell;
}

/* Overwriting the memory stands in for freeing or unmapping it. */
value test_release(value unit)
{
  cell = 0;
  return Val_int(1);
}
