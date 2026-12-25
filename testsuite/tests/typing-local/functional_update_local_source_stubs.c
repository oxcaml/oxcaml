#define CAML_INTERNALS

#include <caml/mlvalues.h>
#include <caml/gc.h>
#include <caml/major_gc.h>
#include <caml/shared_heap.h>

/* The test must raise an exception while the major GC is marking, and must
   write words that the GC takes for unmarked headers. The [Gc] module gives
   neither, so these stubs read the state of the runtime. */

/* Whether the major GC has started marking in the current cycle. */
value test_marking_started(value unit)
{
  (void)unit;
  return Val_bool(caml_marking_started());
}

/* An integer whose machine representation is the header of an unmarked
   major-heap block with one field and tag 1. */
value test_unmarked_header_as_int(value unit)
{
  (void)unit;
  value hd = (value)Make_header(1, 1, caml_global_heap_state.UNMARKED);
  CAMLassert(Is_long(hd));
  return hd;
}
