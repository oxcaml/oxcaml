/* Stubs exposing OCaml blocks that live outside the GC heap.

   The blocks have a well-formed header (see [Caml_out_of_heap_header] in
   runtime/caml/mlvalues.h) marked with the [NOT_MARKABLE] color, so the
   GC never scans or moves them. Non-null values of kind [value mod external_]
   may legally point at such blocks. */

#include <caml/mlvalues.h>

/* Two out-of-heap blocks, statically allocated.

   Each holds one field containing [Val_long(42)]. Their headers are
   [Caml_out_of_heap_header 1 0]: wosize 1, tag 0, color [NOT_MARKABLE]
   (3 << HEADER_COLOR_SHIFT), so the GC will neither scan nor move them.
   The two blocks are distinct objects with equal contents. */

const value external_out_of_heap_test_block_a[2] = {
  Caml_out_of_heap_header(1, 0),
  Val_long(42),
};

const value external_out_of_heap_test_block_b[2] = {
  Caml_out_of_heap_header(1, 0),
  Val_long(42),
};

/* A tagged immediate, for comparison against the blocks above. */

value external_out_of_heap_test_get_block(value unit)
{
  (void)unit;
  return Val_hp(external_out_of_heap_test_block_a);
}

/* A second, distinct out-of-heap block with the same contents. */

value external_out_of_heap_test_get_block2(value unit)
{
  (void)unit;
  return Val_hp(external_out_of_heap_test_block_b);
}

value external_out_of_heap_test_get_immediate(value unit)
{
  (void)unit;
  return Val_long(42);
}

/* Read the header tag of the value, as the runtime does. On the
   out-of-heap blocks this is 0. */

value external_out_of_heap_test_read_tag(value v)
{
  return Val_long(Tag_hd(Hd_val(v)));
}

/* Read field 0 of the value. Only valid on blocks. */

value external_out_of_heap_test_read_field(value v)
{
  return Field(v, 0);
}
