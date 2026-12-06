#include <stdlib.h>
#include <string.h>

#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/fail.h>
#include <caml/minor_gc.h>

static void free_extent(void *base, size_t size)
{
  (void)size;
  free(base);
}

value pinned_ptr_copy_into_extent(value v)
{
  CAMLparam1(v);
  /* Empty the minor heap first to guarantee that we don't need to call
     [caml_modify] in order to write to the heap extent. */
  caml_minor_collection();
  size_t size = Bsize_wsize(Whsize_val(v));
  void *base = malloc(size);
  if (base == NULL)
    caml_failwith("pinned_ptr_copy_into_extent: out of memory");
  memcpy(base, (void *)Hp_val(v), size);
  caml_add_blocks_to_heap(base, size, free_extent);
  CAMLreturn(Val_hp(base));
}
