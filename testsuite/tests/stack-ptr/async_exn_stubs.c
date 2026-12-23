#include <caml/callback.h>
#include <caml/mlvalues.h>

value callback_ignoring_exn(value f)
{
  caml_callback_exn(f, Val_unit);
  return Val_unit;
}
