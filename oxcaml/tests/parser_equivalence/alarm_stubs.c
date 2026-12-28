#include <unistd.h>
#include <caml/mlvalues.h>

value parser_equivalence_alarm(value seconds)
{
  alarm(Int_val(seconds));
  return Val_unit;
}
