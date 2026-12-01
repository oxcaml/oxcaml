/* The stub of testsuite/tests/frame-pointers/stack_realloc_.c, compiled with
   -fomit-frame-pointer by the test that uses it (see stub_invariant.ml). */

#define CAML_NAME_SPACE
#include <sys/resource.h>
#include <caml/mlvalues.h>
#include <caml/fail.h>
#include <caml/callback.h>

/* The program of that test ends on a failed assertion of the runtime, which
   is a fatal signal, on purpose: it leaves no core dump. This runs when the
   program starts, and leaves c_fun as it is. */
__attribute__((constructor))
static void no_core_dump(void)
{
  struct rlimit none = { 0, 0 };
  setrlimit(RLIMIT_CORE, &none);
}

value c_fun(void)
{
  const value *callback = caml_named_value("callback");

  value v = caml_callback(*callback, Val_unit);

  if (Is_exception_result(v))
    return Val_long(-1);

  return Val_long(Long_val(v) + 1);
}
