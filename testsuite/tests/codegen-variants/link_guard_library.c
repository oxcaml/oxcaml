#define CAML_INTERNALS
#include <dlfcn.h>
#include <stdio.h>
#include <caml/callback.h>
#include <caml/misc.h>

/* Loads the shared library that the first argument names, which contains
   OCaml code and its own runtime, starts that code with that runtime, and
   then starts the OCaml code of this program. */
int main_os(int argc, char_os **argv)
{
  void * library;
  void (* start)(char_os const * const *);
  if (argc < 2) return 2;
  library = dlopen(argv[1], RTLD_NOW | RTLD_LOCAL);
  if (library == NULL) {
    printf("%s\n", dlerror());
    return 2;
  }
  start = (void (*)(char_os const * const *)) dlsym(library, "caml_startup");
  if (start == NULL) {
    printf("%s\n", dlerror());
    return 2;
  }
  start((char_os const * const *) argv);
  caml_startup((char_os const * const *) argv);
  return 0;
}
