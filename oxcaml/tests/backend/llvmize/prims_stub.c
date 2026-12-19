#include <string.h>
#include <caml/mlvalues.h>

intnat noalloc_add(intnat x, intnat y) { return x + y; }

double noalloc_scale(double x, intnat n) { return x * (double)n; }

/* Weighted, so that the order of the arguments matters. */
intnat noalloc_sum8(intnat x1, intnat x2, intnat x3, intnat x4, intnat x5,
                    intnat x6, intnat x7, intnat x8)
{
  return x1 + 10 * x2 + 100 * x3 + 1000 * x4 + 10000 * x5 + 100000 * x6
         + 1000000 * x7 + 10000000 * x8;
}

value noalloc_fill(char *p, intnat c, intnat n)
{
  memset(p, (int)c, (size_t)n);
  return Val_unit;
}

intnat noalloc_sum3(unsigned char *p, intnat x, unsigned char *q, intnat y,
                    unsigned char *r)
{
  return (intnat)*p * x + (intnat)*q * y + (intnat)*r;
}
