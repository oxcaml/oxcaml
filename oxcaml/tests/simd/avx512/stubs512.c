
#include <caml/memory.h>
#include <caml/alloc.h>
#include <caml/simd.h>
#include <caml/callback.h>
#include <assert.h>
#include <stdint.h>

#define BUILTIN(name) \
    void name() { assert(0); }

BUILTIN(caml_vec512_unreachable);
BUILTIN(caml_mask_of_int64);
BUILTIN(caml_int64_of_mask);

// Builtin fallback symbols for the 512-bit cast and constant intrinsics. Like
// the mask builtins above, these lower to inline code and are never called;
// they only exist so the closures the compiler emits for the externals link.
BUILTIN(caml_vec512_cast);
BUILTIN(caml_vec512_low_of_vec128);
BUILTIN(caml_vec512_low_to_vec128);
BUILTIN(caml_vec512_low_of_vec256);
BUILTIN(caml_vec512_low_to_vec256);
BUILTIN(caml_int64x8_low_of_int64);
BUILTIN(caml_int64x8_low_to_int64);
BUILTIN(caml_int64x8_const1);
BUILTIN(caml_int64x8_const8);
BUILTIN(caml_float64x8_low_of_float);
BUILTIN(caml_float64x8_low_to_float);
BUILTIN(caml_float64x8_const1);
BUILTIN(caml_float64x8_const8);
BUILTIN(caml_int32x16_low_of_int32);
BUILTIN(caml_int32x16_low_to_int32);
BUILTIN(caml_int32x16_const1);
BUILTIN(caml_int16x32_low_of_int16);
BUILTIN(caml_int16x32_low_to_int16);
BUILTIN(caml_int16x32_const1);
BUILTIN(caml_int8x64_low_to_int8);
BUILTIN(caml_int8x64_const1);
BUILTIN(caml_float32x16_low_to_float32);
BUILTIN(caml_float32x16_const1);

// Call an OCaml callback from C. Compiled with AVX512 enabled, so the C side
// may use the vector/mask registers, exercising their preservation across the
// OCaml<->C boundary.
value vec512_run_callback(value f)
{
    CAMLparam1(f);
    CAMLreturn(caml_callback(f, Val_unit));
}

value vec512_run_callback_stack_args(value i0, value i1, value i2, value i3,
                                     value i4, value i5, value i6, value i7,
                                     value f)
{
    CAMLparam1(f); // Others are ints
    value args[] = {i0, i1, i2, i3, i4, i5, i6, i7};
    CAMLreturn(caml_callbackN(f, 8, args));
}

#ifdef ARCH_AVX512
#include <immintrin.h>

static int64_t extract(__m512i v, int i)
{
    int64_t tmp[8];
    _mm512_storeu_si512((void *)tmp, v);
    return tmp[i];
}

int64_t vec512_w0(__m512i v) { return extract(v, 0); }
int64_t vec512_w1(__m512i v) { return extract(v, 1); }
int64_t vec512_w2(__m512i v) { return extract(v, 2); }
int64_t vec512_w3(__m512i v) { return extract(v, 3); }
int64_t vec512_w4(__m512i v) { return extract(v, 4); }
int64_t vec512_w5(__m512i v) { return extract(v, 5); }
int64_t vec512_w6(__m512i v) { return extract(v, 6); }
int64_t vec512_w7(__m512i v) { return extract(v, 7); }

__m512i vec512_of_int64s(int64_t w0, int64_t w1, int64_t w2, int64_t w3,
                         int64_t w4, int64_t w5, int64_t w6, int64_t w7)
{
    return _mm512_set_epi64(w7, w6, w5, w4, w3, w2, w1, w0);
}

value boxed_combine512(value v0, value v1)
{
    CAMLparam2(v0, v1);

    __m512i l = Vec512_vali(v0);
    __m512i r = Vec512_vali(v1);
    __m512i result = _mm512_add_epi64(l, r);

    CAMLreturn(caml_copy_vec512i(result));
}

__m512i lots_of_vectors512(
    __m512i v0, __m512i v1, __m512i v2, __m512i v3,
    __m512i v4, __m512i v5, __m512i v6, __m512i v7,
    __m512i v8, __m512i v9, __m512i v10, __m512i v11,
    __m512i v12, __m512i v13, __m512i v14, __m512i v15)
{
    __m512i x0 = _mm512_add_epi64(v0, v1);
    __m512i x1 = _mm512_add_epi64(v2, v3);
    __m512i x2 = _mm512_add_epi64(v4, v5);
    __m512i x3 = _mm512_add_epi64(v6, v7);
    __m512i x4 = _mm512_add_epi64(v8, v9);
    __m512i x5 = _mm512_add_epi64(v10, v11);
    __m512i x6 = _mm512_add_epi64(v12, v13);
    __m512i x7 = _mm512_add_epi64(v14, v15);
    __m512i y0 = _mm512_add_epi64(x0, x1);
    __m512i y1 = _mm512_add_epi64(x2, x3);
    __m512i y2 = _mm512_add_epi64(x4, x5);
    __m512i y3 = _mm512_add_epi64(x6, x7);
    __m512i z0 = _mm512_add_epi64(y0, y1);
    __m512i z1 = _mm512_add_epi64(y2, y3);
    return _mm512_add_epi64(z0, z1);
}

int64_t mask_and(__mmask8 l, __mmask8 r)
{
    __m512i v = _mm512_maskz_mov_epi64(l, _mm512_set1_epi64(-1));
    return (int64_t)_mm512_mask_test_epi64_mask(r, v, v);
}

// A mask argument beyond the six integer argument registers, passed on the
// stack per the C ABI.
int64_t mask_stack_arg(int64_t i0, int64_t i1, int64_t i2, int64_t i3,
                       int64_t i4, int64_t i5, __mmask64 m)
{
    return i0 + i1 + i2 + i3 + i4 + i5 + (int64_t)m;
}

int64_t mask_stack_args(int64_t i0, int64_t i1, int64_t i2, int64_t i3,
                        int64_t i4, int64_t i5, __mmask64 m0, __mmask64 m1)
{
    return i0 + i1 + i2 + i3 + i4 + i5 + (int64_t)m0 + 2 * (int64_t)m1;
}

// Masks are returned as integers per the C ABI.
__mmask64 mask_ret(int64_t x)
{
    return (__mmask64)x;
}

// Masks are passed as integers per the C ABI.
int64_t mask_bits(__mmask64 m)
{
    return (int64_t)m;
}

// A mask argument beyond the integer argument registers of both x86-64 and
// arm64, passed on the stack per the C ABI.
int64_t mask_after_ints(int64_t i0, int64_t i1, int64_t i2, int64_t i3,
                        int64_t i4, int64_t i5, int64_t i6, int64_t i7,
                        __mmask64 m)
{
    return i0 + i1 + i2 + i3 + i4 + i5 + i6 + i7 + (int64_t)m;
}

// Overwrites every mask register, checking that the compiler treats them as
// destroyed at C calls.
int64_t clobber_masks(int64_t x)
{
    __asm__ volatile(
        "kxnorq %%k0, %%k0, %%k0\n\t"
        "kxnorq %%k1, %%k1, %%k1\n\t"
        "kxnorq %%k2, %%k2, %%k2\n\t"
        "kxnorq %%k3, %%k3, %%k3\n\t"
        "kxnorq %%k4, %%k4, %%k4\n\t"
        "kxnorq %%k5, %%k5, %%k5\n\t"
        "kxnorq %%k6, %%k6, %%k6\n\t"
        "kxnorq %%k7, %%k7, %%k7"
        ::: "k0", "k1", "k2", "k3", "k4", "k5", "k6", "k7");
    return x;
}

// Mixed vector/float arguments, exercising the C calling convention.
__m512i vectors_and_floats512(
    __m512i v0, double f0, __m512i v1, double f1,
    __m512i v2, double f2, __m512i v3, double f3,
    double f4, __m512i v4, __m512i v5, double f5,
    double f6, __m512i v6, __m512i v7, double f7,
    double f8, double f9, __m512i v8, __m512i v9,
    __m512i v10, double f10, double f11, double f12)
{
    __m512i x0 = _mm512_add_epi64(v0, v1);
    __m512i x1 = _mm512_add_epi64(v2, v3);
    __m512i x2 = _mm512_add_epi64(v4, v5);
    __m512i x3 = _mm512_add_epi64(v6, v7);
    __m512i x4 = _mm512_add_epi64(v8, v9);
    __m512i y0 = _mm512_add_epi64(x0, x1);
    __m512i y1 = _mm512_add_epi64(x2, x3);
    __m512i y2 = _mm512_add_epi64(v10, x4);
    __m512i z0 = _mm512_add_epi64(y0, y1);
    __m512i z = _mm512_add_epi64(z0, y2);
    double f = f0 + f1 + f2 + f3 + f4 + f5 + f6 + f7 + f8 + f9 + f10 + f11 + f12;
    return vec512_of_int64s((int64_t)f, extract(z, 0) + extract(z, 1),
                            extract(z, 2), extract(z, 3), extract(z, 4),
                            extract(z, 5), extract(z, 6), extract(z, 7));
}

// Mixed vector/float/int arguments.
__m512i vectors_and_floats_and_ints512(
    __m512i v0, double f0, __m512i v1, int64_t i0,
    __m512i v2, double f1, __m512i v3, int64_t i1,
    int64_t i2, __m512i v4, __m512i v5, double f2,
    double f3, __m512i v6, __m512i v7, int64_t i3,
    int64_t i4, double f4, __m512i v8, __m512i v9,
    __m512i v10, int64_t i5, int64_t i6, double f5)
{
    __m512i x0 = _mm512_add_epi64(v0, v1);
    __m512i x1 = _mm512_add_epi64(v2, v3);
    __m512i x2 = _mm512_add_epi64(v4, v5);
    __m512i x3 = _mm512_add_epi64(v6, v7);
    __m512i x4 = _mm512_add_epi64(v8, v9);
    __m512i y0 = _mm512_add_epi64(x0, x1);
    __m512i y1 = _mm512_add_epi64(x2, x3);
    __m512i y2 = _mm512_add_epi64(v10, x4);
    __m512i z0 = _mm512_add_epi64(y0, y1);
    __m512i z = _mm512_add_epi64(z0, y2);
    double f = f0 + f1 + f2 + f3 + f4 + f5;
    int64_t i = i0 + i1 + i2 + i3 + i4 + i5 + i6;
    return vec512_of_int64s((int64_t)f + i, extract(z, 0) + extract(z, 1),
                            extract(z, 2), extract(z, 3), extract(z, 4),
                            extract(z, 5), extract(z, 6), extract(z, 7));
}

// A vector register argument followed by stack-passed floats.
double vector_and_then_stack_floats512(
    __attribute__((unused)) __m512i v0,
    double f0, double f1, double f2, double f3,
    double f4, double f5, double f6, double f7)
{
    return f0 + f1 + f2 + f3 + f4 + f5 + f6 + f7;
}

// Unboxed products containing masks (extcall512_mask.ml)
typedef struct { __mmask64 m; int64_t i; } extcall512_mask_i64;
typedef struct { int64_t i; __mmask64 m; } extcall512_i64_mask;

extcall512_mask_i64 extcall512_ret_mask_i64(int64_t m, int64_t i)
{
    extcall512_mask_i64 res = { (__mmask64)m, i };
    return res;
}

extcall512_i64_mask extcall512_ret_i64_mask(int64_t i, int64_t m)
{
    extcall512_i64_mask res = { i, (__mmask64)m };
    return res;
}

int64_t extcall512_sum_mask_i64(extcall512_mask_i64 p)
{
    return (int64_t)p.m + 2 * p.i;
}

int64_t extcall512_sum_i64_mask(extcall512_i64_mask p)
{
    return p.i + 2 * (int64_t)p.m;
}

typedef struct { int64_t a; int64_t b; } extcall512_i64_i64;

int64_t extcall512_i64x5_mask_i64(int64_t a0, int64_t a1, int64_t a2,
                                  int64_t a3, int64_t a4,
                                  extcall512_mask_i64 p)
{
    return a0 + 2 * a1 + 4 * a2 + 8 * a3 + 16 * a4 + 32 * (int64_t)p.m
        + 64 * p.i;
}

int64_t extcall512_i64x4_mask_pair(int64_t a0, int64_t a1, int64_t a2,
                                   int64_t a3, __mmask64 m,
                                   extcall512_i64_i64 p)
{
    return a0 + 2 * a1 + 4 * a2 + 8 * a3 + 16 * (int64_t)m + 32 * p.a
        + 64 * p.b;
}

#elif defined(__ARM_NEON)
#include <arm_neon.h>
#include <string.h>

// On arm64, a 512-bit vector is passed and returned like a struct of four
// 128-bit vectors, and a mask like a 64-bit integer.

typedef struct
{
    int64x2_t v0;
    int64x2_t v1;
    int64x2_t v2;
    int64x2_t v3;
} caml_int64x8_t;

static int64_t extract(caml_int64x8_t v, int i)
{
    int64_t tmp[8];
    memcpy(tmp, &v, sizeof(tmp));
    return tmp[i];
}

static caml_int64x8_t add_int64x8(caml_int64x8_t l, caml_int64x8_t r)
{
    return (caml_int64x8_t){vaddq_s64(l.v0, r.v0), vaddq_s64(l.v1, r.v1),
                            vaddq_s64(l.v2, r.v2), vaddq_s64(l.v3, r.v3)};
}

int64_t vec512_w0(caml_int64x8_t v) { return extract(v, 0); }
int64_t vec512_w1(caml_int64x8_t v) { return extract(v, 1); }
int64_t vec512_w2(caml_int64x8_t v) { return extract(v, 2); }
int64_t vec512_w3(caml_int64x8_t v) { return extract(v, 3); }
int64_t vec512_w4(caml_int64x8_t v) { return extract(v, 4); }
int64_t vec512_w5(caml_int64x8_t v) { return extract(v, 5); }
int64_t vec512_w6(caml_int64x8_t v) { return extract(v, 6); }
int64_t vec512_w7(caml_int64x8_t v) { return extract(v, 7); }

caml_int64x8_t vec512_of_int64s(int64_t w0, int64_t w1, int64_t w2, int64_t w3,
                                int64_t w4, int64_t w5, int64_t w6, int64_t w7)
{
    int64_t tmp[8] = {w0, w1, w2, w3, w4, w5, w6, w7};
    caml_int64x8_t v;
    memcpy(&v, tmp, sizeof(v));
    return v;
}

caml_int64x8_t lots_of_vectors512(
    caml_int64x8_t v0, caml_int64x8_t v1, caml_int64x8_t v2, caml_int64x8_t v3,
    caml_int64x8_t v4, caml_int64x8_t v5, caml_int64x8_t v6, caml_int64x8_t v7,
    caml_int64x8_t v8, caml_int64x8_t v9, caml_int64x8_t v10, caml_int64x8_t v11,
    caml_int64x8_t v12, caml_int64x8_t v13, caml_int64x8_t v14, caml_int64x8_t v15)
{
    caml_int64x8_t x0 = add_int64x8(v0, v1);
    caml_int64x8_t x1 = add_int64x8(v2, v3);
    caml_int64x8_t x2 = add_int64x8(v4, v5);
    caml_int64x8_t x3 = add_int64x8(v6, v7);
    caml_int64x8_t x4 = add_int64x8(v8, v9);
    caml_int64x8_t x5 = add_int64x8(v10, v11);
    caml_int64x8_t x6 = add_int64x8(v12, v13);
    caml_int64x8_t x7 = add_int64x8(v14, v15);
    caml_int64x8_t y0 = add_int64x8(x0, x1);
    caml_int64x8_t y1 = add_int64x8(x2, x3);
    caml_int64x8_t y2 = add_int64x8(x4, x5);
    caml_int64x8_t y3 = add_int64x8(x6, x7);
    caml_int64x8_t z0 = add_int64x8(y0, y1);
    caml_int64x8_t z1 = add_int64x8(y2, y3);
    return add_int64x8(z0, z1);
}

int64_t mask_ret(int64_t x)
{
    return x;
}

int64_t mask_bits(int64_t m)
{
    return m;
}

// A mask argument beyond the integer argument registers of both x86-64 and
// arm64, passed on the stack per the C ABI.
int64_t mask_after_ints(int64_t i0, int64_t i1, int64_t i2, int64_t i3,
                        int64_t i4, int64_t i5, int64_t i6, int64_t i7,
                        int64_t m)
{
    return i0 + i1 + i2 + i3 + i4 + i5 + i6 + i7 + m;
}

// Mixed vector/float arguments, exercising the C calling convention.
caml_int64x8_t vectors_and_floats512(
    caml_int64x8_t v0, double f0, caml_int64x8_t v1, double f1,
    caml_int64x8_t v2, double f2, caml_int64x8_t v3, double f3,
    double f4, caml_int64x8_t v4, caml_int64x8_t v5, double f5,
    double f6, caml_int64x8_t v6, caml_int64x8_t v7, double f7,
    double f8, double f9, caml_int64x8_t v8, caml_int64x8_t v9,
    caml_int64x8_t v10, double f10, double f11, double f12)
{
    caml_int64x8_t x0 = add_int64x8(v0, v1);
    caml_int64x8_t x1 = add_int64x8(v2, v3);
    caml_int64x8_t x2 = add_int64x8(v4, v5);
    caml_int64x8_t x3 = add_int64x8(v6, v7);
    caml_int64x8_t x4 = add_int64x8(v8, v9);
    caml_int64x8_t y0 = add_int64x8(x0, x1);
    caml_int64x8_t y1 = add_int64x8(x2, x3);
    caml_int64x8_t y2 = add_int64x8(v10, x4);
    caml_int64x8_t z0 = add_int64x8(y0, y1);
    caml_int64x8_t z = add_int64x8(z0, y2);
    double f = f0 + f1 + f2 + f3 + f4 + f5 + f6 + f7 + f8 + f9 + f10 + f11 + f12;
    return vec512_of_int64s((int64_t)f, extract(z, 0) + extract(z, 1),
                            extract(z, 2), extract(z, 3), extract(z, 4),
                            extract(z, 5), extract(z, 6), extract(z, 7));
}

// Mixed vector/float/int arguments.
caml_int64x8_t vectors_and_floats_and_ints512(
    caml_int64x8_t v0, double f0, caml_int64x8_t v1, int64_t i0,
    caml_int64x8_t v2, double f1, caml_int64x8_t v3, int64_t i1,
    int64_t i2, caml_int64x8_t v4, caml_int64x8_t v5, double f2,
    double f3, caml_int64x8_t v6, caml_int64x8_t v7, int64_t i3,
    int64_t i4, double f4, caml_int64x8_t v8, caml_int64x8_t v9,
    caml_int64x8_t v10, int64_t i5, int64_t i6, double f5)
{
    caml_int64x8_t x0 = add_int64x8(v0, v1);
    caml_int64x8_t x1 = add_int64x8(v2, v3);
    caml_int64x8_t x2 = add_int64x8(v4, v5);
    caml_int64x8_t x3 = add_int64x8(v6, v7);
    caml_int64x8_t x4 = add_int64x8(v8, v9);
    caml_int64x8_t y0 = add_int64x8(x0, x1);
    caml_int64x8_t y1 = add_int64x8(x2, x3);
    caml_int64x8_t y2 = add_int64x8(v10, x4);
    caml_int64x8_t z0 = add_int64x8(y0, y1);
    caml_int64x8_t z = add_int64x8(z0, y2);
    double f = f0 + f1 + f2 + f3 + f4 + f5;
    int64_t i = i0 + i1 + i2 + i3 + i4 + i5 + i6;
    return vec512_of_int64s((int64_t)f + i, extract(z, 0) + extract(z, 1),
                            extract(z, 2), extract(z, 3), extract(z, 4),
                            extract(z, 5), extract(z, 6), extract(z, 7));
}

// A vector register argument followed by stack-passed floats.
double vector_and_then_stack_floats512(
    __attribute__((unused)) caml_int64x8_t v0,
    double f0, double f1, double f2, double f3,
    double f4, double f5, double f6, double f7)
{
    return f0 + f1 + f2 + f3 + f4 + f5 + f6 + f7;
}

// Unboxed products containing masks
typedef struct { int64_t m; int64_t i; } extcall512_mask_i64;
typedef struct { int64_t i; int64_t m; } extcall512_i64_mask;

extcall512_mask_i64 extcall512_ret_mask_i64(int64_t m, int64_t i)
{
    extcall512_mask_i64 res = { m, i };
    return res;
}

int64_t extcall512_sum_i64_mask(extcall512_i64_mask p)
{
    return p.i + 2 * p.m;
}

#endif
