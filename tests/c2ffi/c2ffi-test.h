/* -*- Mode: C; tab-width: 4; indent-tabs-mode: nil -*-
 *
 * c2ffi-test.h --- input header for the cffi/c2ffi tests.
 *
 * Copyright (C) 2026, Luis Oliveira  <loliveira(@)common-lisp.net>
 *
 * Permission is hereby granted, free of charge, to any person
 * obtaining a copy of this software and associated documentation
 * files (the "Software"), to deal in the Software without
 * restriction, including without limitation the rights to use, copy,
 * modify, merge, publish, distribute, sublicense, and/or sell copies
 * of the Software, and to permit persons to whom the Software is
 * furnished to do so, subject to the following conditions:
 *
 * The above copyright notice and this permission notice shall be
 * included in all copies or substantial portions of the Software.
 *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
 * EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
 * MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
 * NONINFRINGEMENT.  IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT
 * HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY,
 * WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
 * OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
 * DEALINGS IN THE SOFTWARE.
 */

/*
 * The c2ffi-test.<arch>.spec files next to this header were generated
 * from it by c2ffi, and are checked in so that the tests do not need
 * c2ffi.  After changing this file, regenerate them as described in
 * README.md in this directory.
 *
 * This header deliberately includes no other header: c2ffi then needs
 * no C library headers for the target, so the specs for every
 * architecture can be generated on a single host.
 */

#ifndef CFFI_C2FFI_TEST_H
#define CFFI_C2FFI_TEST_H

/* Constants.  c2ffi turns these into DEFINE-CONSTANT forms. */

#define C2FFI_TEST_INT 42
#define C2FFI_TEST_NEGATIVE (-7)
#define C2FFI_TEST_EXPRESSION (C2FFI_TEST_INT * 2 + 1)
#define C2FFI_TEST_DOUBLE 2.5
/* c2ffi (as of its llvm-18.1.0 branch) gives string #defines no value,
   so this one is skipped too.  c2ffi_greeting() returns it. */
#define C2FFI_TEST_STRING "hello, c2ffi"
/* No value: skipped. */
#define C2FFI_TEST_FLAG_ONLY

/* Enums.  Mostly single bits makes a DEFBITFIELD, otherwise a DEFCENUM. */

enum c2ffi_color { C2FFI_RED, C2FFI_GREEN = 5, C2FFI_BLUE };

enum c2ffi_flags {
    C2FFI_FLAG_A = 1,
    C2FFI_FLAG_B = 2,
    C2FFI_FLAG_C = 4
};

/* Types. */

typedef int c2ffi_int_t;

struct c2ffi_point {
    int x;
    int y;
};

/* The padding in this one differs between architectures, which is
   why there is a spec file per architecture. */
struct c2ffi_record {
    char tag;
    double value;
    short count;
    struct c2ffi_point where;
    int samples[3];
};

union c2ffi_number {
    int i;
    double d;
};

/* An anonymous struct gets a generated name. */
typedef struct {
    int first;
    int second;
} c2ffi_pair_t;

typedef int (*c2ffi_binop)(int, int);

/* Variables. */

extern int c2ffi_counter;

/* Functions. */

int c2ffi_add(int a, int b);
double c2ffi_scale(double x, float factor);
long c2ffi_long_negate(long x);
c2ffi_int_t c2ffi_typedef_identity(c2ffi_int_t x);
const char *c2ffi_greeting(void);
int c2ffi_string_length(const char *s);
enum c2ffi_color c2ffi_next_color(enum c2ffi_color color);
int c2ffi_apply(c2ffi_binop op, int a, int b);
int c2ffi_sum_ints(int count, ...);
int c2ffi_increment_counter(void);

void c2ffi_point_translate(struct c2ffi_point *p, int dx, int dy);
void c2ffi_record_fill(struct c2ffi_record *r);
double c2ffi_record_checksum(const struct c2ffi_record *r);
int c2ffi_pair_sum(const c2ffi_pair_t *pair);

/* What the C compiler thinks of the layouts, to check the generated
   definitions against. */
int c2ffi_sizeof_record(void);
int c2ffi_offsetof_record_value(void);
int c2ffi_offsetof_record_count(void);
int c2ffi_offsetof_record_where(void);
int c2ffi_offsetof_record_samples(void);
int c2ffi_sizeof_number(void);
int c2ffi_sizeof_pair(void);

/* Left out of the bindings by the :EXCLUDE-DEFINITIONS rule of the
   test system. */
int c2ffi_excluded_function(void);

/* Inline functions are skipped by the generator. */
static inline int c2ffi_inline_twice(int x) { return 2 * x; }

#endif /* CFFI_C2FFI_TEST_H */
