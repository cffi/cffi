/* -*- Mode: C; tab-width: 4; indent-tabs-mode: nil -*-
 *
 * libc2ffitest.c --- the library behind c2ffi-test.h.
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

#include <stdarg.h>
#include <stddef.h>
#include <string.h>

#include "c2ffi-test.h"

int c2ffi_counter = 0;

int c2ffi_add(int a, int b) { return a + b; }

double c2ffi_scale(double x, float factor) { return x * factor; }

long c2ffi_long_negate(long x) { return -x; }

c2ffi_int_t c2ffi_typedef_identity(c2ffi_int_t x) { return x; }

const char *c2ffi_greeting(void) { return C2FFI_TEST_STRING; }

int c2ffi_string_length(const char *s) { return (int) strlen(s); }

enum c2ffi_color c2ffi_next_color(enum c2ffi_color color)
{
    switch (color) {
    case C2FFI_RED: return C2FFI_GREEN;
    case C2FFI_GREEN: return C2FFI_BLUE;
    default: return C2FFI_RED;
    }
}

int c2ffi_apply(c2ffi_binop op, int a, int b) { return op(a, b); }

int c2ffi_sum_ints(int count, ...)
{
    va_list ap;
    int i, sum = 0;
    va_start(ap, count);
    for (i = 0; i < count; i++)
        sum += va_arg(ap, int);
    va_end(ap);
    return sum;
}

int c2ffi_increment_counter(void) { return ++c2ffi_counter; }

void c2ffi_point_translate(struct c2ffi_point *p, int dx, int dy)
{
    p->x += dx;
    p->y += dy;
}

void c2ffi_record_fill(struct c2ffi_record *r)
{
    r->tag = 'R';
    r->value = 0.25;
    r->count = 300;
    r->where.x = -1;
    r->where.y = 2;
    r->samples[0] = 10;
    r->samples[1] = 20;
    r->samples[2] = 30;
}

double c2ffi_record_checksum(const struct c2ffi_record *r)
{
    return r->tag + r->value + r->count + r->where.x + r->where.y
        + r->samples[0] + r->samples[1] + r->samples[2];
}

int c2ffi_pair_sum(const c2ffi_pair_t *pair) { return pair->first + pair->second; }

int c2ffi_sizeof_record(void) { return (int) sizeof(struct c2ffi_record); }
int c2ffi_offsetof_record_value(void) { return (int) offsetof(struct c2ffi_record, value); }
int c2ffi_offsetof_record_count(void) { return (int) offsetof(struct c2ffi_record, count); }
int c2ffi_offsetof_record_where(void) { return (int) offsetof(struct c2ffi_record, where); }
int c2ffi_offsetof_record_samples(void) { return (int) offsetof(struct c2ffi_record, samples); }
int c2ffi_sizeof_number(void) { return (int) sizeof(union c2ffi_number); }
int c2ffi_sizeof_pair(void) { return (int) sizeof(c2ffi_pair_t); }

int c2ffi_excluded_function(void) { return 0; }
