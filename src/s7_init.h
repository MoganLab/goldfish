/* s7_init.h - internal declarations for s7_init (extracted from s7.c)

 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef S7_INIT_H
#define S7_INIT_H

#include "s7.h"

#ifdef __cplusplus
extern "C" {
#endif

bool s7i_is_bignum_object(s7_scheme *sc, s7_pointer obj);
void s7_set_bignum_enabled(s7_scheme *sc, bool enabled);
bool s7_is_bignum_enabled(s7_scheme *sc);
s7_pointer g_set_bignum_hooks(s7_scheme *sc, s7_pointer args);
s7_pointer g_is_bignum_enabled(s7_scheme *sc, s7_pointer args);
s7_scheme *s7_init(void);
void s7_free(s7_scheme *sc);
void dumb_repl(s7_scheme *sc);
void s7_repl(s7_scheme *sc);

#ifdef __cplusplus
}
#endif

#define ALLOC_POINTER_SIZE 256
#define ALLOC_BIG_POINTER_SIZE 256
#define ALLOC_FUNCTION_SIZE 256
#define ALLOC_SYMBOL_SIZE (64 * SYMBOL_SIZE)
#define LEVEN_MAX_LEN 23
#define INPUT_PORT_STACK_INITIAL_SIZE 4
#define GC_RESIZE_HEAP_FRACTION 0.8
#define GC_RESIZE_HEAP_BY_4_FRACTION 0.67
#define OUTPUT_FILE_PORT_LENGTH 2048
#define FILLED true
#define SYMBOL_SIZE (3 * sizeof(s7_cell) + sizeof(block_t))
#endif /* S7_INIT_H */
