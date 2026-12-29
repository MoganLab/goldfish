/* s7_stacktrace.h - stack trace declarations for s7 Scheme interpreter
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef S7_STACKTRACE_H
#define S7_STACKTRACE_H

#include <stdbool.h>
#include "s7.h"

#ifdef __cplusplus
extern "C" {
#endif

#define ST_MAX_FRAMES 30
#define ST_CODE_COLS 45
#define ST_TOTAL_COLS 80
#define ST_NOTES_START_COL 45
#define ST_AS_COMMENT false

#define H_stacktrace "(stacktrace (max-frames 30) (code-cols 45) (total-cols 80) (note-col 45) as-comment) returns \
a stacktrace as a string.  Each line has two portions, the code being evaluated and a note giving \
the value of local variables in that code.  The first argument sets how many lines are displayed. \
The next three arguments set the length and layout of those lines.  'as-comment' if #t causes each \
line to be preceded by a semicolon."
#define Q_stacktrace s7_make_signature(sc, 6, \
                         sc->is_string_symbol, sc->is_integer_symbol, sc->is_integer_symbol, \
                         sc->is_integer_symbol, sc->is_integer_symbol, sc->is_boolean_symbol)

s7_pointer g_stacktrace(s7_scheme *sc, s7_pointer args);
s7_pointer sl_set_stacktrace_defaults(s7_scheme *sc, s7_pointer sym, s7_pointer val);
/* s7_stacktrace is declared in s7.h */
bool s7i_find_error_location(s7_scheme *sc, s7_pointer cur_code, s7_int *ret_line, s7_int *ret_file, s7_int *ret_pos);

#ifdef __cplusplus
}
#endif


/* Functions migrated from src/s7.c */
void push_op_stack(s7_scheme *sc, s7_pointer op);
void initialize_op_stack(s7_scheme *sc);
void resize_op_stack(s7_scheme *sc);
void pop_stack_1(s7_scheme *sc, const char *func, int32_t line);
void pop_stack_no_op_1(s7_scheme *sc, const char *func, int32_t line);
void push_stack_1(s7_scheme *sc, opcode_t op, s7_pointer args, s7_pointer code, s7_pointer *end, const char *func, int32_t line);
void unstack_1(s7_scheme *sc, opcode_t op, const char *func, int32_t line);
void stack_reset(s7_scheme *sc);
void s7_show_stack(s7_scheme *sc);
void s7_show_full_stack(s7_scheme *sc);
void resize_stack_1(s7_scheme *sc, const char *func, int line);
void resize_stack(s7_scheme *sc);
s7_pointer s7_gc_protect_via_stack(s7_scheme *sc, s7_pointer x);
s7_pointer s7_gc_protect_2_via_stack(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer s7_gc_unprotect_via_stack(s7_scheme *sc, s7_pointer x);
#endif /* S7_STACKTRACE_H */
