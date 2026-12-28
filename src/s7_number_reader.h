/* s7_number_reader.h - internal declarations for number literal reader (extracted from s7.c)

 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef S7_NUMBER_READER_H
#define S7_NUMBER_READER_H

#include "s7_defs.h"

#ifdef __cplusplus
extern "C" {
#endif

s7_pointer g_sharp_readers_set(s7_scheme *sc, s7_pointer args);
int32_t inchar(s7_pointer port);
void backchar(char c, s7_pointer port);
void resize_strbuf(s7_scheme *sc, s7_int needed_size);
void s7i_backchar(char c, s7_pointer port);
void s7i_resize_strbuf(s7_scheme *sc, s7_int needed_size);
bool s7i_is_loader_port(s7_pointer p);
s7_pointer s7i_make_sharp_constant(s7_scheme *sc, const char *name, bool with_error, s7_pointer port, bool error_if_bad_number);
s7_pointer make_atom(s7_scheme *sc, char *q, int32_t radix, bool want_symbol, bool with_error);


#ifdef __cplusplus
}
#endif

#endif /* S7_NUMBER_READER_H */
