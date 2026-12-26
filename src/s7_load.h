/* s7_load.h - internal declarations for s7_load.c (extracted from s7.c)
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef S7_LOAD_H
#define S7_LOAD_H

#include "s7_defs.h"
#include <stdbool.h>

#if WITH_MULTITHREAD_CHECKS
typedef struct {
  s7_scheme* sc;
  const int32_t lock_count;
} lock_scope_t;

static inline lock_scope_t enter_lock_scope(s7_scheme *sc)
{
  int32_t result = pthread_mutex_trylock(&sc->lock);
  if (result != 0)
    {
      fprintf(stderr, "pthread_mutex_trylock failed: %d (EBUSY: %d)", result, EBUSY);
      abort();
    }
  sc->lock_count++;
  {
    lock_scope_t st = {.sc = sc, .lock_count = sc->lock_count};
    return(st);
  }
}

static inline void leave_lock_scope(lock_scope_t *st)
{
  while (st->sc->lock_count > st->lock_count)
    {
      st->sc->lock_count--;
      pthread_mutex_unlock(&st->sc->lock);
    }
}

#define TRACK(Sc) lock_scope_t lock_scope __attribute__ ((__cleanup__(leave_lock_scope))) = enter_lock_scope(Sc)
#else
#define TRACK(Sc)
#endif

#define H_load "(load file (let (rootlet))) loads the scheme file 'file'. The 'let' argument \
defaults to the rootlet.  To load into the current environment instead, pass (curlet)."
#define Q_load s7_make_signature(sc, 3, sc->values_symbol, sc->is_string_symbol, has_let_signature(sc))
#define H_require "(require symbol . symbols) loads each file associated with each symbol if it has not been loaded already.\
The symbols refer to the argument to \"provide\".  (require lint.scm)"
#define H_is_provided "(provided? symbol) returns #t if symbol is a member of the *features* list"
#define Q_is_provided s7_make_signature(sc, 2, sc->is_boolean_symbol, sc->is_symbol_symbol)
#define H_provide "(provide symbol) adds symbol to the *features* list"
#define Q_provide s7_make_signature(sc, 2, sc->is_symbol_symbol, sc->is_symbol_symbol)
#define H_eval_string "(eval-string str (let (curlet))) returns the result of evaluating the string str as Scheme code"
#define Q_eval_string s7_make_signature(sc, 3, sc->values_symbol, sc->is_string_symbol, has_let_signature(sc))
#define H_autoload "(autoload symbol file-or-function) adds the symbol to its table of autoloadable symbols. \
If that symbol is encountered as an unbound variable, s7 either loads the file (following *load-path*), or calls \
the function.  The function takes one argument, the calling environment.  Presumably the symbol is defined \
in the file, or by the function."
#define Q_autoload s7_make_signature(sc, 3, sc->T, sc->is_symbol_symbol, sc->T)

#ifdef __cplusplus
extern "C" {
#endif

block_t *search_load_path(s7_scheme *sc, const char *name);
block_t *full_filename(s7_scheme *sc, const char *filename);
s7_pointer load_shared_object(s7_scheme *sc, const char *fname, s7_pointer let);
s7_pointer load_file_1(s7_scheme *sc, const char *filename);
s7_pointer g_load(s7_scheme *sc, s7_pointer args);
const char *find_autoload_name(s7_scheme *sc, s7_pointer symbol, bool *already_loaded, bool loading);
const char *s7i_find_autoload_name(s7_scheme *sc, s7_pointer symbol, bool *already_loaded, bool loading);
s7_pointer g_cload_directory_set(s7_scheme *sc, s7_pointer args);
s7_pointer g_autoload(s7_scheme *sc, s7_pointer args);
s7_pointer g_autoloader(s7_scheme *sc, s7_pointer args);
bool is_a_feature(const s7_pointer sym, s7_pointer lst);
s7_pointer g_require(s7_scheme *sc, s7_pointer args);
s7_pointer g_is_provided(s7_scheme *sc, s7_pointer args);
bool is_provided_b_7p(s7_scheme *sc, s7_pointer sym);
s7_pointer c_provide(s7_scheme *sc, s7_pointer sym);
s7_pointer g_provide(s7_scheme *sc, s7_pointer args);
s7_pointer g_eval_string(s7_scheme *sc, s7_pointer args);
s7_pointer op_eval_string(s7_scheme *sc);

#ifdef __cplusplus
}
#endif

#endif /* S7_LOAD_H */
