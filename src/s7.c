#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
/* s7, a Scheme interpreter
 *
 *   derived from TinyScheme 1.39, but not a single byte of that code remains
 *   SPDX-License-Identifier: 0BSD
 *
 * Bill Schottstaedt, bil@ccrma.stanford.edu
 *
 * Mike Scholz provided the FreeBSD support (complex trig funcs, etc)
 * Rick Taube, Andrew Burnson, Donny Ward, Greg Santucci, and Christos Vagias provided the MS Visual C++ support
 * Kjetil Matheussen provided the mingw support
 *
 * Documentation is in s7.h, s7.html, s7-ffi.html, and s7-scm.html.
 * s7test.scm is a regression test.
 * repl.scm is a vt100-based listener.
 * nrepl.scm is a notcurses-based listener.
 * cload.scm and lib*.scm tie in various C libraries.
 * lint.scm checks Scheme code for infelicities.
 * r7rs.scm implements some of r7rs (small).
 * write.scm currrently has pretty-print.
 * mockery.scm has the mock-data definitions.
 * reactive.scm has reactive-set and friends.
 * stuff.scm has some stuff.
 * profile.scm has code to display profile data.
 * debug.scm has debugging aids.
 * case.scm has case*, an extension of case to pattern matching.
 * timing tests are in the s7 tools directory
 *
 * s7.c is organized as follows:
 *    structs and type flags
 *    internal debugging stuff
 *    constants
 *    GC
 *    stacks
 *    symbols and keywords
 *    lets
 *    continuations
 *    numbers
 *    characters
 *    strings
 *    ports
 *    format
 *    lists
 *    vectors
 *    hash-tables
 *    c-objects
 *    functions
 *    equal?
 *    generic length, copy, reverse, fill!, append
 *    error handlers
 *    sundry leftovers
 *    the optimizers
 *    multiple-values, quasiquote
 *    eval
 *    *s7*
 *    initialization and free
 *    repl
 *
 * naming conventions: s7_* usually are C accessible (s7.h), g_* are scheme accessible,
 *   H_* are documentation strings, Q_* are procedure signatures, scheme "?" corresponds to C "is_", scheme "->" to C "_to_",
 *   *_1 are ancillary functions, big_* refer to gmp, *_nr means no return, Inline means always-inline.
 *   In variables, i, j, and k are ints, p is a pair (usually), e is a let (environment), x and y are numbers (usually), o is opt_info*.
 *
 * ---------------- compile time switches ----------------
 */

#if defined __has_include
#  if __has_include ("mus-config.h")
#    include "mus-config.h"
#  endif
#else
#    include "mus-config.h"
#endif

/*
 * Your config file goes here, or just replace that #include line with the defines you need.
 * The compile-time switches involve booleans, complex numbers, and multiprecision arithmetic.
 * Currently we assume we have setjmp.h (used by the error handlers).
 *
 * Complex number support, which is problematic in C++, Solaris, and netBSD
 *   is on the HAVE_COMPLEX_NUMBERS switch. In OSX or Linux, if you're not using C++,
 *
 *   #define HAVE_COMPLEX_NUMBERS 1
 *   #define HAVE_COMPLEX_TRIG 1
 *
 *   In g++ I use:
 *
 *   #define HAVE_COMPLEX_NUMBERS 1
 *   #define HAVE_COMPLEX_TRIG 0
 *
 *   In Windows and tcc both are 0.
 *
 *   Some systems (FreeBSD) have complex.h, but some random subset of the trig funcs, so
 *   HAVE_COMPLEX_NUMBERS means we can find
 *      cimag creal cabs csqrt carg conj
 *   and HAVE_COMPLEX_TRIG means we have
 *      cacos cacosh casin casinh catan catanh ccos ccosh cexp clog cpow csin csinh ctan ctanh
 *
 * When HAVE_COMPLEX_NUMBERS is 0, the complex functions are stubs that simply return their
 *   argument -- this will be very confusing for the s7 user because, for example, (sqrt -2)
 *   will return something bogus (it might not signal an error).
 *
 * so the incoming (non-s7-specific) compile-time switches are
 *     HAVE_COMPLEX_NUMBERS, HAVE_COMPLEX_TRIG, SIZEOF_VOID_P
 * if SIZEOF_VOID_P is not defined, we look for __SIZEOF_POINTER__ instead,
 *   the default is to assume that we're running on a 64-bit machine.
 *
 * and we use these predefined macros: __cplusplus, _MSC_VER, __GNUC__, __clang__, __ANDROID__
 *
 * if WITH_SYSTEM_EXTRAS is 1 (default is 1 unless _MSC_VER), various OS and file related functions are included.
 * if you want this file to compile into a stand-alone interpreter, define WITH_MAIN,
 *   to use nrepl also define WITH_NOTCURSES
 *
 * -O3 is often slower than -O2 (at least according to callgrind)
 * -march=native seems to improve tree-vectorization which is important in Snd
 * -ffast-math makes a mess of NaNs, and does not appear to be faster
 *   -fno-math-errno -fno-signed-zeros are slower
 *   I also tried -fno-signaling-nans -fno-trapping-math -fassociative-math, but at least one of them is much slower
 * this code doesn't compile anymore in gcc 4.3
 */

#if (defined(__GNUC__) || defined(__clang__) || defined(__TINYC__)) /* s7 uses PRId64 so (for example) g++ 4.4 is too old. clang defines __GNUC__ */
  #define WITH_GCC 1
#else
  #define WITH_GCC 0
#endif
#if (defined(__clang__) && __cplusplus) /* pointless -- this is a moving target */
  #define WITH_CLANG_PP 1
#else
  #define WITH_CLANG_PP 0
#endif

#define S7_MAIN_FILE
#include "s7.h"
#include "s7_fx_tree.h"
#include "s7_case.h"
#include "s7_init_opt.h"
#include "s7_choosers_init.h"
#include "s7_check_set_cond.h"
#include "s7_check_recur.h"
#include "s7_check_tc.h"
#include "s7_check_special.h"
#include "s7_apply_core.h"
extern s7_function *fx_function;
#include "s7_tvec_ops.h"
#include "s7_arith_submul.h"
#include "s7_arith_add.h"
#include "s7_internal_helpers.h"
#include "s7_for_map.h"
#include "s7_check_lambda.h"
#include "s7_check_do.h"
#include "s7_init_wrappers.h"
#include "s7_scheme_format.h"
#include "s7_scheme_base.h"
#include "s7_scheme_inexact.h"
#include "s7_scheme_complex.h"
#include "s7_scheme_char.h"
#include "s7_scheme_write.h"
#include "s7_scheme_read.h"
#include "s7_scheme_symbol.h"
#include "s7_scheme_predicate.h"
#include "s7_c_pointer.h"
#include "s7_c_object.h"
#include "s7_iterator.h"
#include "s7_port.h"
#include "s7_string.h"
#include "s7_iterator_core.h"
#include "s7_liii_bitwise.h"
#include "s7_liii_string.h"
#include "s7_liii_hash_table.h"
#include "s7_liii_list.h"
#include "s7_liii_vector.h"
#include "s7_liii_tree.h"
#include "s7_scheme_cxr.h"
#include "s7_module.h"
#include "s7_dtoa.h"
#include "s7_scheme_let.h"
#include "s7_scheme_file.h"
#include "s7_op_names.h"
#include "s7_ctables.h"
#include "s7_stacktrace.h"
#include "s7_optimizer.h"
#include "s7_let_core.h"
#include "s7_debug.h"

#ifndef safe_print
#define safe_print(Code) do { \
  bool _Old_Open_ = sc->has_openlets, _Old_Stop_ = sc->stop_at_error; \
  sc->has_openlets = false; sc->stop_at_error = false; \
  Code; \
  sc->stop_at_error = _Old_Stop_; sc->has_openlets = _Old_Open_; \
} while (0)
#endif



#include "s7_starlet.h"
#include "s7_defs.h"
#include "s7_fx.h"
#include "s7_safe.h"
#include "s7_apply.h"

#include "s7_do.h"
#include "s7_tc.h"
#include "s7_eval.h"
#include "s7_closure.h"
#include "s7_arith.h"
#include "s7_number.h"
#include "s7_vector_core.h"
#include "s7_number_reader.h"
#include "s7_hash.h"
void free_hash_table(s7_scheme *sc, s7_pointer table);
bool is_equal_1(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);
bool is_equivalent_1(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);
#include "s7_gc.h"
#include "s7_list_core.h"
#include "s7_sort.h"
#include "s7_load.h"
#include "s7_symbol.h"
#include "s7_reader.h"
#include "s7_error.h"
#include "s7_init.h"
/* Forward declarations shared with modules split out of s7.c */
token_t file_read_semicolon(s7_scheme *sc, s7_pointer port);
token_t string_read_semicolon(s7_scheme *sc, s7_pointer port);
const char *s7_type_names[] =
  {"free", "pair", "nil", "unused", "undefined", "unspecified", "eof_object", "boolean", "character", "syntax", "symbol",
   "integer", "ratio", "real", "complex", "exact_complex", "big_integer", "big_ratio", "big_real", "big_complex",
   "string", "c_object", "vector", "int_vector", "float_vector", "byte_vector", "complex_vector",
   "catch", "dynamic_wind", "hash_table", "let", "iterator",
   "stack", "counter", "slot", "c_pointer", "output_port", "input_port", "random_state", "continuation", "goto",
   "closure", "closure*", "macro", "macro*", "bacro", "bacro*",
   "c_macro", "c_function*", "c_function", "c_rst_no_req_function",
   };
hash_map_t default_hash_map[NUM_TYPES];
const char *jump_string[6] = {"no_jump", "call_with_exit_jump", "throw_jump", "catch_jump", "error_jump", "error_quit_jump"};


no_return void error_nr(s7_scheme *sc, s7_pointer type, s7_pointer info);
s7_pointer wrap_string(s7_scheme *sc, const char *str, s7_int len);
s7_pointer splice_in_values(s7_scheme *sc, s7_pointer args);
void let_temp_done(s7_scheme *sc, s7_pointer args, s7_pointer let);

#if S7_DEBUGGING
  static void gdb_break(void) {};
#endif

#ifndef DISABLE_FILE_OUTPUT
#endif

#if S7_DEBUGGING || DISABLE_FILE_OUTPUT || POINTER_32
  s7_scheme *cur_sc = NULL;
#endif
#if S7_DEBUGGING || ((DISABLE_FILE_OUTPUT || POINTER_32) && (!WITH_GCC))
  static s7_scheme *original_cur_sc = NULL;
#endif

s7_pointer set_elist_1(s7_scheme *sc, s7_pointer x1);

static inline FILE *xfopen(const char *path, const char *mode)
{
  /*
   * [200_17] UTF-8 fopen pathname support on Windows by locale.
   *
   * The ".UTF8" suffix is a Windows/MSVC locale convention; on glibc/Linux
   * setlocale(LC_ALL, ".UTF8") fails (returns NULL) and repeatedly invoking a
   * failing setlocale corrupts glibc's internal locale state, eventually
   * crashing in _nl_find_locale/__memmem during deep library import chains.
   * Guard it so the locale switch only happens on Windows.
   */
#ifdef _WIN32
  setlocale(LC_ALL, ".UTF8");
#endif
  return fopen(path, mode);
}
#define fopen(path, mode) xfopen(path, mode)

#if DISABLE_FILE_OUTPUT
static FILE *old_fopen(const char *pathname, const char *mode) {return(fopen(pathname, mode));}

#if !WITH_GCC
/* I assume that MS C can't handle the ({...}) business (WITH_GCC include clang and tinyc) */
size_t local_fwrite(const void *ptr, size_t size, size_t nmemb, FILE *stream)
{
  error_nr(cur_sc, cur_sc->io_error_symbol,
	   set_elist_1(cur_sc, wrap_string(cur_sc, "writing a file is not allowed in this version of s7", 51)));
  return(0);
}
FILE *local_fopen(const char *pathname, const char *mode)
{
  if ((mode[0] == 'w') || (mode[0] == 'a'))
    error_nr(cur_sc, cur_sc->io_error_symbol,
	     set_elist_1(cur_sc, wrap_string(cur_sc, "opening a file is not allowed in this version of s7", 51)));
  return(old_fopen(pathname, mode));
}
#else
#define fopen(Path, Mode) \
  ({if ((Mode[0] == 'w') || (Mode[0] == 'a')) \
      error_nr(sc, sc->io_error_symbol, set_elist_1(cur_sc, wrap_string(cur_sc, "opening a file is not allowed in this version of s7", 51))); \
    old_fopen(Path, Mode);})
#endif
#endif /* DISABLE_FILE_OUTPUT */

#if POINTER_32
/* passing in sc here gloms up the 64-bit code intolerably -- 32-bit users will just have to live with cur_sc! */
void *Malloc(size_t bytes)
{
  void *p = malloc(bytes);
  if (!p) error_nr(cur_sc, cur_sc->out_of_memory_symbol, set_elist_1(cur_sc, wrap_string(cur_sc, "malloc failed", 13)));
  return(p);
}

void *Calloc(size_t nmemb, size_t size)
{
  void *p = calloc(nmemb, size);
  if (!p) error_nr(cur_sc, cur_sc->out_of_memory_symbol, set_elist_1(cur_sc, wrap_string(cur_sc, "calloc failed", 13)));
  return(p);
}

void *Realloc(void *ptr, size_t size)
{
  void *p = realloc(ptr, size);
  if (!p) error_nr(cur_sc, cur_sc->out_of_memory_symbol, set_elist_1(cur_sc, wrap_string(cur_sc, "realloc failed", 14)));
  return(p);
}
#else
#endif


/* -------------------------------- mallocate -------------------------------- */

const int32_t intlen_bits[256] =
  {0, 1, 2, 2, 3, 3, 3, 3, 4, 4, 4, 4, 4, 4, 4, 4, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5,
   6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6,
   7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7,
   7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7,
   8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8,
   8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8,
   8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8,
   8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8};



#if POINTER_32
#else
#endif











/* we can't export mallocate et al without also exporting block_t or accessors for it
 *   that is, the block_t* pointer returned can't be used as if it were the void* pointer returned by malloc
 * ideally we'd have a way to release excessive mallocate bins, but they are permalloc'd individually
 */


/* -------------------------------------------------------------------------------- */

s7_pointer too_many_arguments_string, not_enough_arguments_string, cant_bind_immutable_string,
  a_boolean_string, a_byte_vector_string, a_format_port_string, a_let_string, a_list_string, a_non_constant_symbol_string,
  a_non_negative_integer_string, a_normal_procedure_string, a_normal_real_string, a_number_string, a_procedure_string, a_procedure_or_a_macro_string,
  a_proper_list_string, a_random_state_object_string, a_rational_string, a_sequence_string, a_symbol_string, a_thunk_string, a_valid_radix_string,
  an_association_list_string, an_eq_func_string, an_input_file_port_string, an_input_port_string, an_input_string_port_string, an_open_input_port_string,
  an_open_output_port_string, an_output_port_or_f_string, an_output_file_port_string, an_output_port_string, an_output_string_port_string,
  an_unsigned_byte_string, caaar_a_list_string, caadr_a_list_string, caar_a_list_string, cadar_a_list_string, caddr_a_list_string,
  cadr_a_list_string, car_a_list_string, cdaar_a_list_string, cdadr_a_list_string, cdar_a_list_string, cddar_a_list_string,
  cdddr_a_list_string, cddr_a_list_string, cdr_a_list_string, immutable_error_string, it_is_infinite_string, it_is_nan_string,
  it_is_negative_string, it_is_too_large_string, it_is_too_small_string, parameter_set_twice_string, result_is_too_large_string,
  something_applicable_string, too_many_indices_string, intermediate_too_large_string,
  format_string_1, format_string_2, format_string_3, format_string_4, keyword_value_missing_string;

bool t_number_p[NUM_TYPES], t_small_real_p[NUM_TYPES], t_rational_p[NUM_TYPES], t_real_p[NUM_TYPES];
bool t_simple_p[NUM_TYPES], t_structure_p[NUM_TYPES], t_immutable_p[NUM_TYPES];
bool t_any_macro_p[NUM_TYPES], t_any_closure_p[NUM_TYPES], t_has_closure_let[NUM_TYPES];
bool t_mappable_p[NUM_TYPES], t_sequence_p[NUM_TYPES], t_vector_p[NUM_TYPES];
bool t_procedure_p[NUM_TYPES], t_applicable_p[NUM_TYPES], t_macro_setter_p[NUM_TYPES];
#if S7_DEBUGGING
bool t_ext_p[NUM_TYPES], t_exs_p[NUM_TYPES];    /* make sure internal types don't leak out */
#endif

#if WITH_HISTORY
#define mark_current_code(Sc)          do {int32_t _i_; s7_pointer _p_; for (_p_ = Sc->cur_code, _i_ = 0; _i_ < Sc->history_size; _i_++, _p_ = cdr(_p_)) gc_mark(car(_p_));} while (0)
#else
#define mark_current_code(Sc)          gc_mark(Sc->cur_code)
#endif


#if S7_DEBUGGING
#if WITH_GCC
#else
#endif

  /* these check most s7_cell field references (and many type bits) for consistency */
#else
  /* if not debugging, all those checks go away */

#endif





/* this misses #() which is not applicable to anything, and "", and inapplicable c-objects like random-state */

#ifdef _MSC_VER
  static s7_pointer make_boolean(s7_scheme *sc, bool val) {if (val) return(sc->T); return(sc->F);}
#else
#endif


/* pair line/file/position */




#if !S7_DEBUGGING
/* opt1 == raw_hash, opt2 == raw_name, opt3 == line|ctr + len, but hash/name/len only apply to the symbol table so there's no collision */


#else

/* the 3 opt fields hold most of the varigated optimizer info, so they are used in many conflicting ways.
 * the bits and funcs here try to track each such use, and report any cross-talk or collisions.
 * all of this machinery vanishes if debugging is turned off.
 */








#endif




#if S7_DEBUGGING
#else
#endif




#if WITH_GCC
#if S7_DEBUGGING
  /* this warning can happen when calling apply_mv from splice_in_values -- it appears to be innocuous */
#else
#endif
#else
#endif
/* fx_call can affect the stack and sc->value */

#if S7_DEBUGGING
#else
#endif





#if WITH_GCC
  /* slightly tricky because cons can be called recursively, macro here is faster than inline function */
#else
#endif

/* #define with_list_t4(Sc, A, B, C, D) (set_car(Sc->t4_1, A), set_car(Sc->t3_1, B), set_car(Sc->t3_2, C), set_car(Sc->t3_3, D), Sc->t4_1) */




#if S7_DEBUGGING
s7_pointer s7_t_slot_1(s7_scheme *sc, s7_pointer symbol, const char *func, int line)
{
  s7_pointer p = s7_slot(sc, symbol);
  if (type(p) == T_SLOT) return(p);
  fprintf(stderr, "%s[%d]: slot: %d\n", func, line, (p == sc->undefined));
  return(p);
}
#else
#endif

#if S7_DEBUGGING
void symbol_set_id(s7_pointer sym, s7_int id)
{
  if (id < symbol_id(sym))
    {
      fprintf(stderr, "%s[%d]: id mismatch: sym: %s %" ld64 ", let: %" ld64 "\n", __func__, __LINE__, symbol_name(sym), symbol_id(sym), id);
      abort();
    }
  (T_Sym(sym))->object.sym.id = id;
}
#else
#define symbol_set_id(p, X)            (T_Sym(p))->object.sym.id = X
#endif
/* we need 64-bits here, since we don't want this thing to wrap around, and lets are created at a great rate
 *    callgrind says this is faster than a uint32_t!
 */

#if REPORT_ROOTLET_REDEF
  /* to find who is stomping on our symbols: */
#else
  /* if symbol_increment_ctr, local shadowing value is not found? same if {} */
#endif




/* #define symbol_set_shadows(p, Val)     symbol_info(p)->ln.iter_or_size = Val */ /* checked in new_symbol that it's 0 for a gensym */
/* field incremented in add_symbol_to_big_symbol_set and decremented in cleanup_big_symbol_set */


/* set slot before id in case Slot is an expression that tries to find the current Symbol slot (using its old Id obviously) */

/* block_index(symbol_info()) is free. We won't deallocate a symbol unless it is a gensym.  remove_gensym_from_symbol_table could be opt'd by using this as the location.
 * high bits of block_size(symbol_info()) might be free.  Maybe use the gensym block instead?
 */

#if S7_DEBUGGING
/* how to see an unheaped and un-GC-checked slot with a heap value?  Can't do it here because unheap=most rootlet slots */
#else
#endif
#if S7_DEBUGGING
s7_pointer slot_pending_value(s7_pointer p) \
  {if (slot_has_pending_value(p)) return(p->object.slt.pending_value); fprintf(stderr, "%s[%d]: slot: no pending value\n", __func__, __LINE__); abort(); return(NULL);}
static s7_pointer slot_expression(s7_pointer p)    \
  {if (slot_has_expression(p)) return(p->object.slt.expr); fprintf(stderr, "%s[%d]: slot: no expression\n", __func__, __LINE__); abort(); return(NULL);}
#else
#endif


#if S7_DEBUGGING
#else
#endif

/* reader's quote datum head: honors (*s7* 'symbol-quote?) — #t yields the 'quote symbol, #f (s7 default) the #_quote syntax object */

#if S7_DEBUGGING
#else
#endif














/* #define stack_flags(p)              (T_Stk(p))->object.stk.flags */

/* hash_table_mask comes from an earlier hash_map, but hash_table_size is still a power of 2, so hash_map's % wastes an entry, but
 *   the mask (pow2-1) is still useful -- in pointer_map for example if we divide by pow2, we can end up just tossing the 3 lower bits,
 *   (hash-table :a 1 :b 2 :c 3) -> hash-stats:empty|1|2|n|most (7 0 0 1 3)
 */

#if S7_DEBUGGING
#else
#endif













/* closure_map_list refers to a cyclic list detector in map */






#if !DISABLE_DEPRECATED
#endif



#if S7_DEBUGGING
void begin_temp_1(s7_scheme *sc, s7_pointer p, s7_pointer val, const char *func, int line)
{
  if(p != sc->unused)
    {
      char *str;
      fprintf(stderr, "%s[%d]: begin_temp %s %d %s\n", func, line,
	      (p == sc->y) ? "sc->y" : ((p == sc->v) ? "sc->v" : ((p == sc->x) ? "sc->x" : ((p == sc->temp6) ? "sc->temp6" : "???"))),
	      (p == sc->y) ? sc->y_line : ((p == sc->v) ? sc->v_line : ((p == sc->x) ? sc->x_line : sc->t_line)),
	      str = s7_object_to_c_string(sc, p));
      free(str);
      /* if (sc->stop_at_error) abort(); */ /* this happens when an error interrupts a loop (for-each etc) so end_temp is missed */
    }
  if (p == sc->y) sc->y_line = line;
  else
    if (p == sc->v) sc->v_line = line;
    else
      if (p == sc->x) sc->x_line = line;
      else sc->t_line = line;
}
#else
#endif

#if __cplusplus && HAVE_COMPLEX_NUMBERS
  static s7_double Real(complex<s7_double> x) {return(real(x));} /* protect the C++ name */
  static s7_double Imag(complex<s7_double> x) {return(imag(x));}
#endif

#if WITH_CLANG_PP
#else
#endif
#if HAVE_COMPLEX_NUMBERS
#endif


#if S7_DEBUGGING
const char *display(s7_pointer obj);
const char *display(s7_pointer obj)
{
  const char *result;
  if (!has_methods_unchecked(obj))
    return(string_value(s7_object_to_string(cur_sc, obj, false)));
  clear_type_bit(obj, T_HAS_METHODS); /* clear_has_methods calls T_Met -> check_ref_met */
  result = string_value(s7_object_to_string(cur_sc, obj, false));
  set_type_bit(obj, T_HAS_METHODS);   /* same for set_has_methods */
  return(result);
}
#else
#endif
#define display_truncated(Obj) string_value(object_to_string_truncated(sc, Obj))

#if S7_DEBUGGING
static void check_mutable_bit(s7_pointer p)
{
  if (!is_mutable(p))
    fprintf(stderr, "%s[%d]: mutable cleared already?\n", p->gc_func, p->gc_line);
}

void set_type_1(s7_pointer p, s7_uint typ, const char *func, int32_t line)
{
  p->alloc_line = line;
  p->alloc_func = func;
  p->alloc_type = typ;
  p->explicit_free_line = 0;
  p->uses++;
  if (((typ) & TYPE_MASK) == T_FREE)
    fprintf(stderr, "%d: set free, %p type to #x%" PRIx64 "\n", __LINE__, p, (s7_int)(typ));
  else
    if (((typ) & TYPE_MASK) >= NUM_TYPES)
      fprintf(stderr, "%d: set invalid type, %p type to #x%" PRIx64 "\n", __LINE__, p, (s7_int)(typ));
    else
      {
	if (((full_type(p) & T_IMMUTABLE) != 0) && ((full_type(p) != (s7_uint)(typ))))
	  {
	    fprintf(stderr, "%s[%d]: set immutable %p type %d to %" ld64 "\n", __func__, __LINE__, p, type_unchecked(p), (s7_int)(typ));
	    abort();
	  }
	if (((full_type(p) & T_UNHEAP) != 0) && (((typ) & T_UNHEAP) == 0))
	  fprintf(stderr, "%s[%d]: clearing unheap in set type!\n", __func__, __LINE__);
      }
  full_type(p) = typ;
}
#endif

int32_t s7_int_digits_by_radix[17];


/* #define S7_INT64_MIN -9223372036854775808LL */   /* why is this disallowed in C? "warning: integer constant is so large that it is unsigned" */


void init_int_limits(void)
{
  /* actually not safe = (log (- (expt 2 63) 1)) and (log (- (expt 2 31) 1)) (using 63 and 31 bits) */
  s7_int_digits_by_radix[0] = 0;
  s7_int_digits_by_radix[1] = 0;
  for (int32_t i = 2; i < 17; i++)
    s7_int_digits_by_radix[i] = (int32_t)(floor(S7_LOG_INT64_MAX / log((double)i)));
}

s7_pointer make_permanent_integer(s7_int i)
{
  s7_pointer p = (s7_pointer)Malloc(sizeof(s7_cell)); /* was using Calloc to clear name. 22-May-25 */
  full_type(p) = T_IMMUTABLE | T_INTEGER | T_UNHEAP;
  set_integer(p, i);
  return(p);
}

#ifndef NUM_SMALL_INTS
#else
#if (NUM_SMALL_INTS < NUM_CHARS) /* g_char_to_integer assumes this is at least NUM_CHARS, as does the byte_vector stuff (256) */
  #error NUM_SMALL_INTS is less than NUM_CHARS which will not work
#endif
#endif
/* if NUM_SMALL_INTS 256, tvect: +240 trclo +200 tfft +170 trec +300 etc -- mostly gc + various adds */

static bool t_number_separator_p[NUM_CHARS];
s7_cell *small_ints = NULL;

s7_pointer real_zero, real_NaN, complex_NaN, real_pi, real_one, arity_not_set, max_arity, real_infinity, real_minus_infinity;
s7_pointer int_zero, int_one, int_two, int_three, minus_one, minus_two, mostfix, leastfix;

void init_small_ints(void)
{
  s7_cell *cells;
  small_ints = (s7_cell *)Malloc(NUM_SMALL_INTS * sizeof(s7_cell)); /* was calloc 14-Apr-22, used a pointless intermediate s7_pointer array until 22-May-25 */
  for (int32_t i = 0; i < NUM_SMALL_INTS; i++)
    {
      s7_pointer p;
      p = &small_ints[i];
      full_type(p) = T_IMMUTABLE | T_INTEGER | T_UNHEAP;
      set_integer(p, i);
    }
  /* setup a few other numbers while we're here */
  cells = (s7_cell *)Malloc(EXTRA_NUMBERS * sizeof(s7_cell));


  real_zero = &cells[0]; init_real(real_zero, 0.0);
  real_one = &cells[1]; init_real(real_one, 1.0);
  real_NaN = &cells[2]; init_real(real_NaN, NAN);
  complex_NaN = &cells[10]; init_complex(complex_NaN, NAN, NAN);
  real_infinity = &cells[3]; init_real(real_infinity, INFINITY);
  real_minus_infinity = &cells[4]; init_real(real_minus_infinity, -INFINITY);
  real_pi = &cells[5]; init_real(real_pi, 3.1415926535897932384626433832795029L);

  arity_not_set = &cells[6]; init_integer(arity_not_set, CLOSURE_ARITY_NOT_SET);
  max_arity = &cells[7]; init_integer(max_arity, MAX_ARITY);
  minus_one = &cells[8]; init_integer(minus_one, -1);
  minus_two = &cells[9]; init_integer(minus_two, -2);
  int_zero = &small_ints[0];
  int_one = &small_ints[1];
  int_two = &small_ints[2];
  int_three = &small_ints[3];

  mostfix = make_permanent_integer(S7_INT64_MAX);
  leastfix = make_permanent_integer(S7_INT64_MIN);
  for (int32_t i = 0; i < NUM_CHARS; i++) t_number_separator_p[i] = true;
  t_number_separator_p[(uint8_t)'i'] = false;
  t_number_separator_p[(uint8_t)'+'] = false;
  t_number_separator_p[(uint8_t)'-'] = false;
  t_number_separator_p[(uint8_t)'/'] = false;
  t_number_separator_p[(uint8_t)'@'] = false;
  t_number_separator_p[(uint8_t)'.'] = false;
  t_number_separator_p[(uint8_t)'e'] = false;
  t_number_separator_p[(uint8_t)'E'] = false;
}



/* -------------------------------------------------------------------------------- */
#if (defined(__FreeBSD__)) || ((defined(__linux__)) && (__GLIBC__ >= 2) && (__GLIBC_MINOR__ > 17)) || (defined(__OpenBSD__)) || (defined(__NetBSD__))
  static inline s7_int my_clock(void)
  {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    /* coarse: 0.057u 0.007s, monotonic: 0.083u 0.007s, clock(): 0.624u 0.372s -- coarse since Linux 2.6.32, glibc > 2.17
     *   FreeBSD has CLOCK_MONOTONIC_FAST in place of COARSE, OpenBSD and netBSD have neither
     *   clock_getres places 1 in tv_nsec in linux, so I assume I divide billion/tv_nsec
     *   MacOSX has clock_get_time, and after Sierra 10.12 has clock_gettime
     *     apparently we include /usr/include/AvailabilityMacros.h, then #if MAC_OS_X_VERSION_MIN_REQUIRED >= MAC_OS_X_VERSION_10_12
     *   Windows has QueryPerformanceCounter or something
     * maybe just check for POSIX compatibility?
     */
    return(ts.tv_sec * 1000000000 + ts.tv_nsec); /* accumulated into s7_int so this should be ok: s7.h gives it 64 bits */
  }

  static s7_int ticks_per_second(void)
  {
    struct timespec ts;
    clock_getres(CLOCK_MONOTONIC, &ts);
    return((ts.tv_nsec == 0) ? 1000000000 : (1000000000 / ts.tv_nsec));
  }
#else
#endif

#ifndef GC_TRIGGER_SIZE
#endif

#if S7_DEBUGGING
  void try_to_call_gc_1(s7_scheme *sc, const char *func, int32_t line);
  #define try_to_call_gc(Sc) try_to_call_gc_1(Sc, __func__, __LINE__)
  #define check_free_heap_size(Sc, Size) check_free_heap_size_1(Sc, Size, __func__, __LINE__)
#else
  void try_to_call_gc(s7_scheme *sc);
#endif




/* new_cell has to include the new cell's type.  In the free list, it is 0 (T_FREE).  If we remove it here,
 *   but then hit some error before setting the type, the GC sweep thinks it is a free cell already and
 *   does not return it to the free list: a memory leak.
 */
#if !S7_DEBUGGING

  /* since sc->free_heap_trigger is GC_TRIGGER_SIZE above the free heap base, we don't need
   *   to check it repeatedly after the first such check.
   */
#else


#endif

/* #define gc_if_at_trigger(Sc) if (Sc->free_heap_top <= Sc->free_heap_trigger) try_to_call_gc(Sc) */


#if WITH_GCC


#if S7_DEBUGGING
#else
#endif


#else

#endif


/* --------------------------------------------------------------------------------
 * local versions of some standard C library functions
 * timing tests involving these are very hard to interpret, local_memset is faster using s7_int than int32_t
 * but don't replace local_memset and memclr64 with memset! tbig -> 290!
 */

static void local_memset(void *s, uint8_t val, size_t n)
{
  uint8_t *s2;
#if S7_ALIGNED
  s2 = (uint8_t *)s;
#else
#if (defined(__x86_64__) || defined(__i386__))
  if (n >= 8)
    {
      s7_int *s1 = (s7_int *)s;
      size_t n8 = n >> 3;
      s7_int ival = val | (val << 8) | (val << 16) | (((s7_uint)val) << 24); /* s7_uint casts make gcc/clang/fsanitize happy */
      ival = (((s7_uint)ival) << 32) | ival;
      if ((n8 & 0x3) == 0)
	while (n8 > 0) {LOOP_4(*s1++ = ival); n8 -= 4;}
      else do {*s1++ = ival;} while (--n8 > 0);
      n &= 7;
      s2 = (uint8_t *)s1;
    }
  else s2 = (uint8_t *)s;
#else
  s2 = (uint8_t *)s;
#endif
#endif
  while (n > 0)
    {
      *s2++ = val;
      n--;
    }
}



char *pos_int_to_str(s7_scheme *sc, s7_int num, s7_int *len, char endc)
{
  char *p = (char *)(sc->int_to_str3 + INT_TO_STR_SIZE - 1); /* str[31] */
  char *op = p;
  if ((S7_DEBUGGING) && (num < 0)) {fprintf(stderr, "%s[%d]: num=%" ld64, __func__, __LINE__, num); if (sc->stop_at_error) abort();}
  *p-- = '\0';
  if (endc != '\0') *p-- = endc;
  do {*p-- = "0123456789"[num % 10]; num /= 10;} while (num);
  (*len) = op - p;           /* this includes the trailing #\null */
  return((char *)(p + 1));
}

char *pos_int_to_str_direct(s7_scheme *sc, s7_int num)
{
  char *p = (char *)(sc->int_to_str4 + INT_TO_STR_SIZE - 1);
  if ((S7_DEBUGGING) && (num < 0)) {fprintf(stderr, "%s[%d]: num=%" ld64, __func__, __LINE__, num); if (sc->stop_at_error) abort();}
  *p-- = '\0';
  do {*p-- = "0123456789"[num % 10]; num /= 10;} while (num);
  return((char *)(p + 1));
}

char *pos_int_to_str_direct_1(s7_scheme *sc, s7_int num)
{
  char *p = (char *)(sc->int_to_str5 + INT_TO_STR_SIZE - 1);
  *p-- = '\0';
  do {*p-- = "0123456789"[num % 10]; num /= 10;} while (num);
  return((char *)(p + 1));
}

#if WITH_GCC
  #if S7_DEBUGGING
    s7_pointer lookup_1(s7_scheme *sc, const s7_pointer symbol);
  #else
    s7_pointer lookup(s7_scheme *sc, const s7_pointer symbol);
  #endif
#else
  s7_pointer lookup(s7_scheme *sc, const s7_pointer symbol);
#endif
s7_pointer symbol_to_local_slot(s7_scheme *sc, s7_pointer symbol, s7_pointer let);


/* ---------------- evaluator ops ---------------- */
/* C=constant, S=symbol, A=fx-callable, Q=quote, N=any number of next >= 1, FX=list of A's, P=parlous?, O=one form, M=multiform */

bool is_h_optimized(s7_pointer p)
{
  return((is_optimized(p)) &&
	 (op_has_hop(p)) &&
	 (optimize_op(p) < first_unhoppable_op) &&  /* was OP_S? */
	 (optimize_op(p) > OP_GC_PROTECT));
}

/* if this changes, remember to change lint.scm */

s7_pointer object_to_string_truncated(s7_scheme *sc, s7_pointer p);
const char *type_name(s7_scheme *sc, s7_pointer arg, article_t article);
s7_pointer cons_unchecked(s7_scheme *sc, s7_pointer a, s7_pointer b);
s7_pointer unbound_variable(s7_scheme *sc, s7_pointer sym);




/* moved to src/s7_debug.c */


/* -------- wrappers -------- */

s7_pointer wrap_mutable_integer(s7_scheme *sc, s7_int x) /* wrap_integer without small_int possibility -- usable as a mutable integer for example */
{
  s7_pointer wrapped_int = car(sc->integer_wrappers);
#if S7_DEBUGGING
  if ((full_type(wrapped_int) & (~T_GC_MARK)) != (T_INTEGER | T_UNHEAP))
    fprintf(stderr, "%s[%d]: %s\n", __func__, __LINE__, describe_type_bits(sc, wrapped_int));
  sc->integer_wrapper_allocs++;
#endif
  set_integer(wrapped_int, x);
  sc->integer_wrappers = cdr(sc->integer_wrappers);
  return(wrapped_int);
}

s7_pointer wrap_integer(s7_scheme *sc, s7_int x)
{
  if (is_small_int(x)) return(small_int(x));
  return(wrap_mutable_integer(sc, x));
}

s7_pointer wrap_real(s7_scheme *sc, s7_double x)
{
  s7_pointer wrapped_real = car(sc->real_wrappers);
#if S7_DEBUGGING
  if ((full_type(wrapped_real) & (~T_GC_MARK)) != (T_REAL | T_UNHEAP))
    fprintf(stderr, "%s[%d]: %s\n", __func__, __LINE__, describe_type_bits(sc, wrapped_real));
  sc->real_wrapper_allocs++;
#endif
  set_real(wrapped_real, x);
  sc->real_wrappers = cdr(sc->real_wrappers);
  return(wrapped_real);
}

s7_pointer wrap_complex(s7_scheme *sc, s7_double rl, s7_double im)
{
  s7_pointer wrapped_complex = car(sc->complex_wrappers);
#if S7_DEBUGGING
  if ((full_type(wrapped_complex) & (~T_GC_MARK)) != (T_COMPLEX | T_UNHEAP))
    fprintf(stderr, "%s[%d]: %s\n", __func__, __LINE__, describe_type_bits(sc, wrapped_complex));
  sc->complex_wrapper_allocs++;
#endif
  set_real_part(wrapped_complex, rl);
  set_imag_part(wrapped_complex, im);
  sc->complex_wrappers = cdr(sc->complex_wrappers);
  return(wrapped_complex);
}

s7_pointer wrap_real_or_complex(s7_scheme *sc, s7_double rl, s7_double im)
{
  if (im == 0.0) return(wrap_real(sc, rl));
  return(wrap_complex(sc, rl, im));
}

static s7_pointer wrap_let(s7_scheme *sc, s7_pointer old_let)
{
  s7_pointer wrapped_let = car(sc->let_wrappers);
#if S7_DEBUGGING
  if ((full_type(wrapped_let) & (~T_GC_MARK)) != (T_LET | T_SAFE_PROCEDURE | T_UNHEAP))
    fprintf(stderr, "%s[%d]: %s\n", __func__, __LINE__, describe_type_bits(sc, wrapped_let));
  sc->let_wrapper_allocs++;
#endif
  let_set_id(wrapped_let, ++sc->let_number);
  let_set_slots(wrapped_let, slot_end);
  let_set_outlet(wrapped_let, old_let);
  sc->let_wrappers = cdr(sc->let_wrappers);
  return(wrapped_let);
}

static s7_pointer wrap_slot(s7_scheme *sc, s7_pointer symbol, s7_pointer value)
{
  s7_pointer wrapped_slot = car(sc->slot_wrappers);
#if S7_DEBUGGING
  if ((full_type(wrapped_slot) & (~T_GC_MARK)) != (T_SLOT | T_UNHEAP))
    fprintf(stderr, "%s[%d]: %s\n", __func__, __LINE__, describe_type_bits(sc, wrapped_slot));
  sc->slot_wrapper_allocs++;
#endif
  slot_set_symbol_and_value(wrapped_slot, symbol, value);
  sc->slot_wrappers = cdr(sc->slot_wrappers);
  return(wrapped_slot);
}

/* -------- prebuilt lists -------- */






















/* ---------------- error handlers ---------------- */




s7_pointer lookup_slot_from(s7_pointer symbol, s7_pointer let);











/* Inline */ no_return void wrong_type_error_nr(s7_scheme *sc, s7_pointer caller, s7_int arg_num, s7_pointer arg, s7_pointer typ)
{
  s7_pointer p = cdr(sc->wrong_type_arg_info);  /* info list is '(format_string caller arg_n arg type_name descr) */
  set_car(p, caller);                    p = cdr(p);
  set_car(p, (is_small_int(arg_num)) ? small_int(arg_num) : wrap_integer(sc, arg_num)); p = cdr(p);
  set_car(p, arg);                       p = cdr(p);
  set_car(p, object_type_name(sc, arg)); p = cdr(p);
  set_car(p, typ);
  error_nr(sc, sc->wrong_type_arg_symbol, sc->wrong_type_arg_info);
}



/* Inline */ no_return void type_error_nr(s7_scheme *sc, s7_pointer caller, s7_int arg_num, s7_pointer arg, s7_pointer typ)
{
  s7_pointer p = cdr(sc->wrong_type_arg_info);
  set_car(p, caller);                    p = cdr(p);
  set_car(p, (is_small_int(arg_num)) ? small_int(arg_num) : wrap_integer(sc, arg_num)); p = cdr(p);
  set_car(p, arg);                       p = cdr(p);
  set_car(p, object_type_name(sc, arg)); p = cdr(p);
  set_car(p, typ);
  error_nr(sc, sc->type_error_symbol, sc->wrong_type_arg_info);
}













s7_pointer make_symbol(s7_scheme *sc, const char *name, s7_int len); /* calls new_symbol */
#define make_symbol_with_strlen(Sc, Name) make_symbol(Sc, Name, safe_strlen(Name))





/* -------- method handlers -------- */

/* if a method is shadowing a built-in like abs, it should expect the same args as abs and behave the same -- no multiple values etc */
#define if_method_exists_return_value(Sc, Obj, Method, Args)		\
  {							\
    s7_pointer _Func_;					\
    if ((has_active_methods(Sc, Obj)) &&				\
	((_Func_ = find_method_with_let(Sc, Obj, Method)) != Sc->undefined)) \
      return(s7_apply_function(Sc, _Func_, Args)); \
  }

#define if_let_method_exists_return_value(Sc, Let, Method, Args)	\
  {							\
    s7_pointer _Func_;					\
    if ((has_active_methods(Sc, T_Let(Let))) &&				\
	((_Func_ = find_method(Sc, Let, Method)) != Sc->undefined)) \
      return(s7_apply_function(Sc, _Func_, Args)); \
  }

#define if_c_object_method_exists_return_value(Sc, C_Obj, Method, Args)	\
  {							\
    s7_pointer _Func_;					\
    if ((has_active_methods(Sc, T_Obj(C_Obj))) &&				\
	((_Func_ = find_method_with_c_object(Sc, C_Obj, Method)) != Sc->undefined)) \
      return(s7_apply_function(Sc, _Func_, Args)); \
  }



/* this is a macro mainly to simplify the Checker handling */
#define check_boolean_method(Sc, Checker, Method, Args)	       \
  {							       \
    s7_pointer _P_ = car(Args);				       \
    if (Checker(_P_)) return(Sc->T);			       \
    if (!has_active_methods(Sc, _P_)) return(Sc->F);	       \
    return(apply_boolean_method(Sc, _P_, Method));	       \
  }

s7_pointer apply_method_closure(s7_scheme *sc, s7_pointer func, s7_pointer args);
























/* -------------------------------- constants -------------------------------- */
/* #f and #t */


/* () */
     /* should this be "s7_null" ? */
 /* faster than b_7p because opt_b_p is faster */

/* #<undefined> and #<unspecified> */

/* -------------------------------- eof-object? -------------------------------- */
s7_pointer eof_object = NULL;          /* #<eof> is an entry in the chars array, so it's not a part of sc */


/* -------------------------------- not -------------------------------- */

/* -------------------------------- boolean? -------------------------------- */

/* -------------------------------- constant? -------------------------------- */

#define is_constant(sc, p) ((type(p) != T_SYMBOL) || (is_constant_symbol(sc, p)))


/* -------------------------------- immutable? -------------------------------- */
#define has_let_signature(sc) s7_make_signature(sc, 5, sc->is_let_symbol, sc->is_c_object_symbol, sc->is_c_pointer_symbol, sc->is_procedure_symbol, sc->is_macro_symbol)


/* -------------------------------- immutable! -------------------------------- */

#if (!DISABLE_DEPRECATED) && (S7_DEBUGGING || DISABLE_FILE_OUTPUT || POINTER_32)
  s7_pointer s7_immutable(s7_pointer obj) {return(s7_set_immutable(cur_sc, obj));}
#endif

/* there's no way to make a slot setter (as setter) immutable (t_multiform as bit) */

#define ALLOC_POINTER_SIZE 256

#define ALLOC_BIG_POINTER_SIZE 256

static inline s7_pointer petrify(s7_scheme *sc, s7_pointer x)
{
  const s7_int loc = heap_location(sc, x);
  const s7_pointer p = (s7_pointer)alloc_big_pointer(sc, loc);
  sc->heap[loc] = p;
  (*(sc->free_heap_top++)) = p;
  unheap(x);        /* set_immutable(x); */ /* if there are GC troubles, this might catch them? */
  return(x);
}

#if S7_DEBUGGING
#define remove_gensym_from_heap(Sc, Gensym) remove_gensym_from_heap_1(Sc, Gensym, __func__, __LINE__)
static void remove_gensym_from_heap_1(s7_scheme *sc, s7_pointer x, const char *func, int line)
#else
static void remove_gensym_from_heap(s7_scheme *sc, s7_pointer x) /* x known to be a symbol and in the heap */
#endif
{
  const s7_int loc = heap_location(sc, x);
  sc->heap[loc] = (s7_pointer)alloc_big_pointer(sc, loc);
  (*(sc->free_heap_top++)) = sc->heap[loc];
#if S7_DEBUGGING
  x->gc_func = func; /* main culprit in s7test/t725 is (essentially) (symbol->keyword (gensym)) */
  x->gc_line = line;
#endif
  unheap(x); /* set UNHEAP bit in type(x) */
  {
    gc_list_t *gp = sc->gensyms;
    for (s7_int i = 0; i < gp->loc; i++) /* sc->gensyms reaches size 512 during s7test, but this search is called 3 times and costs nothing */
      if (gp->list[i] == x)
	{
	  for (s7_int j = i + 1; i < gp->loc - 1; i++, j++)
	    gp->list[i] = gp->list[j];
	  gp->list[i] = NULL;
	  gp->loc--;
	  break;
	}}
}

void remove_from_heap(s7_scheme *sc, s7_pointer x)
{
  /* global functions are very rarely redefined, so we can remove the function body from the heap when it is defined */
  if ((!x) || (is_free(x))) return;
  if (type_unchecked(x) == T_CHARACTER)
    {
      /* Unicode characters >255 are interned in sc->unicode_chars_table and can be shared
       * across multiple syntax trees. Removing them from the heap here can double-remove the
       * same cached character when another closure refers to it later.
       */
      return;
    }
  if (!in_heap(x)) return;
  if (is_pair(x))   /* all the compute time is here, might be faster to go down a level explicitly */
    {
      s7_pointer p = x;
      do {
	petrify(sc, p);
	remove_from_heap(sc, car(p));
	p = cdr(p);
      } while (is_pair(p) && (in_heap(p)));
      if (in_heap(p)) petrify(sc, p);
      return;
    }
  switch (type(x))
    {
    case T_LET: /* very rare */
      if (is_funclet(x)) set_immutable_let(x);
    case T_HASH_TABLE:
    case T_VECTOR:
      /* not byte|int|float|complex_vector or string because none of their elements are GC-able (so unheap below is ok)
       *   but hash-table and let seem like they need protection? And let does happen via define-class.
       */
      add_semipermanent_object(sc, x);
      return;
    case T_SYMBOL:
      if (is_gensym(x))
	remove_gensym_from_heap(sc, x);
      return;
    case T_CLOSURE: case T_CLOSURE_STAR:
    case T_MACRO:   case T_MACRO_STAR:
    case T_BACRO:   case T_BACRO_STAR:
      /* these need to be GC-protected! */
      add_semipermanent_object(sc, x);
      return;
    default: break;
    }
  petrify(sc, x);
}


/* -------------------------------- stacks -------------------------------- */

/* -------- op stack -------- */
#define OP_STACK_INITIAL_SIZE 64

#define op_stack_entry(Sc) (*(Sc->op_stack_now - 1))

#if S7_DEBUGGING

#else
#define push_op_stack(Sc, Op) (*Sc->op_stack_now++) = Op
#define pop_op_stack(Sc)      (*(--(Sc->op_stack_now)))
#endif




/* -------- main stack -------- */
/* stack_top_code changes.  If a function has a tail-call, the stack_top_code that form sees
 *   if stack_top_op==op-begin1 can change from call to call -- the begin actually refers
 *   to the caller, which is dependent on where the current function was called, so we can't hard-wire
 *   any optimizations based on that sequence.
 */

#define stack_op(Stack, Loc)         ((opcode_t)T_Op(stack_element(Stack, Loc)))
#define stack_args(Stack, Loc)       stack_element(Stack, Loc - 1)
#define stack_let(Stack, Loc)        stack_element(Stack, Loc - 2)
#define stack_code(Stack, Loc)       stack_element(Stack, Loc - 3)
#define set_stack_op(Stack, Loc, Op) stack_element(Stack, Loc) = (s7_pointer)(opcode_t)(Op)

#define stack_top_op(Sc)             ((opcode_t)T_Op(Sc->stack_end[-1]))
#define stack_top_op_unchecked(Sc)   ((opcode_t)(Sc->stack_end[-1]))
#define stack_top_args(Sc)           (Sc->stack_end[-2])
#define stack_top_let(Sc)            (Sc->stack_end[-3])
#define stack_top_code(Sc)           (Sc->stack_end[-4])
#define set_stack_top_op(Sc, Op)     Sc->stack_end[-1] = (s7_pointer)(opcode_t)(Op)
#define set_stack_top_args(Sc, Args) Sc->stack_end[-2] = Args
#define set_stack_top_code(Sc, Code) Sc->stack_end[-4] = Code

#define stack_end_code(Sc) Sc->stack_end[0]
#define stack_end_let(Sc)  Sc->stack_end[1]
#define stack_end_args(Sc) Sc->stack_end[2]
#define stack_end_op(Sc)   Sc->stack_end[3]

void s7_show_stack(s7_scheme *sc);

#if S7_DEBUGGING
#define pop_stack(Sc) pop_stack_1(Sc, __func__, __LINE__)

#define pop_stack_no_op(Sc) pop_stack_no_op_1(Sc, __func__, __LINE__)


#define push_stack(Sc, Op, Args, Code)	\
  do {s7_pointer *_end_; _end_ = Sc->stack_end; push_stack_1(Sc, Op, Args, Code, _end_, __func__, __LINE__);} while (0)

#define push_stack_no_code(Sc, Op, Args)        push_stack(Sc, Op, Args, Sc->unused)
#define push_stack_no_let_no_code(Sc, Op, Args) push_stack(Sc, Op, Args, Sc->unused)
#define push_stack_no_args(Sc, Op, Code)        push_stack(Sc, Op, Sc->unused, Code)
#define push_stack_no_let(Sc, Op, Args, Code)   push_stack(Sc, Op, Args, Code)
#define push_stack_op(Sc, Op)                   push_stack(Sc, Op, Sc->unused, Sc->unused)
#define push_stack_op_let(Sc, Op)               push_stack(Sc, Op, Sc->unused, Sc->unused)
#define push_stack_direct(Sc, Op)               push_stack(Sc, Op, Sc->args, Sc->code)
#define push_stack_no_args_direct(Sc, Op)       push_stack(Sc, Op, Sc->unused, Sc->code)
/* in the non-debugging case, the sc->unused's here are not set, so we can (later) pop free cells */

#else

#define pop_stack(Sc)       do {Sc->stack_end -= 4; memcpy((void *)Sc, (void *)(Sc->stack_end), 4 * sizeof(s7_pointer));} while (0)
#define pop_stack_no_op(Sc) do {Sc->stack_end -= 4; memcpy((void *)Sc, (void *)(Sc->stack_end), 3 * sizeof(s7_pointer));} while (0)

#define push_stack(Sc, Op, Args, Code) \
  do { \
      stack_end_code(Sc) = Code; \
      stack_end_let(Sc) = Sc->curlet; \
      stack_end_args(Sc) = Args; \
      stack_end_op(Sc) = (s7_pointer)(opcode_t)(Op); \
      Sc->stack_end += 4; \
  } while (0)

#define push_stack_direct(Sc, Op) \
  do { \
      Sc->cur_op = Op; \
      memcpy((void *)(Sc->stack_end), (void *)Sc, 4 * sizeof(s7_pointer)); \
      /* stack_end_op(Sc) = (s7_pointer)(opcode_t)(Op); */ \
      Sc->stack_end += 4; \
  } while (0)
/* is this faster with cur_op because of the cast to s7_pointer, or is callgrind messing up memcpy stats?
 *   time's output is all over the map.  I think the cur_op form should be slower, but callgrind disagrees.
 */

#define push_stack_no_code(Sc, Op, Args) \
  do { \
      stack_end_let(Sc) = Sc->curlet; \
      stack_end_args(Sc) = Args; \
      stack_end_op(Sc) = (s7_pointer)(opcode_t)(Op); \
      Sc->stack_end += 4; \
  } while (0)

#define push_stack_no_let_no_code(Sc, Op, Args) \
  do { \
      stack_end_args(Sc) = Args; \
      stack_end_op(Sc) = (s7_pointer)(opcode_t)(Op); \
      Sc->stack_end += 4; \
  } while (0)

#define push_stack_no_args(Sc, Op, Code) \
  do { \
      stack_end_code(Sc) = Code; \
      stack_end_let(Sc) = Sc->curlet; \
      stack_end_op(Sc) = (s7_pointer)(opcode_t)(Op); \
      Sc->stack_end += 4; \
  } while (0)

#define push_stack_no_args_direct(Sc, Op) \
  do { \
      memcpy((void *)(Sc->stack_end), (void *)Sc, 2 * sizeof(s7_pointer));	\
      stack_end_op(Sc) = (s7_pointer)(opcode_t)(Op); \
      Sc->stack_end += 4; \
  } while (0)

#define push_stack_no_let(Sc, Op, Args, Code) \
  do { \
      stack_end_code(Sc) = Code; \
      stack_end_args(Sc) = Args; \
      stack_end_op(Sc) = (s7_pointer)(opcode_t)(Op); \
      Sc->stack_end += 4; \
  } while (0)

#define push_stack_op(Sc, Op) \
  do { \
      stack_end_op(Sc) = (s7_pointer)(opcode_t)(Op); \
      Sc->stack_end += 4; \
  } while (0)

#define push_stack_op_let(Sc, Op) \
  do { \
      stack_end_let(Sc) = Sc->curlet; \
      stack_end_op(Sc) = (s7_pointer)(opcode_t)(Op); \
      Sc->stack_end += 4; \
  } while (0)
#endif
/* since we don't GC mark the stack past the stack_top, push_stack_no_args and friends can cause pop_stack to set
 *   sc->code and sc->args to currently free objects.
 */

#if S7_DEBUGGING
#define unstack_with(Sc, Op) unstack_1(Sc, Op, __func__, __LINE__)
#define unstack_gc_protect(Sc) unstack_with(Sc, OP_GC_PROTECT)
#else
#define unstack_gc_protect(Sc) Sc->stack_end -= 4
#define unstack_with(Sc, op) Sc->stack_end -= 4
#endif




#if S7_DEBUGGING
void s7_show_full_stack(s7_scheme *sc);

#define resize_stack(Sc) resize_stack_1(Sc, __func__, __LINE__)
#else
#endif

#define check_stack_size(Sc) do {if (Sc->stack_end >= Sc->stack_resize_trigger) resize_stack(Sc);} while (0)




#if S7_DEBUGGING
  static s7_pointer stack_protected1_1(s7_scheme *sc, opcode_t op, const char *func, int line)
  {
    if (stack_top_op(sc) != op)
      {
	fprintf(stderr, "%s[%d]: stack_protected1 %s\n", func, line, op_names[stack_top_op(sc)]);
	if (sc->stop_at_error) abort();
      }
    return(stack_top_args(sc));
  }

  static s7_pointer stack_protected2_1(s7_scheme *sc, opcode_t op, const char *func, int line)
  {
    if (stack_top_op(sc) != op)
      {
	fprintf(stderr, "%s[%d]: stack_protected2 %s\n", func, line, op_names[stack_top_op(sc)]);
	if (sc->stop_at_error) abort();
      }
    return(stack_top_code(sc));
  }

  static s7_pointer stack_protected3_1(s7_scheme *sc, opcode_t op, const char *func, int line)
  {
    if (stack_top_op(sc) != op)
      {
	fprintf(stderr, "%s[%d]: stack_protected3 %s\n", func, line, op_names[stack_top_op(sc)]);
	if (sc->stop_at_error) abort();
      }
    return(stack_top_let(sc));
  }

  #define stack_protected1(Sc, Op) stack_protected1_1(Sc, Op, __func__, __LINE__)
  #define stack_protected2(Sc, Op) stack_protected2_1(Sc, Op, __func__, __LINE__)
  #define stack_protected3(Sc, Op) stack_protected3_1(Sc, Op, __func__, __LINE__)

  #define set_stack_protected1(Sc, Val, Op) do {if (stack_top_op(Sc) != Op) fprintf(stderr, "%s[%d]: set_stack_protected1 %s\n", __func__, __LINE__, op_names[stack_top_op(Sc)]); stack_top_args(Sc) = Val;} while (0)
  #define set_stack_protected2(Sc, Val, Op) do {if (stack_top_op(Sc) != Op) fprintf(stderr, "%s[%d]: set_stack_protected2 %s\n", __func__, __LINE__, op_names[stack_top_op(Sc)]); stack_top_code(Sc) = Val;} while (0)
  #define set_stack_protected3(Sc, Val, Op) do {if (stack_top_op(Sc) != Op) fprintf(stderr, "%s[%d]: set_stack_protected3 %s\n", __func__, __LINE__, op_names[stack_top_op(Sc)]); stack_top_let(Sc) = Val;} while (0)

#else

  #define stack_protected1(Sc, Op) stack_top_args(Sc)
  #define stack_protected2(Sc, Op) stack_top_code(Sc)
  #define stack_protected3(Sc, Op) stack_top_let(Sc)

  #define set_stack_protected1(Sc, Val, Op) stack_top_args(Sc) = Val
  #define set_stack_protected2(Sc, Val, Op) stack_top_code(Sc) = Val
  #define set_stack_protected3(Sc, Val, Op) stack_top_let(Sc) = Val
#endif

#define gc_protected1(Sc) stack_protected1(Sc, OP_GC_PROTECT)
#define gc_protected2(Sc) stack_protected2(Sc, OP_GC_PROTECT)
#define gc_protected3(Sc) stack_protected3(Sc, OP_GC_PROTECT)

#define set_gc_protected1(Sc, Val) set_stack_protected1(Sc, Val, OP_GC_PROTECT)
#define set_gc_protected2(Sc, Val) set_stack_protected2(Sc, Val, OP_GC_PROTECT)
#define set_gc_protected3(Sc, Val) set_stack_protected3(Sc, Val, OP_GC_PROTECT)

#define map_unwind_list(Sc)          stack_protected3(Sc, OP_MAP_UNWIND)
#define set_map_unwind_list(Sc, Val) set_stack_protected3(Sc, Val, OP_MAP_UNWIND)

#define gc_protect_via_stack(Sc, Obj) push_stack_no_code(Sc, OP_GC_PROTECT, Obj)
#define gc_protect_via_stack_no_let(Sc, Obj) push_stack_no_let_no_code(Sc, OP_GC_PROTECT, Obj)
#define gc_protect_2_via_stack(Sc, X, Y) do {gc_protect_via_stack(Sc, X); set_gc_protected2(Sc, Y);} while (0)
  /* often X and Y are fx_calls, so push X, then set Y */
#define gc_protect_2_via_stack_no_let(Sc, X, Y) do {push_stack_no_let_no_code(Sc, OP_GC_PROTECT, X); set_gc_protected2(Sc, Y);} while (0)


/* -------------------------------- symbols -------------------------------- */




/* -------------------------------- symbol-table -------------------------------- */
s7_pointer make_simple_vector(s7_scheme *sc, s7_int len);

/* -------------------------------- gensym -------------------------------- */


/* -------------------------------- syntax? -------------------------------- */

/* -------------------------------- symbol helpers -------------------------------- */
/* s7i_is_gensym migrated to s7_scheme_symbol.c (uses is_gensym macro directly) */
/* s7i_symbol_name_cell migrated to s7_scheme_symbol.c (uses symbol_name_cell macro directly) */
/* s7i_symbol_name_length migrated to s7_scheme_symbol.c (uses symbol_name_length macro directly) */

/* -------------------------------- symbol? -------------------------------- */

/* should this also handle non-symbols such as "+nan.0"? */


/* -------------------------------- symbol->string -------------------------------- */
s7_pointer nil_string; /* permanent "" */
/* nil_vector is complicated by the many vector types, and s7test assumes it is mutable! and not eq? to other nil_vectors (watch out for add_vector!) */




/* string comparison bridge functions (defined after scheme_strcmp etc.) */



/* g_string_to_symbol_1 still needed by g_symbol in s7.c */


/* -------------------------------- symbol -------------------------------- */
s7_pointer s7i_string_append_1(s7_scheme *sc, s7_pointer args, s7_pointer caller);

/* -------- symbol-initial-value -------- */


/* -------- small symbol set -------- */

#if S7_DEBUGGING
enum {set_ignore, set_begin, set_end};

#if S7_DEBUGGING
#define symbol_is_in_small_symbol_set(Sc, Sym) symbol_is_in_small_symbol_set_1(Sc, Sym, __func__, __LINE__)

#define add_symbol_to_small_symbol_set(Sc, Sym) add_symbol_to_small_symbol_set_1(Sc, Sym, __func__, __LINE__)

#define clear_small_symbol_set(Sc) clear_small_symbol_set_1(Sc, set_ignore, __func__, __LINE__)

#define begin_small_symbol_set(Sc) clear_small_symbol_set_1(Sc, set_begin, __func__, __LINE__)
#define end_small_symbol_set(Sc)   clear_small_symbol_set_1(Sc, set_end, __func__, __LINE__)

#else

#define symbol_is_in_small_symbol_set(Sc, Sym) (small_symbol_tag(Sym) == Sc->small_symbol_tag)



#define begin_small_symbol_set(Sc) clear_small_symbol_set(Sc)
#define end_small_symbol_set(Sc)
#endif


/* -------- big symbol set -------- */
#define symbol_is_in_big_symbol_set(Sc, Sym) (big_symbol_tag(Sym) == Sc->big_symbol_tag)
#define clear_big_symbol_set(Sc) Sc->big_symbol_tag++



static void clear_small_symbol_set_1(s7_scheme *sc, int status, const char *func, int line)
{
  /* if running end is ok, begin is an error, if not running end is error, begin is ok */
  if (status == set_begin)
    {
      if (sc->small_symbol_set_state == set_begin)
	{
	  fprintf(stderr, "%s[%d]: small_symbol_set is running but begin requested (started at %s[%d])\n",
		  func, line, sc->small_symbol_set_func, sc->small_symbol_set_line);
	  if (sc->stop_at_error) abort();
	}
      sc->small_symbol_set_func = func;
      sc->small_symbol_set_line = line;
    }
  if ((status == set_end) && (sc->small_symbol_set_state == set_end))
    fprintf(stderr, "%s[%d]: small_symbol_set is not running but end requested (started at %s[%d])\n",
	    func, line, sc->small_symbol_set_func, sc->small_symbol_set_line);
  sc->small_symbol_set_state = status;

  if (sc->small_symbol_tag == 0) /* see comment below */
    {
      s7_pointer *els = vector_elements(sc->symbol_table);
      for (int32_t i = 0; i < SYMBOL_TABLE_SIZE; i++) /* clear old small_symbol_tags */
	for (s7_pointer syms = els[i]; is_pair(syms); syms = cdr(syms))
	  set_small_symbol_tag(car(syms), 0);
      sc->small_symbol_tag = 1;
    }
  else sc->small_symbol_tag++;
}

static s7_pointer add_symbol_to_small_symbol_set_1(s7_scheme *sc, s7_pointer sym, const char *func, int line)
{
  if (sc->small_symbol_set_state == set_end)
    fprintf(stderr, "%s[%d]: small_symbol_set add member but it's not running\n", func, line);
  set_small_symbol_tag(sym, sc->small_symbol_tag);
  return(sym);
}

static bool symbol_is_in_small_symbol_set_1(s7_scheme *sc, s7_pointer sym, const char *func, int line)
{
  if (sc->small_symbol_set_state == set_end)
    fprintf(stderr, "%s[%d]: small_symbol_set membership test but it's not running\n", func, line);
  return(small_symbol_tag(sym) == sc->small_symbol_tag);
}

#endif
/* -------- small symbol set -------- */

#if S7_DEBUGGING
enum {set_ignore, set_begin, set_end};

#define symbol_is_in_small_symbol_set(Sc, Sym) symbol_is_in_small_symbol_set_1(Sc, Sym, __func__, __LINE__)
static bool symbol_is_in_small_symbol_set_1(s7_scheme *sc, s7_pointer sym, const char *func, int line)
{
  if (sc->small_symbol_set_state == set_end)
    fprintf(stderr, "%s[%d]: small_symbol_set membership test but it's not running\n", func, line);
  return(small_symbol_tag(sym) == sc->small_symbol_tag);
}

#define add_symbol_to_small_symbol_set(Sc, Sym) add_symbol_to_small_symbol_set_1(Sc, Sym, __func__, __LINE__)
static s7_pointer add_symbol_to_small_symbol_set_1(s7_scheme *sc, s7_pointer sym, const char *func, int line)
{
  if (sc->small_symbol_set_state == set_end)
    fprintf(stderr, "%s[%d]: small_symbol_set add member but it's not running\n", func, line);
  set_small_symbol_tag(sym, sc->small_symbol_tag);
  return(sym);
}

#define clear_small_symbol_set(Sc) clear_small_symbol_set_1(Sc, set_ignore, __func__, __LINE__)
static void clear_small_symbol_set_1(s7_scheme *sc, int status, const char *func, int line)
{
  /* if running end is ok, begin is an error, if not running end is error, begin is ok */
  if (status == set_begin)
    {
      if (sc->small_symbol_set_state == set_begin)
	{
	  fprintf(stderr, "%s[%d]: small_symbol_set is running but begin requested (started at %s[%d])\n",
		  func, line, sc->small_symbol_set_func, sc->small_symbol_set_line);
	  if (sc->stop_at_error) abort();
	}
      sc->small_symbol_set_func = func;
      sc->small_symbol_set_line = line;
    }
  if ((status == set_end) && (sc->small_symbol_set_state == set_end))
    fprintf(stderr, "%s[%d]: small_symbol_set is not running but end requested (started at %s[%d])\n",
	    func, line, sc->small_symbol_set_func, sc->small_symbol_set_line);
  sc->small_symbol_set_state = status;

  if (sc->small_symbol_tag == 0) /* see comment below */
    {
      s7_pointer *els = vector_elements(sc->symbol_table);
      for (int32_t i = 0; i < SYMBOL_TABLE_SIZE; i++) /* clear old small_symbol_tags */
	for (s7_pointer syms = els[i]; is_pair(syms); syms = cdr(syms))
	  set_small_symbol_tag(car(syms), 0);
      sc->small_symbol_tag = 1;
    }
  else sc->small_symbol_tag++;
}

#define begin_small_symbol_set(Sc) clear_small_symbol_set_1(Sc, set_begin, __func__, __LINE__)
#define end_small_symbol_set(Sc)   clear_small_symbol_set_1(Sc, set_end, __func__, __LINE__)

#else

#define symbol_is_in_small_symbol_set(Sc, Sym) (small_symbol_tag(Sym) == Sc->small_symbol_tag)

static /* inline */ s7_pointer add_symbol_to_small_symbol_set(s7_scheme *sc, s7_pointer sym)
{
  set_small_symbol_tag(sym, sc->small_symbol_tag);
  return(sym);
}

static /* inline */ void clear_small_symbol_set(s7_scheme *sc)
{
  if (sc->small_symbol_tag == 0) /* or 2^32 - 1, but that's much slower than checking for 0 -- unsigned wrap around is defined in C */
    {
      s7_pointer *els = vector_elements(sc->symbol_table);
      for (int32_t i = 0; i < SYMBOL_TABLE_SIZE; i++) /* clear old small_symbol_tags */
	for (s7_pointer syms = els[i]; is_pair(syms); syms = cdr(syms))
	  set_small_symbol_tag(car(syms), 0);
      sc->small_symbol_tag = 1;
    }
  else sc->small_symbol_tag++;
}

#define begin_small_symbol_set(Sc) clear_small_symbol_set(Sc)
#define end_small_symbol_set(Sc)
#endif

void s7i_begin_small_symbol_set(s7_scheme *sc) { begin_small_symbol_set(sc); }
void s7i_end_small_symbol_set(s7_scheme *sc) { end_small_symbol_set(sc); }
s7_pointer s7i_add_symbol_to_small_symbol_set(s7_scheme *sc, s7_pointer sym) { return(add_symbol_to_small_symbol_set(sc, sym)); }
bool s7i_symbol_is_in_small_symbol_set(s7_scheme *sc, s7_pointer sym) { return(symbol_is_in_small_symbol_set(sc, sym)); }





#define symbol_is_in_big_symbol_set(Sc, Sym) (big_symbol_tag(Sym) == Sc->big_symbol_tag)
#define clear_big_symbol_set(Sc) Sc->big_symbol_tag++

s7_pointer add_symbol_to_big_symbol_set(s7_scheme *sc, s7_pointer sym)
{
  if (symbol_is_in_big_symbol_set(sc, sym)) symbol_shadows(sym)++; else symbol_clear_shadows(sym);
  set_big_symbol_tag(sym, sc->big_symbol_tag);
  return(sym);
}



/* -------------------------------- lets/slots -------------------------------- */
s7_pointer inline_make_let(s7_scheme *sc, s7_pointer old_let)
{
  s7_pointer new_let;
  new_cell(sc, new_let, T_LET | T_SAFE_PROCEDURE);
  let_set_id(new_let, ++sc->let_number);
  let_set_slots(new_let, slot_end);
  let_set_outlet(new_let, old_let);
  return(new_let);
}

extern inline s7_pointer make_let(s7_scheme *sc, s7_pointer old_let) {return(inline_make_let(sc, old_let));}

extern inline s7_pointer inline_make_let_with_slot(s7_scheme *sc, s7_pointer old_let, s7_pointer symbol, s7_pointer value)
{
  s7_pointer new_let, slot;
  sc->value = value;
  new_cell(sc, new_let, T_LET | T_SAFE_PROCEDURE);
  let_set_id(new_let, ++sc->let_number);
  let_set_outlet(new_let, old_let);
  new_cell_unchecked(sc, slot, T_SLOT);
  slot_set_symbol_and_value(slot, symbol, value);
  symbol_set_local_slot(symbol, sc->let_number, slot);
  slot_set_next(slot, slot_end);
  let_set_slots(new_let, slot);
  return(new_let);
}

static s7_pointer wrap_let_with_slot(s7_scheme *sc, s7_pointer old_let, s7_pointer symbol, s7_pointer value)
{
  s7_pointer let = wrap_let(sc, old_let); /* increments let_number */
  s7_pointer slot = wrap_slot(sc, symbol, value);
  symbol_set_local_slot(symbol, sc->let_number, slot);
  slot_set_next(slot, slot_end);
  let_set_slots(let, slot);
  return(let);
}

s7_pointer make_let_with_slot(s7_scheme *sc, s7_pointer old_let, s7_pointer symbol, s7_pointer value)
{
  return(inline_make_let_with_slot(sc, old_let, symbol, value));
}

Inline s7_pointer inline_make_let_with_two_slots(s7_scheme *sc, s7_pointer old_let,
							s7_pointer symbol1, s7_pointer value1, s7_pointer symbol2, s7_pointer value2)
{
  /* we leave value1/value2 computation order to the C compiler here -- in the old macro, it was explicitly value1 then value2
   *   this means any let in old scheme code that actually depends on the order may break -- it should be let*.
   */
  s7_pointer new_let, slot1, slot2;
  new_cell(sc, new_let, T_LET | T_SAFE_PROCEDURE);
  let_set_id(new_let, ++sc->let_number);
  let_set_outlet(new_let, old_let);

  new_cell_unchecked(sc, slot1, T_SLOT);
  slot_set_symbol_and_value(slot1, symbol1, value1);
  symbol_set_local_slot(symbol1, sc->let_number, slot1);
  let_set_slots(new_let, slot1);

  new_cell_unchecked(sc, slot2, T_SLOT);
  slot_set_symbol_and_value(slot2, symbol2, value2);
  symbol_set_local_slot(symbol2, sc->let_number, slot2);
  slot_set_next(slot2, slot_end);
  slot_set_next(slot1, slot2);
  return(new_let);
}

s7_pointer make_let_with_two_slots(s7_scheme *sc, s7_pointer old_let, s7_pointer symbol1, s7_pointer value1, s7_pointer symbol2, s7_pointer value2)
{
  return(inline_make_let_with_two_slots(sc, old_let, symbol1, value1, symbol2, value2));
}

/* in all these functions, symbol_set_local_slot should follow slot_set_value so that we can evaluate the slot's value in its old state */
extern inline void add_slot_unchecked(s7_scheme *sc, s7_pointer let, s7_pointer symbol, s7_pointer value, s7_uint id)
{
  s7_pointer slot;
  new_cell_unchecked(sc, slot, T_SLOT);
  slot_set_symbol_and_value(slot, symbol, value);
  slot_set_next(slot, let_slots(let));
  let_set_slots(let, slot);
  set_local(symbol);
  symbol_set_local_slot(symbol, id, slot);
}

s7_pointer add_slot_unchecked_no_local_slot(s7_scheme *sc, s7_pointer let, s7_pointer symbol, s7_pointer value)
{
  s7_pointer slot;
  new_cell_unchecked(sc, slot, T_SLOT);
  slot_set_symbol_and_value(slot, symbol, value);
  slot_set_next(slot, let_slots(let));
  let_set_slots(let, slot);
  set_local(symbol);
  return(slot);
}

#define add_slot(Sc, Let, Symbol, Value) add_slot_unchecked(Sc, Let, Symbol, Value, let_id(Let))

static inline s7_pointer add_slot_checked(s7_scheme *sc, s7_pointer let, s7_pointer symbol, s7_pointer value)
{
  s7_pointer slot;
  new_cell(sc, slot, T_SLOT);
  slot_set_symbol_and_value(slot, symbol, value);
  symbol_set_local_slot(symbol, let_id(let), slot);
  slot_set_next(slot, let_slots(let));
  let_set_slots(let, slot);
  return(slot);
}

extern inline s7_pointer add_slot_checked_with_id(s7_scheme *sc, s7_pointer let, s7_pointer symbol, s7_pointer value)
{
  s7_pointer slot;
  new_cell(sc, slot, T_SLOT);
  slot_set_symbol_and_value(slot, symbol, value);
  set_local(symbol);
  if (let_id(let) >= symbol_id(symbol))
    symbol_set_local_slot(symbol, let_id(let), slot);
  slot_set_next(slot, let_slots(let));
  let_set_slots(let, slot);
  return(slot);
}

s7_pointer add_slot_no_local(s7_scheme *sc, s7_pointer let, s7_pointer symbol, s7_pointer value) /* no symbol_set_local_slot, no set_local */
{
  s7_pointer slot;
  new_cell(sc, slot, T_SLOT);
  slot_set_symbol_and_value(slot, symbol, value);
  slot_set_next(slot, let_slots(let));
  let_set_slots(let, slot);
  return(slot);
}

s7_pointer add_slot_unchecked_with_id(s7_scheme *sc, s7_pointer let, s7_pointer symbol, s7_pointer value)
{
  s7_pointer slot;
  new_cell_unchecked(sc, slot, T_SLOT);
  slot_set_symbol_and_value(slot, symbol, value);
  set_local(symbol);
  if (let_id(let) >= symbol_id(symbol))
    symbol_set_local_slot(symbol, let_id(let), slot);
  slot_set_next(slot, let_slots(let));
  let_set_slots(let, slot);
  return(slot);
}

extern inline s7_pointer add_slot_at_end(s7_scheme *sc, s7_uint id, s7_pointer last_slot, s7_pointer symbol, s7_pointer value)
{
  s7_pointer slot;
  new_cell_unchecked(sc, slot, T_SLOT);
  slot_set_symbol_and_value(slot, symbol, value);
  slot_set_next(slot, slot_end);
  symbol_set_local_slot(symbol, id, slot);
  slot_set_next(last_slot, slot);
  return(slot);
}

s7_pointer add_slot_checked_at_end(s7_scheme *sc, s7_uint id, s7_pointer last_slot, s7_pointer symbol, s7_pointer value)
{ /* same as above but new_cell is checked */
  s7_pointer slot;
  new_cell(sc, slot, T_SLOT);
  slot_set_symbol_and_value(slot, symbol, value);
  slot_set_next(slot, slot_end);
  symbol_set_local_slot(symbol, id, slot);
  slot_set_next(last_slot, slot);
  return(slot);
}

s7_pointer add_slot_at_end_no_local(s7_scheme *sc, s7_pointer last_slot, s7_pointer symbol, s7_pointer value)
{
  s7_pointer slot;
  new_cell_unchecked(sc, slot, T_SLOT);
  slot_set_symbol_and_value(slot, symbol, value);
  slot_set_next(slot, slot_end);
  slot_set_next(last_slot, slot);
  return(slot);
}

static inline void make_let_with_three_slots(s7_scheme *sc, s7_pointer func, s7_pointer val1, s7_pointer val2, s7_pointer val3)
{
  s7_pointer last_slot, pars = closure_pars(func);
  set_curlet(sc, inline_make_let_with_two_slots(sc, closure_let(func), car(pars), val1, cadr(pars), val2));
  last_slot = next_slot(let_slots(sc->curlet));
  add_slot_at_end(sc, let_id(sc->curlet), last_slot, caddr(pars), val3);
}

static inline void make_let_with_four_slots(s7_scheme *sc, s7_pointer func, s7_pointer val1, s7_pointer val2, s7_pointer val3, s7_pointer val4)
{
  s7_pointer last_slot, pars = closure_pars(func);
  set_curlet(sc, inline_make_let_with_two_slots(sc, closure_let(func), car(pars), val1, cadr(pars), val2));
  pars = cddr(pars);
  last_slot = next_slot(let_slots(sc->curlet));
  last_slot = add_slot_at_end(sc, let_id(sc->curlet), last_slot, car(pars), val3);
  add_slot_at_end(sc, let_id(sc->curlet), last_slot, cadr(pars), val4);
}

static inline void make_let_with_five_slots(s7_scheme *sc, s7_pointer func, s7_pointer val1, s7_pointer val2, s7_pointer val3, s7_pointer val4, s7_pointer val5)
{
  s7_pointer last_slot, pars = closure_pars(func);
  set_curlet(sc, inline_make_let_with_two_slots(sc, closure_let(func), car(pars), val1, cadr(pars), val2));
  pars = cddr(pars);
  last_slot = next_slot(let_slots(sc->curlet));
  last_slot = add_slot_at_end(sc, let_id(sc->curlet), last_slot, car(pars), val3);
  pars = cdr(pars);
  last_slot = add_slot_at_end(sc, let_id(sc->curlet), last_slot, car(pars), val4);
  add_slot_at_end(sc, let_id(sc->curlet), last_slot, cadr(pars), val5);
}

#define update_slot(Slot, Val, Id) do {s7_pointer sym; slot_set_value(Slot, Val); sym = slot_symbol(Slot); symbol_set_local_slot_unincremented(sym, Id, Slot);} while (0)

s7_pointer update_let_with_slot(s7_scheme *sc, s7_pointer let, s7_pointer val)
{
  s7_pointer slot = let_slots(let);
  s7_int id = ++sc->let_number;
  if ((S7_DEBUGGING) && (slot == slot_end)) fprintf(stderr, "%s[%d]: no slot!\n", __func__, __LINE__);
  let_set_id(let, id);
  update_slot(slot, val, id);
  return(let);
}

s7_pointer update_let_with_two_slots(s7_scheme *sc, s7_pointer let, s7_pointer val1, s7_pointer val2)
{
  s7_pointer slot = let_slots(let);
  s7_int id = ++sc->let_number;
  let_set_id(let, id);
  update_slot(slot, val1, id); slot = next_slot(slot);
  update_slot(slot, val2, id);
  return(let);
}

s7_pointer update_let_with_three_slots(s7_scheme *sc, s7_pointer let, s7_pointer val1, s7_pointer val2, s7_pointer val3)
{
  s7_pointer slot = let_slots(let);
  const s7_int id = ++sc->let_number;
  let_set_id(let, id);
  update_slot(slot, val1, id); slot = next_slot(slot);
  update_slot(slot, val2, id); slot = next_slot(slot);
  update_slot(slot, val3, id);
  return(let);
}

static s7_pointer update_let_with_four_slots(s7_scheme *sc, s7_pointer let, s7_pointer val1, s7_pointer val2, s7_pointer val3, s7_pointer val4)
{
  s7_pointer slot = let_slots(let);
  const s7_int id = ++sc->let_number;
  let_set_id(let, id);
  update_slot(slot, val1, id); slot = next_slot(slot);
  update_slot(slot, val2, id); slot = next_slot(slot);
  update_slot(slot, val3, id); slot = next_slot(slot);
  update_slot(slot, val4, id);
  return(let);
}

s7_pointer call_setter(s7_scheme *sc, s7_pointer slot, s7_pointer old_value);

/* -------------------------------- let? -------------------------------- */

/* -------------------------------- funclet? -------------------------------- */

/* -------------------------------- unlet -------------------------------- */

/* -------------------------------- openlet? -------------------------------- */

/* -------------------------------- openlet -------------------------------- */

/* -------------------------------- coverlet -------------------------------- */

/* -------------------------------- varlet -------------------------------- */

/* -------------------------------- cutlet -------------------------------- */

/* -------------------------------- sublet -------------------------------- */

/* -------------------------------- inlet -------------------------------- */

#define g_inlet s7_inlet

bool is_proper_quote(s7_scheme *sc, s7_pointer p)
{
  return((is_safe_quoted_pair(sc, p)) &&
	 (is_pair(cdr(p))) &&
	 (is_null(cddr(p))));
}

/* -------------------------------- let->list -------------------------------- */
s7_pointer proper_list_reverse_in_place(s7_scheme *sc, s7_pointer list);

/* -------------------------------- let-ref -------------------------------- */

/* we need a self-id here for let_ref, but it needs to be a real s7_cell, not g_unlet_disabled itself, hence sc->unlet_disabled */

s7_pointer starlet(s7_scheme *sc, s7_int choice);

/* -------------------------------- let-set! -------------------------------- */

s7_pointer starlet_set_1(s7_scheme *sc, s7_pointer sym, s7_pointer val);

/* -------------------------------- rootlet -------------------------------- */

/* shadow_rootlet is a convenience for foreign function writers -- the C code can act as if it were loading everything into rootlet,
 *   but when actually loaded, everything can be shunted into a separate namespace (*motif* for example).
 */

/* -------------------------------- curlet -------------------------------- */

/* -------------------------------- outlet -------------------------------- */

/* -------------------------------- symbol lookup -------------------------------- */
static Inline s7_pointer inline_lookup_from(s7_scheme *sc, const s7_pointer symbol, s7_pointer let)
{
  /* splitting out the no-sc WITH_GCC case made no difference in speed, same if using s7_int id = symbol_id(symbol) */
  if (let_id(let) == symbol_id(symbol))
    return(local_value(symbol));
  if (let_id(let) > symbol_id(symbol)) /* let is newer so look back in the outlet chain */
    {
      do {let = let_outlet(let);} while (let_id(let) > symbol_id(symbol));
      if (let_id(let) == symbol_id(symbol))
	return(local_value(symbol));
    }
  for (; let; let = let_outlet(let))
    for (s7_pointer slot = let_slots(let); is_not_slot_end(slot); slot = next_slot(slot))
      if (slot_symbol(slot) == symbol)
	return(slot_value(slot));

  if (is_slot(global_slot(symbol)))
    return(global_value(symbol));
#if WITH_GCC && ((!__cplusplus) || (!__clang__))
  return(NULL); /* much faster than various alternatives */
#else
  return(unbound_variable(sc, symbol)); /* only use of sc */
#endif
}

#if WITH_GCC && S7_DEBUGGING
s7_pointer lookup_1(s7_scheme *sc, const s7_pointer symbol)
#else
s7_pointer lookup(s7_scheme *sc, const s7_pointer symbol) /* lookup_checked includes the unbound_variable call */
#endif
{
  return(inline_lookup_from(sc, symbol, sc->curlet));
}

s7_pointer s7i_lookup_p_p(s7_scheme *sc, s7_pointer symbol) {return(lookup(sc, symbol));}

s7_pointer lookup_slot_from(s7_pointer symbol, s7_pointer let)
{
  if (let_id(let) == symbol_id(symbol))
    return(T_Slt(local_slot(symbol)));
  if (let_id(let) > symbol_id(symbol))
    {
      do {let = let_outlet(let);} while (let_id(let) > symbol_id(symbol));
      if (let_id(let) == symbol_id(symbol))
	return(T_Slt(local_slot(symbol)));
    }
  for (; let; let = let_outlet(let))
    for (s7_pointer slot = let_slots(let); is_not_slot_end(slot); slot = next_slot(slot))
      if (slot_symbol(slot) == symbol)
	return(T_Slt(slot));
  return(T_Sld(global_slot(symbol))); /* #<undefined> when (define x ...) and x is not yet defined */
}

s7_pointer s7_slot(s7_scheme *sc, s7_pointer symbol) {return(lookup_slot_from(symbol, sc->curlet));}

s7_pointer lookup_slot_with_let(s7_scheme *sc, s7_pointer symbol, s7_pointer let) {return(lookup_slot_from(symbol, let));}

s7_pointer s7_slot_value(s7_pointer slot) {return(slot_value(slot));}

s7_pointer s7_slot_set_value(s7_scheme *sc, s7_pointer slot, s7_pointer value) {slot_set_value(slot, value); return(value);}

void s7_slot_set_real_value(s7_scheme *sc, s7_pointer slot, s7_double value) {set_real(slot_value(slot), value);}

s7_pointer symbol_to_local_slot(s7_scheme *sc, s7_pointer symbol, s7_pointer let) /* assumes e is a let */
{
  if (T_Let(let) == sc->rootlet)
    return(global_slot(symbol));
  if (!is_global(symbol))  /* i.e. rootlet is not the desired let, and the symbol might have a local value */
    for (s7_pointer slot = let_slots(let); is_not_slot_end(slot); slot = next_slot(slot))
      if (slot_symbol(slot) == symbol)
	return(slot);
  return(sc->undefined);
}

s7_pointer s7_symbol_value(s7_scheme *sc, s7_pointer sym)
{
  s7_pointer slot = s7_slot(sc, sym);
  return((is_slot(slot)) ? slot_value(slot) : sc->undefined);
}

s7_pointer s7_symbol_local_value(s7_scheme *sc, s7_pointer sym, s7_pointer let)
{
  if (let_id(let) == symbol_id(sym))
    return(local_value(sym));
  if (let_id(let) > symbol_id(sym))
    {
      do {let = let_outlet(let);} while (let_id(let) > symbol_id(sym));
      if (let_id(let) == symbol_id(sym))
	return(local_value(sym));
    }
  for (; let; let = let_outlet(let))
    for (s7_pointer slot = let_slots(let); is_not_slot_end(slot); slot = next_slot(slot))
      if (slot_symbol(slot) == sym)
	return(slot_value(slot));

  /* maybe let is local but sym is global but previously shadowed */
  if (is_slot(global_slot(sym)))
    return(global_value(sym));

  /* (let ((e (curlet))) (let ((a 1)) (symbol->value 'a e))) -> #<undefined> not 1 */
  return(sc->undefined); /* 29-Nov-17 */
}


/* -------------------------------- symbol->value -------------------------------- */
#define lookup_global(Sc, Sym) ((is_defined_global(Sym)) ? global_value(Sym) : lookup_checked(Sc, Sym))

s7_pointer s7_symbol_set_value(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  s7_pointer slot = s7_slot(sc, sym);   /* if immutable should this return an error? */
  if (is_slot(slot))
    slot_set_value(slot, val); /* with_hook? */
  return(val);
}

/* -------------------------------- symbol->dynamic-value -------------------------------- */

bool direct_memq(const s7_pointer symbol, s7_pointer symbols) /* also used in s7_stacktrace.c */
{
  for (s7_pointer syms = symbols; is_pair(syms); syms = cdr(syms))
    if (car(syms) == symbol)
      return(true);
  return(false);
}

static bool direct_translucent_member(const s7_pointer symbol, s7_pointer symbols)
{
  for (s7_pointer syms = symbols; is_pair(syms); syms = cdr(syms))
    {
      if (car(syms) == symbol) return(true);
      if ((is_pair(car(syms))) && (is_translucent(caar(syms))) && (is_pair(cdar(syms))) && (cadar(syms) == symbol)) return(true);
    }
  return(false);
}

static bool direct_assq(const s7_pointer symbol, s7_pointer symbols) /* used only below in do_symbol_is_safe */
{
  for (s7_pointer syms = symbols; is_pair(syms); syms = cdr(syms))
    if (caar(syms) == symbol)
      return(true);
  return(false);
}






static s7_pointer collect_variables(s7_scheme *sc, s7_pointer lst, s7_pointer var_list)
{
  /* collect local variable names from let/do (pre-error-check), 20 overhead in tgen -> 14 if cons_unchecked below */
  begin_temp(sc->y, var_list);
  for (s7_pointer p = lst; is_pair(p); p = cdr(p))
    sc->y = cons(sc, add_symbol_to_big_symbol_set(sc, caar(p)), sc->y);
  return_with_end_temp(sc->y);
}

s7_pointer collect_parameters(s7_scheme *sc, s7_pointer lst, s7_pointer var_list)
{
  /* collect local variable names from lambda arglists (pre-error-check) */
  s7_pointer pars;
  const s7_int the_un_id = ++sc->let_number;
  if (is_normal_symbol(lst))
    {
      symbol_set_id(lst, the_un_id);
      return(cons(sc, add_symbol_to_big_symbol_set(sc, lst), var_list));
    }
  begin_temp(sc->y, var_list);
  for (pars = lst; is_pair(pars); pars = cdr(pars))
    {
      s7_pointer par = car(pars);
      if (is_pair(par))
	par = car(par);
      if (is_normal_symbol(par))
	{
	  symbol_set_id(par, the_un_id);
	  sc->y = cons(sc, add_symbol_to_big_symbol_set(sc, par), sc->y);
	}}
  if (is_normal_symbol(pars)) /* rest arg */
    {
      symbol_set_id(pars, the_un_id);
      sc->y = cons(sc, add_symbol_to_big_symbol_set(sc, pars), sc->y);
    }
  return_with_end_temp(sc->y);
}

void clear_all_optimizations(s7_scheme *sc, s7_pointer p)
{
  if (is_unquoted_pair(sc, p))
    {
      if ((is_optimized(p)) &&
 	  (((optimize_op(p) >= first_unhoppable_op) ||  /* avoid clearing hop ops, fx_function and op_unknown* need to be cleared */
	    (!op_has_hop(p)))))
	{
	  clear_optimized(p);     /* includes T_SYNTACTIC */
	  clear_optimize_op(p);
	}
      clear_all_optimizations(sc, cdr(p));
      clear_all_optimizations(sc, car(p));
    }
}

static s7_pointer add_trace(s7_scheme *sc, s7_pointer code)
{
  if ((is_pair(car(code))) && (caar(code) == sc->trace_in_symbol))
    return(code);
  return(cons_unchecked(sc, list_2(sc, sc->trace_in_symbol, list_1(sc, sc->curlet_symbol)), code));
}

static s7_pointer add_profile(s7_scheme *sc, s7_pointer code)
{
  s7_pointer result;
  if ((is_pair(car(code))) && (caar(code) == sc->profile_in_symbol))
    return(code);
  result = cons_unchecked(sc, list_3(sc, sc->profile_in_symbol, make_integer_unchecked(sc, sc->profile_position), list_1(sc, sc->curlet_symbol)), code);
  sc->profile_position++;
  set_unsafe_optimize_op(car(result), OP_PROFILE_IN);
  return(result);
}

static bool tree_has_definer(s7_scheme *sc, s7_pointer tree)
{
  for (s7_pointer p = tree; is_pair(p); p = cdr(p))
    if (tree_has_definer(sc, car(p)))
      return(true);
  return((is_symbol(tree)) && (is_definer(tree)));
}

static s7_pointer cur_op_to_caller(s7_scheme *sc, opcode_t op)
{
  switch (op)
    {
    case OP_DEFINE_MACRO:          return(sc->define_macro_symbol);
    case OP_DEFINE_MACRO_STAR:     return(sc->define_macro_star_symbol);
    case OP_DEFINE_BACRO:          return(sc->define_bacro_symbol);
    case OP_DEFINE_BACRO_STAR:     return(sc->define_bacro_star_symbol);
    case OP_DEFINE_EXPANSION:      return(sc->define_expansion_symbol);
    case OP_DEFINE_EXPANSION_STAR: return(sc->define_expansion_star_symbol);
    case OP_MACRO:                 return(sc->macro_symbol);
    case OP_MACRO_STAR:            return(sc->macro_star_symbol);
    case OP_BACRO:                 return(sc->bacro_symbol);
    case OP_BACRO_STAR:            return(sc->bacro_star_symbol);
    default:
      if (S7_DEBUGGING) fprintf(stderr, "%s[%d]: %s?\n", __func__, __LINE__, op_names[op]);
    }
  return(NULL);
}

typedef enum {opt_bad, opt_ok, opt_oops} opt_t;
#include "s7_optimize_func.h"
opt_t optimize(s7_scheme *sc, s7_pointer code, int32_t hop, s7_pointer let_or_list);

static s7_pointer make_macro(s7_scheme *sc, opcode_t op, bool named)
{
  s7_pointer mac, body, mac_name = NULL;
  s7_uint typ;
  if (SHOW_EVAL_OPS) fprintf(stderr, "  %s[%d]: %d, %s\n", __func__, __LINE__, named, display_truncated(sc->code));
  switch (op)
    {
    case OP_DEFINE_MACRO:      case OP_MACRO:      typ = T_MACRO;      break;
    case OP_DEFINE_MACRO_STAR: case OP_MACRO_STAR: typ = T_MACRO_STAR; break;
    case OP_DEFINE_BACRO:      case OP_BACRO:      typ = T_BACRO;      break;
    case OP_DEFINE_BACRO_STAR: case OP_BACRO_STAR: typ = T_BACRO_STAR; break;
    case OP_DEFINE_EXPANSION:      typ = T_MACRO | ((sc->curlet != sc->rootlet) ? 0 : T_EXPANSION); break; /* local expansions are just normal macros */
    case OP_DEFINE_EXPANSION_STAR: typ = T_MACRO_STAR | ((sc->curlet != sc->rootlet) ? 0 : T_EXPANSION); break;
    default:
      if (S7_DEBUGGING) fprintf(stderr, "%s[%d]: got %s\n", __func__, __LINE__, op_names[op]);
      typ = T_MACRO;
      break;
    }
  new_cell(sc, mac, typ | T_DONT_EVAL_ARGS);
  closure_set_pars(mac, (named) ? cdar(sc->code) : car(sc->code));
  body = cdr(sc->code);
  closure_set_body(mac, body);
  closure_set_setter(mac, sc->F);
  closure_set_let(mac, sc->curlet);
  closure_set_arity(mac, CLOSURE_ARITY_NOT_SET);
  sc->capture_let_counter++;
  gc_protect_via_stack(sc, mac);

  if (named)
    {
      s7_pointer mac_slot;
      mac_name = caar(sc->code);
      if (((op == OP_DEFINE_EXPANSION) || (op == OP_DEFINE_EXPANSION_STAR)) &&
	  (sc->curlet == sc->rootlet))
	set_full_type(mac_name, T_EXPANSION | T_SYMBOL | (full_type(mac_name) & T_UNHEAP));

      /* symbol? macro name has already been checked, find name in let, and define it */
      mac_slot = symbol_to_local_slot(sc, mac_name, sc->curlet); /* returns global_slot(symbol) if sc->curlet == nil */

      if (is_slot(mac_slot))
	{
	  if (is_immutable_slot(mac_slot))
	    immutable_object_error_nr(sc, set_elist_3(sc, wrap_string(sc, "can't ~S ~S; it is immutable", 28), cur_op_to_caller(sc, op), mac_name));

	  if ((sc->curlet == sc->nil) && (!in_rootlet(mac_slot)))
	    add_slot_to_rootlet(sc, mac_slot);
	  slot_set_value_with_hook(mac_slot, mac);
	}
      else s7_make_slot(sc, sc->curlet, mac_name, mac); /* was current but we've checked immutable already */
      if (tree_has_definer(sc, body))
	set_is_definer(mac_name);                       /* (list-values 'define ...) t101-13 */
    }
  clear_big_symbol_set(sc);
  if ((!is_either_bacro(mac)) &&
      (optimize(sc, body, 1, collect_parameters(sc, closure_pars(mac), sc->nil)) == opt_oops))
    clear_all_optimizations(sc, body);
  clear_big_symbol_set(sc);

  if (sc->debug > 1) /* no profile here */
    closure_set_body(mac, add_trace(sc, body));

  unstack_gc_protect(sc);
  if (named)
    {
      set_pair_macro(closure_body(mac), mac_name);
      set_has_pair_macro(mac);
      if (has_location(car(sc->code)))
	{
	  pair_set_location(closure_body(mac), pair_location(car(sc->code)));
	  set_has_location(closure_body(mac));
	}}
  /* passed to maclet in apply_macro et al, copied in copy_closure */

  /* we can't add the T_EXPANSION bit ourselves if
   *  ((mac_name) && (!is_bacro(mac_name)) && (!is_expansion(mac_name)) && (sc->curlet == sc->rootlet) && (is_global(mac_name)))
   * because the user might reuse mac_name locally later, and our hidden expansion setting will cause the s7 reader to try to
   * treat that reuse as a call of the original macro.
   */
  return(mac);
}

s7_pointer make_closure_unchecked(s7_scheme *sc, s7_pointer args, s7_pointer code, s7_uint type, int32_t arity)
{
  s7_pointer new_func;
  new_cell_unchecked(sc, new_func, (type | closure_bits(code)));
  closure_set_pars(new_func, args);
  closure_set_let(new_func, sc->curlet);
  closure_set_setter(new_func, sc->F);
  closure_set_arity(new_func, arity);
  closure_set_body(new_func, code);
  if (is_pair(cdr(code))) set_closure_has_multiform(new_func); else set_closure_has_one_form(new_func);
  sc->capture_let_counter++;
  return(new_func);
}

static inline s7_pointer make_closure_gc_checked(s7_scheme *sc, s7_pointer args, s7_pointer code, s7_uint type, int32_t arity) /* inline 100>1% tgc, 35=2% texit */
{ /* used in op_lambda_unchecked to avoid enormous call overhead if using make_closure  -- this code is repetitive but faster */
  s7_pointer new_func;
  new_cell(sc, new_func, (type | closure_bits(code)));
  closure_set_pars(new_func, args);
  closure_set_let(new_func, sc->curlet);
  closure_set_setter(new_func, sc->F);
  closure_set_arity(new_func, arity);
  closure_set_body(new_func, code);
  if (is_pair(cdr(code))) set_closure_has_multiform(new_func); else set_closure_has_one_form(new_func);
  sc->capture_let_counter++;
  return(new_func);
}

static s7_pointer make_closure(s7_scheme *sc, s7_pointer args, s7_pointer code, s7_uint type, int32_t arity)
{
  /* this is called (almost?) every time a lambda form is evaluated, or during letrec, etc */
  s7_pointer new_func;
  new_cell(sc, new_func, (type | closure_bits(code)));
  closure_set_pars(new_func, args);
  closure_set_let(new_func, sc->curlet);
  closure_set_setter(new_func, sc->F);
  closure_set_arity(new_func, arity);
  closure_set_body(new_func, code);                /* in case add_trace triggers GC, new func (x) needs some legit body for mark_closure */
  if (sc->debug_or_profile)
    {
      gc_protect_via_stack(sc, new_func);          /* GC protect func during add_trace */
      closure_set_body(new_func, (sc->debug > 1) ? add_trace(sc, code) : add_profile(sc, code));
      set_closure_has_multiform(new_func);
      unstack_gc_protect(sc);
    }
  else
    if (is_pair(cdr(code)))
      set_closure_has_multiform(new_func);
    else set_closure_has_one_form(new_func);
  sc->capture_let_counter++;
  return(new_func);
}

int32_t closure_length(s7_scheme *sc, s7_pointer clo)
{
  /* we can't use let_length(sc, closure_let(clo)) because the closure_let(closure)
   *   changes.  So the open bit is not always on.  Besides, the fallbacks need to be for closures, not lets.
   */
  s7_pointer length_func = find_method(sc, closure_let(clo), sc->length_symbol);
  if (length_func != sc->undefined)
    return((int32_t)s7_integer(s7_apply_function(sc, length_func, set_plist_1(sc, clo))));
  /* there are cases where this should raise a wrong-type-arg error, but for now... */
  return(-1);
}

static s7_pointer cons_unchecked_with_type(s7_scheme *sc, s7_pointer p, s7_pointer a, s7_pointer b) /* (used only in copy_tree_with_type) */
{
  s7_pointer new_pair;
  new_cell_unchecked(sc, new_pair, full_type(p) & (TYPE_MASK | T_IMMUTABLE | T_SAFE_PROCEDURE));
  set_car(new_pair, a);
  set_cdr(new_pair, b);
  return(new_pair);
}

s7_pointer copy_tree_with_type(s7_scheme *sc, s7_pointer tree)
{
  /* if sc->safety > no_safety, '(1 2) is set immutable by the reader, but eval (in that safety case) calls
   *   copy_body on the incoming tree, so we have to preserve T_IMMUTABLE in that case.
   * if tree is something like (+ 1 (car '#1=(2 . #1#))), we have to see the quoted list and not copy it.
   * Before getting here, we have checked that there is room for the entire tree (in copy_body), or 8192 cells (in list_values) in the free heap.
   */
#if WITH_GCC
  #define COPY_TREE_WITH_TYPE(P) ({s7_pointer _p; _p = P; \
                                   cons_unchecked_with_type(sc, _p, (is_unquoted_pair(sc, car(_p))) ? copy_tree_with_type(sc, car(_p)) : car(_p), \
                                                                    (is_unquoted_pair(sc, cdr(_p))) ? copy_tree_with_type(sc, cdr(_p)) : cdr(_p));})
#else
  #define COPY_TREE_WITH_TYPE(P) copy_tree_with_type(sc, P)
#endif
  return(cons_unchecked_with_type(sc, tree,
				  (is_unquoted_pair(sc, car(tree))) ? COPY_TREE_WITH_TYPE(car(tree)) : car(tree),
				  (is_unquoted_pair(sc, cdr(tree))) ? COPY_TREE_WITH_TYPE(cdr(tree)) : cdr(tree)));
}

s7_pointer copy_tree(s7_scheme *sc, s7_pointer tree)
{
#if WITH_GCC
  #define COPY_TREE(P) ({s7_pointer _p; _p = P; \
                         cons_unchecked(sc, (is_unquoted_pair(sc, car(_p))) ? copy_tree(sc, car(_p)) : car(_p), \
                                            (is_pair(cdr(_p))) ? copy_tree(sc, cdr(_p)) : cdr(_p));})
#else
  #define COPY_TREE(P) copy_tree(sc, P)
#endif
  return(cons_unchecked(sc,
			(is_unquoted_pair(sc, car(tree))) ? COPY_TREE(car(tree)) : car(tree),
			(is_pair(cdr(tree))) ? COPY_TREE(cdr(tree)) : cdr(tree)));
}


/* -------------------------------- tree-cyclic? -------------------------------- */




/* -------------------------------- defined? -------------------------------- */











/* (define (func a) (let ((cvar (+ a 1))) cvar)) (define-constant cvar 23) (func 1) -> ;can't bind an immutable object: cvar
 * (let ((aaa 1)) (define-constant aaa 32) (set! aaa 3)) -> set!: can't alter immutable object: aaa
 */



/* -------------------------------- keyword? -------------------------------- */

/* -------------------------------- string->keyword -------------------------------- */
s7_pointer s7_make_keyword(s7_scheme *sc, const char *key)
{
  const size_t slen = (size_t)safe_strlen(key);
  block_t *b = inline_mallocate(sc, slen + 2);
  char *name = (char *)block_data(b);
  name[0] = ':';
  memcpy((void *)(name + 1), (const void *)key, slen);
  name[slen + 1] = '\0';
  {
    s7_pointer sym = inline_make_symbol(sc, name, slen + 1); /* keyword slot etc taken care of here (in new_symbol actually) */
    liberate(sc, b);
    return(sym);
  }
}

/* -------------------------------- keyword->symbol -------------------------------- */

/* -------------------------------- symbol->keyword -------------------------------- */
#define symbol_to_keyword(Sc, Sym) s7_make_keyword(Sc, symbol_name(Sym))

/* -------------------------------- c-pointer? -------------------------------- */

/* -------------------------------- c-pointer -------------------------------- */




#define NUM_C_POINTER_WRAPPERS 16 /* need at least 9 for gsl */




/* -------------------------------- c-pointer-info -------------------------------- */

/* -------------------------------- c-pointer-type -------------------------------- */

/* -------------------------------- c-pointer-weak1/2 -------------------------------- */

/* -------------------------------- c-pointer->list -------------------------------- */

s7_pointer b_simple_setter(s7_scheme *sc, int32_t typer, s7_pointer args);

#include "s7_continuation.h"
#include "library_liii_random.h"


/* -------------------------------- numbers -------------------------------- */
block_t *string_to_block(s7_scheme *sc, const char *p, s7_int len)
{
  block_t *b = inline_mallocate(sc, len + 1);
  char *bp = (char *)block_data(b);
  memcpy((void *)bp, (const void *)p, len);
  bp[len] = '\0';
  return(b);
}

Inline s7_pointer inline_block_to_string(s7_scheme *sc, block_t *block, s7_int len)
{
  s7_pointer new_string;
  new_cell(sc, new_string, T_STRING | T_SAFE_PROCEDURE);
  string_block(new_string) = block;
  string_value(new_string) = (char *)block_data(block);
  string_length(new_string) = len;
  string_value(new_string)[len] = '\0';
  string_hash(new_string) = 0;
  add_string(sc, new_string);
  return(new_string);
}

s7_pointer block_to_string(s7_scheme *sc, block_t *block, s7_int len) {return(inline_block_to_string(sc, block, len));}

bool is_zero(s7_pointer x);
bool is_positive(s7_scheme *sc, s7_pointer x);
bool is_negative(s7_scheme *sc, s7_pointer x);

/* is_NaN is declared in s7_scheme_inexact.h and defined in s7_scheme_inexact.c */
/* callgrind says this is faster than isnan, I think (very confusing data...) */

#if defined(__sun) && defined(__SVR4)
  static bool is_inf(s7_double x) {return((x == x) && (is_NaN(x - x)));} /* there's no isinf in Solaris */
#else
#if !MS_WINDOWS
  #if __cplusplus
    #define is_inf(x) std::isinf(x)
  #else
    #define is_inf(x) isinf(x)
  #endif
#else
  static bool is_inf(s7_double x) {return((x == x) && (is_NaN(x - x)));}  /* Another possibility: (x * 0) != 0 */

#if (_MSC_VER < 1700)
  /* in MS C, we need to provide inverse hyperbolic trig funcs and cbrt */
  static double asinh(double x) {return(log(x + sqrt(1.0 + x * x)));}
  static double acosh(double x) {return(log(x + sqrt(x * x - 1.0)));}
  /* perhaps less prone to numerical troubles (untested): 2.0 * log(sqrt(0.5 * (x + 1.0)) + sqrt(0.5 * (x - 1.0))) */
  static double atanh(double x) {return(log((1.0 + x) / (1.0 - x)) / 2.0);}
  static double cbrt(double x) {if (x >= 0.0) return(pow(x, 1.0 / 3.0)); return(-pow(-x, 1.0 / 3.0));}
#endif
#endif /* windows */
#endif /* not sun */

/* no similar support for +inf.0 because inf is just a single bit pattern in ieee754 */


/* -------- gmp stuff -------- */

#ifndef HAVE_OVERFLOW_CHECKS
  #if ((defined(__clang__) && (!POINTER_32) && ((__clang_major__ > 3) || (__clang_major__ == 3 && __clang_minor__ >= 4))) || (defined(__GNUC__) && (__GNUC__ >= 5)))
    #define HAVE_OVERFLOW_CHECKS 1
  #else
    #define HAVE_OVERFLOW_CHECKS 0
    #pragma message("no arithmetic overflow checks in this version of s7")
    /* these are untested */
    static bool add_overflow(s7_int A, s7_int B, s7_int *C) {*C = A + B; return(false);}        /* #define add_overflow(A, B, C) 0 */
    static bool subtract_overflow(s7_int A, s7_int B, s7_int *C) {*C = A - B; return(false);}   /* #define subtract_overflow(A, B, C) 0 */
    static bool multiply_overflow(s7_int A, s7_int B, s7_int *C) {*C = A * B; return(false);}   /* #define multiply_overflow(A, B, C) 0 */
  #endif
#endif

#if (defined(__clang__) && (!POINTER_32) && ((__clang_major__ > 3) || (__clang_major__ == 3 && __clang_minor__ >= 4)))
  #define subtract_overflow(A, B, C)       __builtin_ssubll_overflow((long long)A, (long long)B, (long long *)C)
  #define add_overflow(A, B, C)            __builtin_saddll_overflow((long long)A, (long long)B, (long long *)C)
  #define multiply_overflow(A, B, C)       __builtin_smulll_overflow((long long)A, (long long)B, (long long *)C)
  #define int32_add_overflow(A, B, C)      __builtin_sadd_overflow(A, B, C)
  #define int32_multiply_overflow(A, B, C) __builtin_smul_overflow(A, B, C)
#else
#if (defined(__GNUC__) && (__GNUC__ >= 5))
  #define subtract_overflow(A, B, C)       __builtin_sub_overflow(A, B, C)
  #define add_overflow(A, B, C)            __builtin_add_overflow(A, B, C)
  #define multiply_overflow(A, B, C)       __builtin_mul_overflow(A, B, C)
  #define int32_add_overflow(A, B, C)      __builtin_add_overflow(A, B, C)
  #define int32_multiply_overflow(A, B, C) __builtin_mul_overflow(A, B, C)
#endif
#endif

/* s7_int_abs is defined in s7_internal_helpers.h */
/* can't use abs even in gcc -- it doesn't work with s7_ints! */

#if !__NetBSD__
  #define s7_fabsl(X) fabsl(X)
#else
  static double s7_fabsl(long_double x) {return((signbit(x)) ? -x : x);}
#endif

/* for g_log, we also need round. this version is from stackoverflow, see also r5rs_round below */
static double s7_round(double number) {return((number < 0.0) ? ceil(number - 0.5) : floor(number + 0.5));}

#if HAVE_COMPLEX_NUMBERS
#if __cplusplus
  #define _Complex_I (complex<s7_double>(0.0, 1.0))
  #define creal(x) Real(x)
  #define cimag(x) Imag(x)
  #define carg(x) arg(x)
  #define cabs(x) abs(x)
  #define csqrt(x) sqrt(x)
  #define cpow(x, y) pow(x, y)
  #define clog(x) log(x)
  #define cexp(x) exp(x)
  #define csin(x) sin(x)
  #define ccos(x) cos(x)
  #define ctan(x) tan(x)
  #define csinh(x) sinh(x)
  #define ccosh(x) cosh(x)
  #define ctanh(x) tanh(x)
  #define casin(x) asin(x)
  #define cacos(x) acos(x)
  #define catan(x) atan(x)
  #define casinh(x) asinh(x)
  #define cacosh(x) acosh(x)
  #define catanh(x) atanh(x)
#endif


#if !HAVE_COMPLEX_TRIG
#if __cplusplus

  static s7_complex ctan(s7_complex z)   {return(csin(z) / ccos(z));}
  static s7_complex ctanh(s7_complex z)  {return(csinh(z) / ccosh(z));}
  static s7_complex casin(s7_complex z)  {return(-s7_complex_i * clog(s7_complex_i * z + csqrt(1.0 - z * z)));}
  static s7_complex cacos(s7_complex z)  {return(-s7_complex_i * clog(z + s7_complex_i * csqrt(1.0 - z * z)));}
  static s7_complex catan(s7_complex z)  {return(s7_complex_i * clog((s7_complex_i + z) / (s7_complex_i - z)) / 2.0);}
  static s7_complex casinh(s7_complex z) {return(clog(z + csqrt(1.0 + z * z)));}
  static s7_complex cacosh(s7_complex z) {return(clog(z + csqrt(z * z - 1.0)));}
  static s7_complex catanh(s7_complex z) {return(clog((1.0 + z) / (1.0 - z)) / 2.0);}
#else

#if (!defined(__FreeBSD__)) || (__FreeBSD__ < 12)
static s7_complex clog(s7_complex z) {return(log(fabs(cabs(z))) + carg(z) * s7_complex_i);}
s7_complex cpow(s7_complex x, s7_complex y)
{
  s7_double r = cabs(x);
  s7_double theta = carg(x);
  s7_double yre = creal(y);
  s7_double yim = cimag(y);
  s7_double nr = exp(yre * log(r) - yim * theta);
  s7_double ntheta = yre * theta + yim * log(r);
  return(nr * cos(ntheta) + (nr * sin(ntheta)) * s7_complex_i);
}
#endif
#if (!defined(__FreeBSD__)) || (__FreeBSD__ < 9) /* untested -- this orignally looked at __FreeBSD_version which apparently no longer exists */
  static s7_complex cexp(s7_complex z) {return(exp(creal(z)) * cos(cimag(z)) + (exp(creal(z)) * sin(cimag(z))) * s7_complex_i);}
#endif

#if (!defined(__FreeBSD__)) || (__FreeBSD__ < 10)
  static s7_complex csin(s7_complex z)   {return(sin(creal(z)) * cosh(cimag(z)) + (cos(creal(z)) * sinh(cimag(z))) * s7_complex_i);}
  static s7_complex ccos(s7_complex z)   {return(cos(creal(z)) * cosh(cimag(z)) + (-sin(creal(z)) * sinh(cimag(z))) * s7_complex_i);}
  static s7_complex csinh(s7_complex z)  {return(sinh(creal(z)) * cos(cimag(z)) + (cosh(creal(z)) * sin(cimag(z))) * s7_complex_i);}
  static s7_complex ccosh(s7_complex z)  {return(cosh(creal(z)) * cos(cimag(z)) + (sinh(creal(z)) * sin(cimag(z))) * s7_complex_i);}
  static s7_complex ctan(s7_complex z)   {return(csin(z) / ccos(z));}
  static s7_complex ctanh(s7_complex z)  {return(csinh(z) / ccosh(z));}
  static s7_complex casin(s7_complex z)  {return(-s7_complex_i * clog(s7_complex_i * z + csqrt(1.0 - z * z)));}
  static s7_complex cacos(s7_complex z)  {return(-s7_complex_i * clog(z + s7_complex_i * csqrt(1.0 - z * z)));}
  static s7_complex catan(s7_complex z)  {return(s7_complex_i * clog((s7_complex_i + z) / (s7_complex_i - z)) / 2.0);}
  static s7_complex catanh(s7_complex z) {return(clog((1.0 + z) / (1.0 - z)) / 2.0);}
  static s7_complex casinh(s7_complex z) {return(clog(z + csqrt(1.0 + z * z)));}
  static s7_complex cacosh(s7_complex z) {return(clog(z + csqrt(z * z - 1.0)));}
#endif /* not FreeBSD 10 */
#endif /* not c++ */
#endif /* not HAVE_COMPLEX_TRIG */

#else  /* not HAVE_COMPLEX_NUMBERS */
  #define _Complex_I 1.0
  #define creal(x) 0.0
  #define cimag(x) 0.0
  #define csin(x) sin(x)
  #define casin(x) x
  #define ccos(x) cos(x)
  #define cacos(x) x
  #define ctan(x) x
  #define catan(x) x
  #define csinh(x) x
  #define casinh(x) x
  #define ccosh(x) x
  #define cacosh(x) x
  #define ctanh(x) x
  #define catanh(x) x
  #define cexp(x) exp(x)
  #define cpow(x, y) pow(x, y)
  #define clog(x) log(x)
  #define csqrt(x) sqrt(x)
  #define conj(x) x
#endif

#ifdef __OpenBSD__
  /* openbsd's builtin versions of these functions are not usable */
  static s7_complex catanh_1(s7_complex z) {return(clog((1.0 + z) / (1.0 - z)) / 2.0);}
  static s7_complex casinh_1(s7_complex z) {return(clog(z + csqrt(1.0 + z * z)));}
  static s7_complex cacosh_1(s7_complex z) {return(clog(z + csqrt(z * z - 1.0)));}
#endif
#ifdef __NetBSD__
  static s7_complex catanh_1(s7_complex z) {return(clog((1.0 + z) / (1.0 - z)) / 2.0);}
  static s7_complex casinh_1(s7_complex z) {return(clog(z + csqrt(1.0 + z * z)));}
#endif

#if S7_DEBUGGING
#define make_mutable_integer(Sc, N) make_mutable_integer_1(Sc, N, __func__, __LINE__)
static s7_pointer make_mutable_integer_1(s7_scheme *sc, s7_int n, const char *func, int line)
#else
s7_pointer make_mutable_integer(s7_scheme *sc, s7_int n)
#endif
{
  s7_pointer new_int;
  new_cell(sc, new_int, T_INTEGER | T_MUTABLE);
#if S7_DEBUGGING
  new_int->carrier_line = __LINE__;
  new_int->gc_line = line;
  new_int->gc_func = func;
#endif
  set_integer(new_int, n);
  return(new_int);
}

#if S7_DEBUGGING
#define make_mutable_real(Sc, N) make_mutable_real_1(Sc, N, __func__, __LINE__)
#else
#define make_mutable_real(Sc, N) s7_make_mutable_real(Sc, N)
#endif

/* like s7_make_complex, but keeps a zero imaginary part (R7RS: an inexact zero imaginary part is a complex, not a real) */

s7_pointer c_complex_to_s7(s7_scheme *sc, s7_complex z) {return(make_complex(sc, creal(z), cimag(z)));}

/* using make_ratio here is a desperate kludge trying to maintain backwards compatibility; internally we use make_ratio_with_div_check below */

/* -------------------------------- exact complex numbers -------------------------------- */
/* R7RS 6.2.1: an exact complex number has exact real and imaginary parts.  Both parts are stored
 * inline as exact rationals (num/den with den > 0 and gcd(|num|, den) == 1), so an exact complex
 * needs no gc-visible sub-objects.  An exact complex always has a non-zero imaginary part: when the
 * imaginary part is an exact zero the result collapses to an exact real, exactly as make-rectangular
 * already does for (make-rectangular 3 0).
 *
 * If an intermediate computation overflows s7_int we fall back to the inexact (double) result, which
 * R7RS 6.2.1 explicitly allows ("silently represent it by an inexact number").  In bignum mode the
 * Scheme-level (liii bignum) reader hook still takes precedence, so nothing changes there.
 */




/* Portable overflow-checked s7_int arithmetic, exported via s7_internal_helpers.h for the exact
 * complex bridges in the s7_scheme_*.c files.  These are intentionally self-contained: the
 * add_overflow/multiply_overflow macros above are gcc/clang builtins, and on MSVC (where xmake
 * defines HAVE_OVERFLOW_CHECKS=0) those names are not defined at all, so referencing them here
 * would be an unresolved external (LNK2019).  The unsigned-arithmetic add check and the
 * CERT INT32-C style multiply check below need no compiler builtins and work on every platform.
 */

enum {XC_OP_ADD, XC_OP_SUB, XC_OP_MUL, XC_OP_DIV};

/* normalize num/den; false if den is 0 or a negation would overflow */

/* x must be exact (integer, ratio or exact complex) */

/* r must be normalized */

/* rl and im must be normalized; an exact zero imaginary part collapses to an exact real */

/* rl and im are exact reals (integer or ratio); NULL if either is not exact, or on overflow */

/* x is an exact complex */

/* parse the two parts of an exact complex literal (see make_atom).
 * rl_str/im_str are the (sign-less for im) magnitude strings, rl_slash/im_slash point just after
 * a '/' if the part is a ratio.  NULL if anything overflows or is not an exact rational -- the
 * caller then falls back to the inexact (double) reading. */

/* exact result of an operation on two exact numbers (at least one an exact complex).
 * NULL if the operands are not both exact, or if the exact computation overflows -- in both
 * cases the caller falls back to the inexact (double) result. */

#define WITH_OVERFLOW_ERROR true
#define WITHOUT_OVERFLOW_ERROR false

#define INT64_TO_DOUBLE_LIMIT (1LL << 53)
#define DOUBLE_TO_INT64_LIMIT (1LL << 53)

/* 9007199254740991LL is where a truncated double starts to skip integers (expt 2 53) = ca 1e16
 *   (ceiling (+ 1e16 1)) -> 10000000000000000
 *   (> 9007199254740993.0 9007199254740992.0) -> #f ; in non-gmp 64-bit doubles
 * but we can't fix this except in the gmp case because:
 *   (integer-decode-float (+ (expt 2.0 62) 100)) -> (4503599627370496 10 1)
 *   (integer-decode-float (+ (expt 2.0 62) 500)) -> (4503599627370496 10 1)
 *   (> (+ (expt 2.0 62) 500) (+ (expt 2.0 62) 100)) -> #f ; non-gmp again
 * i.e. the bits are identical.  We can't even detect when it has happened (without tedious effort), so should
 *   we just give an error for any floor (or whatever) of an arg>1e16?  (sin has a similar problem)?
 *   I think in the non-gmp case I'll throw an error in these cases because the results are bogus:
 *   (floor (+ (expt 2.0 62) 512)) -> 4611686018427387904
 *   (floor (+ (expt 2.0 62) 513)) -> 4611686018427388928
 * another case at the edge: (round 9007199254740992.51) -> 9007199254740992
 * This spells trouble for normal arithmetic in this range.  If no gmp,
 *    (- (+ (expt 2.0 62) 512) (+ (expt 2.0 62) 513)) = -1024.0 (should be -1.0)
 *    but we don't currently give an error in this case -- not sure what the right thing is.
 */

/* -------- optimize exponents -------- */

#define MAX_POW 64 /* faster startup if 32, but much slower in tbig; also waiting until use to init_pows is faster at startup, but slower in tbig */
static double **pepow = NULL; /* [17][MAX_POW * 2]; */


/* dtoa (Grisu2 double-to-ASCII) is now in s7_dtoa.c */
#ifndef WITH_DTOA
  #define WITH_DTOA 1
#endif


/* -------------------------------- number->string -------------------------------- */
const char dignum[] = "0123456789abcdef";

#define is_white_space(C) white_space[C]
  /* this is much faster than C's isspace, and does not depend on the current locale.
   * if c == EOF (-1), it indexes into the empty (0) slot we preallocated below white_space
   */

/* Number reader functions moved to src/s7_number_reader.c */
  #define is_digit(Chr, Rad) ((digits[(uint8_t)Chr] < Rad) || ((Chr == sc->number_separator) && (sc->number_separator != '\0')))
/* Number reader functions moved to src/s7_number_reader.c */
  #define is_digit(Chr, Rad) (digits[(uint8_t)Chr] < Rad)
/* Number reader functions moved to src/s7_number_reader.c */
/* -------------------------------- string->number -------------------------------- */

/* (abs|magnitude -9223372036854775808) won't work here */


/* -------------------------------- inexact helpers -------------------------------- */
#if !HAVE_COMPLEX_NUMBERS
  s7_pointer no_complex_numbers_string;
#endif

/* -------------------------------- log -------------------------------- */


/* ---------------------------------------- add ---------------------------------------- */

static s7_pointer integer_ratio_add_if_overflow_to_real_or_rational(s7_scheme *sc, s7_pointer x, s7_pointer y) /* x: int, y:ratio */
{
#if HAVE_OVERFLOW_CHECKS
  s7_int z;
  if ((multiply_overflow(integer(x), denominator(y), &z)) ||
      (add_overflow(z, numerator(y), &z)))
    {
      if (WITH_WARNINGS) s7_warn(sc, 128, "integer + ratio overflow: (+ %" ld64 " %" ld64 "/%" ld64 ")\n", integer(x), numerator(y), denominator(y));
      return(make_real(sc, (long_double)integer(x) + fraction(y)));
    }
    return(make_ratio(sc, z, denominator(y)));
#else
  return(make_ratio(sc, integer(x) * denominator(y) + numerator(y), denominator(y)));
#endif
}

#define parcel_out_fractions(X, Y) do {d1 = denominator(x); n1 = numerator(x); d2 = denominator(y); n2 = numerator(y);} while (0)
/* add_out_x|y here (as in lt_out_x|y) gives a small speed-up, say 3-7 callgrind units, about 2% */



static inline s7_pointer add_if_overflow_to_real_wrapped(s7_scheme *sc, s7_int x, s7_int y)
{
#if HAVE_OVERFLOW_CHECKS
  s7_int val;
  if (add_overflow(x, y, &val))
    {
      if (WITH_WARNINGS) s7_warn(sc, 128, "integer add overflow: (+ %" ld64 " %" ld64 ")\n", x, y);
      return(wrap_real(sc, (long_double)x + (long_double)y));
    }
  return(wrap_integer(sc, val));
#else
  return(wrap_integer(sc, x + y));
#endif
}





static s7_pointer add_p_ppp_wrapped(s7_scheme *sc, s7_pointer x, s7_pointer y, s7_pointer z)
{
  if ((is_t_integer(x)) && (is_t_integer(y)) && (is_t_integer(z)))
    {
#if HAVE_OVERFLOW_CHECKS
      s7_int val;
      if ((!add_overflow(integer(x), integer(y), &val)) &&
	  (!add_overflow(val, integer(z), &val)))
	return(wrap_integer(sc, val));
      if (WITH_WARNINGS) s7_warn(sc, 128, "integer add overflow: (+ %" ld64 " %" ld64 " %" ld64 ")\n", integer(x), integer(y), integer(z));
      return(wrap_real(sc, (long_double)integer(x) + (long_double)integer(y) + (long_double)integer(z)));
#else
      return(wrap_integer(sc, integer(x) + integer(y) + integer(z)));
#endif
    }
  if ((is_t_real(x)) && (is_t_real(y)) && (is_t_real(z)))
    return(wrap_real(sc, real(x) + real(y) + real(z)));
  {
    s7_pointer num = add_p_pp_wrapped(sc, x, y);
    sc->error_argnum = 1;
    num = add_p_pp_wrapped(sc, num, z);
    sc->error_argnum = 0;
    return(num);
  }
}












/* ---------------------------------------- subtract ---------------------------------------- */


/* ---------------------------------------- multiply ---------------------------------------- */
#define QUOTIENT_FLOAT_LIMIT 1e13
#define QUOTIENT_INT_LIMIT 10000000000000
/* fraction(x) is not accurate enough if it involves numbers over e18 even when done with long_doubles */


/* ---------------------------------------- divide ---------------------------------------- */













/* -------------------------------- quotient -------------------------------- */

s7_int quotient_i_ii_unchecked(s7_int i1, s7_int i2) {return(i1 / i2);} /* i2 > 0 */

s7_pointer s7i_quotient_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y) {return(quotient_p_pp(sc, x, y));}

/* -------------------------------- remainder -------------------------------- */

#define REMAINDER_FLOAT_LIMIT 1e13

s7_int remainder_i_ii_unchecked(s7_int i1, s7_int i2) {return(i1 % i2);} /* i2 > 1 */

s7_pointer s7i_remainder_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y) {return(remainder_p_pp(sc, x, y));}

/* -------------------------------- modulo -------------------------------- */

s7_pointer s7i_modulo_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y) {return(modulo_p_pp(sc, x, y));}

/* ---------------------------------------- max ---------------------------------------- */

#define is_real_via_method(sc, p) ((is_real(p)) || ((has_active_methods(sc, p)) && (is_real_via_method_1(sc, p))))

#define max_out_x(Sc, X, Y) method_or_bust_pp(Sc, X, Sc->max_symbol, X, Y, Sc->type_names[T_REAL], 1)
#define max_out_y(Sc, X, Y) method_or_bust_pp(Sc, Y, Sc->max_symbol, X, Y, Sc->type_names[T_REAL], 2)





/* ---------------------------------------- min ---------------------------------------- */
#define min_out_x(Sc, X, Y) method_or_bust_pp(Sc, X, Sc->min_symbol, X, Y, Sc->type_names[T_REAL], 1)
#define min_out_y(Sc, X, Y) method_or_bust_pp(Sc, Y, Sc->min_symbol, X, Y, Sc->type_names[T_REAL], 2)





/* ---------------------------------------- = ---------------------------------------- */













/* ---------------------------------------- < ---------------------------------------- */















/* ---------------------------------------- <= ---------------------------------------- */









/* bridge for g_leq_2 migration */




/* ---------------------------------------- > ---------------------------------------- */












/* ---------------------------------------- >= ---------------------------------------- */





/* bridge for g_geq_2 migration */







/* ---------------------------------------- real-part ---------------------------------------- */

/* ---------------------------------------- imag-part ---------------------------------------- */

/* ---------------------------------------- numerator denominator ---------------------------------------- */



/* ---------------------------------------- number? bignum? complex? integer? byte? rational? real?  ---------------------------------------- */




/* ---------------------------------------- nan? ---------------------------------------- */


/* ---------------------------------------- zero? ---------------------------------------- */




#if !WITH_PURE_S7
/* ---------------------------------------- exact<->inexact exact? inexact? ---------------------------------------- */


/* ---------------------------------------- integer-length ---------------------------------------- */


#endif /* !pure s7 */


/* ---------------------------------------- integer-decode-float ---------------------------------------- */


/* random-state and random moved to library_liii_random.c */


uint8_t uppers[256], lowers[256];














/* -------------------------------- string-position -------------------------------- */

/* -------------------------------- strings -------------------------------- */



#define NUM_STRING_WRAPPERS 8
















/* -------------------------------- make-string -------------------------------- */



#if !WITH_PURE_S7
/* -------------------------------- string-length -------------------------------- */

#endif


/* -------------------------------- string-ref -------------------------------- */

/* -------------------------------- string-append -------------------------------- */
s7_pointer c_object_length(s7_scheme *sc, s7_pointer obj);








/* length and copy moved to src/s7_object_sequence.c; declarations used by
 *   the rest of s7.c are listed below (mirrored in s7_object_sequence.h). */
void init_length_functions(void);
s7_pointer pair_length(s7_scheme *sc, s7_pointer a);
s7_pointer str_length(s7_scheme *sc, s7_pointer str);
s7_pointer copy_p_p(s7_scheme *sc, s7_pointer source);
s7_pointer s7_copy_1(s7_scheme *sc, s7_pointer caller, s7_pointer args);
s7_pointer g_length(s7_scheme *sc, s7_pointer args);

#define g_copy s7_copy

static void check_for_substring_temp(s7_scheme *sc, s7_pointer expr);



/* -------------------------------- substring -------------------------------- */





/* -------------------------------- string-copy -------------------------------- */



/* -------------------------------- string comparisons -------------------------------- */



/* string comparison bridge functions */


/* s7i_is_keyword_symbol migrated to s7_scheme_symbol.c (g_is_keyword uses sc->is_keyword_symbol directly) */
/* s7i_is_symbol_symbol migrated to s7_scheme_symbol.c (g_is_symbol uses sc->is_symbol_symbol directly) */
/* s7i_is_input_port_symbol migrated to s7_port.c (g_is_input_port uses sc->is_input_port_symbol directly) */
/* s7i_is_iterator_symbol migrated to s7_iterator.c (g_is_iterator uses sc->is_iterator_symbol directly) */
/* s7i_is_gensym_symbol migrated to s7_scheme_symbol.c (g_is_gensym uses sc->is_gensym_symbol directly) */
/* s7i_is_syntax_symbol migrated to s7_scheme_symbol.c (g_is_syntax uses sc->is_syntax_symbol directly) */
/* s7i_is_let_symbol migrated to s7_scheme_let.c (g_is_let uses sc->is_let_symbol directly) */
/* s7i_is_c_object_symbol migrated to s7_c_object.c (g_is_c_object uses sc->is_c_object_symbol directly) */

/* bridge functions for s7_scheme_predicate.c migration */
/* s7i_has_methods migrated to s7_scheme_let.c (g_is_openlet uses has_methods macro directly) */
/* s7i_is_funclet migrated to s7_scheme_let.c (g_is_funclet uses is_funclet macro directly) */
/* s7i_is_maclet migrated to s7_scheme_let.c (g_is_funclet uses is_maclet macro directly) */
/* s7i_is_openlet_symbol migrated to s7_scheme_let.c (g_is_openlet uses sc->is_openlet_symbol directly) */
/* s7i_is_funclet_symbol migrated to s7_scheme_let.c (g_is_funclet uses sc->is_funclet_symbol directly) */

/* bridge functions for g_c_pointer_info and g_c_pointer_type migration */

/* bridge functions for g_tree_is_cyclic and g_type_of migration */





#if !WITH_PURE_S7



#endif /* pure s7 */


/* -------------------------------- string-fill! -------------------------------- */

/* -------------------------------- string -------------------------------- */




/* -------------------------------- list->string -------------------------------- */
#if !WITH_PURE_S7
#define H_list_to_string "(list->string lst) appends all the list's characters into one string; (apply string lst)"
#define Q_list_to_string s7_make_signature(sc, 2, sc->is_string_symbol, sc->is_proper_list_symbol)
#endif


/* -------------------------------- string->list -------------------------------- */

#if !WITH_PURE_S7
#define H_string_to_list "(string->list str start end) returns the elements of the string str in a list; (map values str)"
#define Q_string_to_list s7_make_circular_signature(sc, 2, 3, sc->is_proper_list_symbol, sc->is_string_symbol, sc->is_integer_symbol)

#endif


/* Port and I/O functions moved to src/s7_port.c */
  #define H_is_char_ready "(char-ready? (port (current-input-port))) returns #t if a character is ready for input on the given port"
  #define Q_is_char_ready s7_make_signature(sc, 2, sc->is_boolean_symbol, sc->is_input_port_symbol)
/* Port and I/O functions moved to src/s7_port.c */
#define FORMAT_PORT_LENGTH 128
/* Port and I/O functions moved to src/s7_port.c */
#define declare_jump_info() bool old_longjmp; setjmp_loc_t old_jump_loc; jump_loc_t jump_loc; Jmp_Buf *old_goto_start; Jmp_Buf new_goto_start
/* Port and I/O functions moved to src/s7_port.c */
#define store_jump_info(Sc)			\
  do {						\
      old_longjmp = Sc->longjmp_ok;		\
      old_jump_loc = Sc->setjmp_loc;		\
      old_goto_start = Sc->goto_start;		\
  } while (0)
/* Port and I/O functions moved to src/s7_port.c */
#define restore_jump_info(Sc)			\
  do {						\
    Sc->longjmp_ok = old_longjmp;		\
    Sc->setjmp_loc = old_jump_loc;		\
    Sc->goto_start = old_goto_start;		\
    if ((jump_loc == error_jump) &&		\
	(Sc->longjmp_ok))			\
      LongJmp(*(Sc->goto_start), error_jump);	\
  } while (0)
/* Port and I/O functions moved to src/s7_port.c */
#define set_jump_info(Sc, Tag)			\
  do {						\
    Sc->longjmp_ok = true;			\
    Sc->setjmp_loc = Tag;			\
    jump_loc = (jump_loc_t)SetJmp(new_goto_start, 1);	\
    Sc->goto_start = &new_goto_start;		\
  } while (0)
/* Port and I/O functions moved to src/s7_port.c */
/* Port and I/O functions moved to src/s7_port.c */
#define op_with_io_1(Sc) (((s7_function)(opt1(Sc->code, OPT1_ANY)))(Sc, Sc->nil))
/* Port and I/O functions moved to src/s7_port.c */

/* -------------------------------- iterators -------------------------------- */
#if S7_DEBUGGING




#endif


/* -------------------------------- iterator? -------------------------------- */





















static s7_pointer pair_iterate_1(s7_scheme *sc, s7_pointer iter);




/* -------------------------------- make-iterator -------------------------------- */

s7_pointer starlet_make_iterator(s7_scheme *sc, s7_pointer iter);
s7_int c_object_length_to_int(s7_scheme *sc, s7_pointer obj);




/* -------------------------------- iterate -------------------------------- */





/* -------------------------------- iterator-at-end? -------------------------------- */


/* -------------------------------- iterator-sequence -------------------------------- */

/* iterator-length and iterator-position run up against the function iterator */

/* pair_append: general pair utility used by eval and the writer */

/* -------------------------------- s7i helpers for s7_scheme_write.c -------------------------------- */

/* s7i_port_is_binary migrated to s7_port.c (g_is_binary_port/g_is_textual_port use port_is_binary macro directly) */












/* s7i_iterator_sequence migrated to s7_iterator.c (g_iterator_sequence uses iterator_sequence directly) */









/* -------------------------------- object->string -------------------------------- */



/* -------------------------------- write -------------------------------- */



/* -------------------------------- display -------------------------------- */


/* display may not be following the spec: (display '("a" #\b)): ("a" #\b), whereas Guile says (a b), in s7 write here == display, Guile write == s7 write */


/* -------------------------------- call-with-output-string -------------------------------- */


/* -------------------------------- call-with-output-file -------------------------------- */


/* -------------------------------- with-output-to-string -------------------------------- */


/* -------------------------------- with-output-to-file -------------------------------- */


/* -------------------------------- lists -------------------------------- */









/* -------------------------------------------------------------------------------- */

/* ---------------- tree-leaves, tree-memq, tree-set-memq, tree-count ---------------- */
/* migrated to s7_liii_tree.c */

/* -------------------------------- pair? -------------------------------- */

/* -------------------------------- list? -------------------------------- */


/* -------------------------------- proper-list? -------------------------------- */



/* -------------------------------- make-list -------------------------------- */

 s7_pointer make_list(s7_scheme *sc, s7_int len, s7_pointer init)
{
  switch (len)
    {
    case 0: return(sc->nil);
    case 1: return(T_Pair(cons(sc, init, sc->nil)));
    case 2: return(T_Pair(cons_unchecked(sc, init, cons(sc, init, sc->nil))));
    case 3: return(T_Pair(cons_unchecked(sc, init, cons_unchecked(sc, init, cons(sc, init, sc->nil)))));
    case 4: return(T_Pair(cons_unchecked(sc, init, cons_unchecked(sc, init, cons_unchecked(sc, init, cons(sc, init, sc->nil))))));
    case 5: return(T_Pair(cons_unchecked(sc, init, cons_unchecked(sc, init, cons_unchecked(sc, init, cons_unchecked(sc, init, cons(sc, init, sc->nil)))))));
    case 6: return(T_Pair(cons_unchecked(sc, init, cons_unchecked(sc, init, cons_unchecked(sc, init,
                    cons_unchecked(sc, init, cons_unchecked(sc, init, cons(sc, init, sc->nil))))))));
    case 7: return(T_Pair(cons_unchecked(sc, init, cons_unchecked(sc, init, cons_unchecked(sc, init,
		    cons_unchecked(sc, init, cons_unchecked(sc, init, cons_unchecked(sc, init, cons(sc, init, sc->nil)))))))));
    default: break;
    }
  return(make_big_list(sc, len, init));
}


/* -------------------------------- list-ref -------------------------------- */

s7_pointer implicit_index(s7_scheme *sc, s7_pointer obj, s7_pointer indices);

/* -------------------------------- list-set! -------------------------------- */

/* g_list_set and g_list_set_i are now defined in s7_liii_list.c */

/* -------------------------------- list-tail -------------------------------- */

/* -------------------------------- cons -------------------------------- */

/* -------- car -------- */

/* -------- cdr -------- */

/* -------- caar --------*/

/* -------- cadr --------*/

/* -------- cdar -------- */

/* -------- cddr -------- */

/* -------- caaar -------- */

/* -------- caadr -------- */

/* -------- cadar -------- */

/* -------- cdaar -------- */

/* -------- caddr -------- */

/* -------- cdddr -------- */

/* -------- cdadr -------- */

/* -------- cddar -------- */

/* -------- caaaar -------- */

/* -------- caaadr -------- */

/* -------- caadar -------- */

/* -------- cadaar -------- */

/* -------- caaddr -------- */

/* -------- cadddr -------- */

/* -------- cadadr -------- */

/* -------- caddar -------- */

/* -------- cdaaar -------- */

/* -------- cdaadr -------- */

/* -------- cdadar -------- */

/* -------- cddaar -------- */

/* -------- cdaddr -------- */

/* -------- cddddr -------- */

/* -------- cddadr -------- */

/* -------- cdddar -------- */

/* -------------------------------- assoc assv assq -------------------------------- */

/* bridge for g_assq migration */

/* bridge for g_assv migration */

/* a naming experiment, "q_" to match signature "Q_" */
s7_pointer lookup_1(s7_scheme *sc, const s7_pointer symbol);
s7_pointer s7_length(s7_scheme *sc, s7_pointer obj);
s7_pointer make_list(s7_scheme *sc, s7_int len, s7_pointer init);
s7_pointer make_mutable_integer(s7_scheme *sc, s7_int n);
bool has_safe_steppers(s7_scheme *sc, s7_pointer let);
s7_pointer opt_integer_symbol(s7_scheme *sc, s7_pointer sym);
#define q_call(o) o->v[0]
void s7_warn(s7_scheme *sc, s7_int len, const char *ctrl, ...);
opt_info * alloc_opt_info(s7_scheme *sc);
bool p_to_b(opt_info *o);
s7_pointer opt_float_any_nv(s7_scheme *sc);
s7_pointer opt_int_any_nv(s7_scheme *sc);
s7_pointer opt_cell_any_nv(s7_scheme *sc);
s7_pointer opt_bool_any_nv(s7_scheme *sc);
s7_int opt_i_ii_sc_sub(opt_info *o);
s7_int opt_i_7pii_ssf(opt_info *o);
s7_int opt_i_7pii_ssf_vset(opt_info *o);
s7_int opt_i_7pii_ssc(opt_info *o);
s7_int opt_set_i_i_f(opt_info *o);
s7_int opt_set_i_i_fm(opt_info *o);
s7_int opt_set_i_i_fo(opt_info *o);
s7_int opt_set_i_i_fom(opt_info *o);
s7_int opt_i_pi_ss_ivref(opt_info *o);
s7_double opt_d_id_sf(opt_info *o);
s7_double opt_d_dd_sc_sub(opt_info *o);
s7_double opt_d_dd_ff_o2(opt_info *o);
s7_double opt_d_7pid_ssc(opt_info *o);
s7_double opt_d_7pid_ss_ss(opt_info *o);
s7_double opt_fmv(opt_info *o);
s7_double opt_set_d_d_f(opt_info *o);
s7_double opt_set_d_d_fm(opt_info *o);
bool opt_b_dd_sc_lt(opt_info *o);
bool opt_b_ii_sc_lt(opt_info *o);
bool opt_b_ii_sc_lt_0(opt_info *o);
s7_pointer opt_p_pip_sss_vset(opt_info *o);
s7_pointer opt_p_pip_ssc(opt_info *o);
s7_pointer opt_p_pip_sso(opt_info *o);
s7_pointer opt_p_ppp_sfs(opt_info *o);
s7_pointer opt_p_ppp_sss(opt_info *o);
s7_pointer opt_p_ppp_sss_mul(opt_info *o);
s7_pointer opt_p_ppp_sss_hset(opt_info *o);
void oo_idp_nr_fixup(opt_info *start);
s7_pointer opt_when_p_2(opt_info *o);
s7_pointer opt_unless_p_1(opt_info *o);
s7_pointer cond_value(opt_info *o);
s7_pointer opt_cond_1b(opt_info *o);
s7_pointer opt_if_bp(opt_info *o);
void let_set_has_pending_value(s7_pointer let);
void let_clear_has_pending_value(s7_scheme *sc, s7_pointer let);
bool tree_has_setters(s7_scheme *sc, s7_pointer tree);
bool do_passes_safety_check(s7_scheme *sc, s7_pointer body, s7_pointer stepper, s7_pointer step_vars, bool *has_set);
bool int_optimize(s7_scheme *sc, s7_pointer expr);
bool float_optimize(s7_scheme *sc, s7_pointer expr);
bool bool_optimize(s7_scheme *sc, s7_pointer expr);
bool bool_optimize_nw(s7_scheme *sc, s7_pointer expr);
bool cell_optimize(s7_scheme *sc, s7_pointer expr);
s7_pointer opt_if_nbp_fs(opt_info *o);
s7_pointer g_optimize(s7_scheme *sc, s7_pointer args);
s7_pfunc s7_bool_optimize(s7_scheme *sc, s7_pointer expr);
s7_pfunc s7_optimize(s7_scheme *sc, s7_pointer expr);
s7_pfunc s7_optimize_nv(s7_scheme *sc, s7_pointer expr);
s7_pfunc s7_cell_optimize(s7_scheme *sc, s7_pointer expr, bool nv);
s7_float_function s7_float_optimize(s7_scheme *sc, s7_pointer expr);

/* ---------------- member, memv, memq ---------------- */

/* I think (memq 'c '(a b . c)) should return #f because otherwise (memq () ...) would return the () at the end */
/* if memq's list is a quoted list, it won't be changing, so we can tell ahead of time that it is a proper list, and what its length is */

s7_pointer s7i_memq_2_p_pp(s7_scheme *sc, s7_pointer obj, s7_pointer lst) {return(memq_2_p_pp(sc, obj, lst));}

s7_pointer s7i_memq_4_p_pp(s7_scheme *sc, s7_pointer obj, s7_pointer lst) {return(memq_4_p_pp(sc, obj, lst));}

/* bridge for g_memv migration */

/* -------- s7i_ bridges for list p_p migration to s7_liii_list.c -------- */
s7_pointer s7i_inline_set_car(s7_scheme *sc, s7_pointer lst, s7_pointer value) {return(inline_set_car(sc, lst, value));}
s7_pointer s7i_inline_set_cdr(s7_scheme *sc, s7_pointer lst, s7_pointer value) {return(inline_set_cdr(sc, lst, value));}
bool s7i_is_simple(s7_pointer p) {return(is_simple(p));}
bool s7i_scheme_version_is_s7(s7_scheme *sc) {return(sc->scheme_version == sc->s7_symbol);}
s7_pointer s7i_assoc_1(s7_scheme *sc, s7_pointer obj, s7_pointer lst) {return(assoc_1(sc, obj, lst));}
s7_pointer s7i_memv_number(s7_scheme *sc, s7_pointer obj, s7_pointer lst) {return(memv_number(sc, obj, lst));}
s7_pointer s7i_member(s7_scheme *sc, s7_pointer obj, s7_pointer lst) {return(member(sc, obj, lst));}

/* -------------------------------- list -------------------------------- */

/* if the GC sees a free cell here, protect it in the caller, not here, but sometimes the GC is called here! */

const char *ordinal[11] = {"zeroth", "first", "second", "third", "fourth", "fifth", "sixth", "seventh", "eighth", "ninth", "tenth"};
const s7_int ordinal_length[11] = {6, 5, 6, 5, 6, 5, 5, 7, 6, 5, 5};

/* -------------------------------- vectors -------------------------------- */
bool s7_is_vector(s7_pointer p)         {return(is_any_vector(p));}
bool s7_is_float_vector(s7_pointer p)   {return(is_float_vector(p));}
bool s7_is_complex_vector(s7_pointer p) {return(is_complex_vector(p));}
bool s7_is_int_vector(s7_pointer p)     {return(is_int_vector(p));}
bool s7_is_byte_vector(s7_pointer p)    {return(is_byte_vector(p));}

bool is_byte_vector_b_p(s7_pointer b) {return(is_byte_vector(b));}

s7_int s7_vector_length(s7_pointer vec) {return(vector_length(vec));}

s7_pointer t_vector_getter(s7_scheme *sc, s7_pointer vec, s7_int loc)       {return(vector_element(vec, loc));}
s7_pointer int_vector_getter(s7_scheme *sc, s7_pointer vec, s7_int loc)     {return(make_integer(sc, int_vector(vec, loc)));}
s7_pointer float_vector_getter(s7_scheme *sc, s7_pointer vec, s7_int loc)   {return(make_real(sc, float_vector(vec, loc)));}
s7_pointer complex_vector_getter(s7_scheme *sc, s7_pointer vec, s7_int loc) {return(c_complex_to_s7(sc, complex_vector(vec, loc)));}
s7_pointer byte_vector_getter(s7_scheme *sc, s7_pointer vec, s7_int loc)    {return(small_int(byte_vector(vec, loc)));}

#define mallocate_vector(Sc, Len) ((Len) > 0) ? inline_mallocate(Sc, Len) : mallocate_empty_block(Sc)

#define FILLED true
#define NOT_FILLED false

s7_pointer s7_make_int_vector(s7_scheme *sc, s7_int len, s7_int dims, s7_int *dim_info)     {return(make_any_vector(sc, T_INT_VECTOR, len, dims, dim_info));}
s7_pointer s7_make_byte_vector(s7_scheme *sc, s7_int len, s7_int dims, s7_int *dim_info)    {return(make_any_vector(sc, T_BYTE_VECTOR, len, dims, dim_info));}
s7_pointer s7_make_float_vector(s7_scheme *sc, s7_int len, s7_int dims, s7_int *dim_info)   {return(make_any_vector(sc, T_FLOAT_VECTOR, len, dims, dim_info));}
s7_pointer s7_make_complex_vector(s7_scheme *sc, s7_int len, s7_int dims, s7_int *dim_info) {return(make_any_vector(sc, T_COMPLEX_VECTOR, len, dims, dim_info));}
s7_pointer s7_make_normal_vector(s7_scheme *sc, s7_int len, s7_int dims, s7_int *dim_info)  {return(make_any_vector(sc, T_VECTOR, len, dims, dim_info));}

/* -------------------------------- vector-fill! -------------------------------- */

#if !WITH_PURE_S7
/* -------------------------------- vector-fill! -------------------------------- */
#define H_vector_fill "(vector-fill! v val start end) sets all elements of the vector v between start and end to val"
#define Q_vector_fill s7_make_circular_signature(sc, 3, 4, sc->T, sc->is_vector_symbol, sc->T, sc->is_integer_symbol)

/* -------------------------------- vector-append -------------------------------- */
#define H_vector_append "(vector-append . vectors) returns a new (1-dimensional) vector containing the elements of its vector arguments."
#define Q_vector_append sc->pcl_v
#endif


/* -------------------------------- vector-ref|set! -------------------------------- */

s7_pointer *s7_vector_elements(s7_pointer vec) {return(vector_elements(vec));}

/* these are for s7.h */
s7_int *s7_int_vector_elements(s7_pointer vec) {return(int_vector_ints(vec));}
s7_int s7_int_vector_ref(s7_pointer vec, s7_int index) {return(int_vector(vec, index));}
s7_int s7_int_vector_set(s7_pointer vec, s7_int index, s7_int value) {int_vector(vec, index) = value; return(value);}

uint8_t *s7_byte_vector_elements(s7_pointer vec) {return(byte_vector_bytes(vec));}
uint8_t s7_byte_vector_ref(s7_pointer vec, s7_int index) {return(byte_vector(vec, index));}
uint8_t s7_byte_vector_set(s7_pointer vec, s7_int index, uint8_t value) {byte_vector(vec, index) = value; return(value);}

s7_double *s7_float_vector_elements(s7_pointer vec) {return(float_vector_floats(vec));}
s7_double s7_float_vector_ref(s7_pointer vec, s7_int index) {return(float_vector(vec, index));}
s7_double s7_float_vector_set(s7_pointer vec, s7_int index, s7_double value) {float_vector(vec, index) = value; return(value);}

s7_complex *s7_complex_vector_elements(s7_pointer vec) {return(complex_vector_complexes(vec));}
s7_complex s7_complex_vector_ref(s7_pointer vec, s7_int index) {return(complex_vector(vec, index));}
s7_complex s7_complex_vector_set(s7_pointer vec, s7_int index, s7_complex value) {complex_vector(vec, index) = value; return(value);}

/* -------------------------------- vector->list -------------------------------- */

#if !WITH_PURE_S7
#define H_vector_to_list "(vector->list v (start 0) end) returns the elements of the vector v as a list; (map values v)"
#define Q_vector_to_list s7_make_signature(sc, 4, sc->is_proper_list_symbol, sc->is_vector_symbol, sc->is_integer_symbol, sc->is_integer_symbol)
#endif


/* -------------------------------- vector -------------------------------- */
/* g_vector, g_vector_2, g_vector_3 are now defined in s7_liii_vector.c */

/* -------------------------------- float-vector -------------------------------- */

/* p_dd case doesn't get any hits */


/* -------------------------------- int-vector -------------------------------- */

/* p_ii case doesn't get any hits */


/* -------------------------------- byte-vector -------------------------------- */

/* -------------------------------- complex-vector -------------------------------- */

#if !WITH_PURE_S7
/* -------------------------------- list->vector -------------------------------- */

/* -------------------------------- vector-length -------------------------------- */
/* g_vector_length, vector_length_i_7p, vector_length_p_p are now defined in s7_liii_vector.c */
#endif


/* -------------------------------- subvector subvector? subvector-vector subvector-position -------------------------------- */

/* -------------------------------- vector-ref -------------------------------- */

/* -------- s7i_ bridges for vector p_p migration to s7_liii_vector.c -------- */


/* -------------------------------- vector-set! -------------------------------- */


/* -------------------------------- make-vector -------------------------------- */

/* -------------------------------- make-float-vector -------------------------------- */


/* -------------------------------- make-complex-vector -------------------------------- */

/* -------------------------------- make-int-vector -------------------------------- */


/* -------------------------------- make-byte-vector -------------------------------- */


/* -------------------------------- vector? -------------------------------- */

/* -------------------------------- vector-rank -------------------------------- */

/* -------------------------------- vector-dimension -------------------------------- */

/* -------------------------------- vector-dimensions -------------------------------- */

/* -------------------------------- vector-typer -------------------------------- */

s7_pointer s7i_set_vector_typer_1(s7_scheme *sc, s7_pointer args)
{
  s7_pointer vec = car(args), typer = cadr(args);

  if (!is_any_vector(vec))
    type_error_nr(sc, wrap_string(sc, "set! vector-typer", 17), 1, vec, sc->type_names[T_VECTOR]);
  if (is_immutable_vector(vec))
    immutable_object_error_nr(sc, set_elist_2(sc, wrap_string(sc, "~S is immutable so its vector-typer can't be set!", 49), vec));
  if (!is_t_vector(vec))
    {
      if (((is_int_vector(vec)) && (typer != global_value(sc->is_integer_symbol))) ||
	  ((is_float_vector(vec)) && (typer != global_value(sc->is_float_symbol))) ||
	  ((is_complex_vector(vec)) && (typer != global_value(sc->is_number_symbol))) ||
	  ((is_byte_vector(vec)) && (typer != global_value(sc->is_byte_symbol))))
	error_nr(sc, sc->type_error_symbol, set_elist_3(sc, wrap_string(sc, "vector-typer can't set ~S typer to ~S", 37), vec, typer));
      return(typer);
    }
  if (is_boolean(typer))
    {
      if (is_typed_vector(vec))
	{
	  typed_vector_set_typer(vec, sc->F);
	  clear_typed_vector(vec);
	  clear_has_simple_elements(vec); /* 15-Oct-23 */
	}}
  else
    {
      if (is_c_function(typer))
	check_vector_typer_c_function(sc, sc->vector_typer_symbol, typer); /* this is just error checking */
      else
	{
	  s7_pointer typer_name;
	  if (!is_any_closure(typer))
	    type_error_nr(sc, sc->vector_typer_symbol, 2, typer, wrap_string(sc, "a built-in procedure, a closure, #f or #t", 41));
	  typer_name = find_typer(sc, typer);
	  if (!is_symbol(typer_name))
	    error_nr(sc, sc->type_error_symbol, set_elist_2(sc, wrap_string(sc, "can't set! vector-typer to ~A because it has no name", 52), typer));
	}
      set_typed_vector(vec);
      typed_vector_set_typer(vec, typer);
      if ((is_c_function(typer)) &&
	  (c_function_has_simple_elements(typer)))
	set_has_simple_elements(vec);
      else clear_has_simple_elements(vec); /* 15-Oct-23 */
      }
  return(typer);
}


/* -------------------------------- multivector -------------------------------- */
#define MULTIVECTOR_TOO_MANY_ELEMENTS -1
#define MULTIVECTOR_NOT_ENOUGH_ELEMENTS -2















/* -------------------------------- complex-vector-ref -------------------------------- */
s7_pointer s7i_univect_ref_complex(s7_scheme *sc, s7_pointer args)
{
  return(univect_ref(sc, args, sc->complex_vector_ref_symbol, T_COMPLEX_VECTOR));
}

s7_pointer complex_vector_ref_p_pp(s7_scheme *sc, s7_pointer vec, s7_pointer index)
{
  if (!is_complex_vector(vec))
    return(vector_method_or_bust_pp(sc, vec, sc->complex_vector_ref_symbol, vec, index, sc->type_names[T_COMPLEX_VECTOR], 1));
  if (vector_rank(vec) != 1)
    return(univect_ref(sc, set_plist_2(sc, vec, index), sc->complex_vector_ref_symbol, T_COMPLEX_VECTOR));
  if (!s7_is_integer(index))
    return(vector_method_or_bust_pp(sc, index, sc->complex_vector_ref_symbol, vec, index, sc->type_names[T_INTEGER], 2));
  {
    s7_int ind = s7_integer_clamped_if_gmp(sc, index);
    if ((ind < 0) || (ind >= vector_length(vec)))
      out_of_range_error_nr(sc, sc->complex_vector_ref_symbol, int_two, index, (ind < 0) ? it_is_negative_string : it_is_too_large_string);
    return(c_complex_to_s7(sc, complex_vector(vec, ind)));
  }
}

s7_pointer s7i_complex_vector_ref_p_pp(s7_scheme *sc, s7_pointer vec, s7_pointer index) {return(complex_vector_ref_p_pp(sc, vec, index));}

s7_pointer complex_vector_ref_p_pi(s7_scheme *sc, s7_pointer vec, s7_int index)
{
  if ((!is_complex_vector(vec)) || (vector_rank(vec) > 1) || (index < 0) || (index >= vector_length(vec)))
    return(g_complex_vector_ref(sc, set_plist_2(sc, vec, make_integer(sc, index))));
  return(c_complex_to_s7(sc, complex_vector(vec, index)));
}

s7_pointer complex_vector_ref_p_pi_wrapped(s7_scheme *sc, s7_pointer vec, s7_int index)
{
  s7_complex z;
  if ((!is_complex_vector(vec)) || (vector_rank(vec) > 1) || (index < 0) || (index >= vector_length(vec)))
    return(g_complex_vector_ref(sc, set_plist_2(sc, vec, make_integer(sc, index))));
  z = complex_vector(vec, index);
  return(wrap_complex(sc, creal(z), cimag(z)));
}

s7_pointer complex_vector_ref_p_pi_direct(s7_scheme *sc, s7_pointer vec, s7_int index) {return(c_complex_to_s7(sc, complex_vector(vec, index)));}

s7_pointer complex_vector_ref_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr)
{
  return((args == 2) ? sc->cv_ref_2 : func);
}


/* -------------------------------- complex-vector-set! -------------------------------- */
s7_pointer s7i_univect_set_complex(s7_scheme *sc, s7_pointer args)
{
  return(univect_set(sc, args, sc->complex_vector_set_symbol, T_COMPLEX_VECTOR));
}

s7_pointer complex_vector_set_p_pip(s7_scheme *sc, s7_pointer vec, s7_int index, s7_pointer value)
{
  if ((!is_complex_vector(vec)) || (!is_number(value)) || (vector_rank(vec) > 1) || (index < 0) || (index >= vector_length(vec)))
    return(univect_set(sc, set_plist_3(sc, vec, make_integer(sc, index), value), sc->complex_vector_set_symbol, T_COMPLEX_VECTOR));
  complex_vector(vec, index) = s7_to_c_complex(value);
  return(value);
}

s7_pointer complex_vector_set_p_pip_unchecked(s7_scheme *sc, s7_pointer vec, s7_int index, s7_pointer value)
{
  if ((index >= 0) && (index < vector_length(vec)))
    complex_vector(vec, index) = s7_to_c_complex(value);
  else out_of_range_error_nr(sc, sc->complex_vector_set_symbol, int_two, wrap_integer(sc, index), (index < 0) ? it_is_negative_string : it_is_too_large_string);
  return(value);
}

s7_pointer complex_vector_set_p_pip_direct(s7_scheme *sc, s7_pointer vec, s7_int index, s7_pointer value)
{
  complex_vector(vec, index) = s7_to_c_complex(value);
  return(value);
}

s7_pointer complex_vector_set_p_ppp(s7_scheme *sc, s7_pointer vec, s7_pointer index, s7_pointer value)
{
  if (!is_complex_vector(vec))
    return(vector_method_or_bust_ppp(sc, vec, sc->complex_vector_set_symbol, vec, index, value, sc->type_names[T_COMPLEX_VECTOR], 1));
  if (vector_rank(vec) != 1)
    return(univect_set(sc, set_plist_3(sc, vec, index, value), sc->complex_vector_set_symbol, T_COMPLEX_VECTOR));
  if (is_immutable_vector(vec))
    immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->complex_vector_set_symbol, vec));
  if (!s7_is_integer(index))
    return(vector_method_or_bust_ppp(sc, index, sc->complex_vector_set_symbol, vec, index, value, sc->type_names[T_INTEGER], 2));
  if (!s7_is_number(value))
    return(vector_method_or_bust_ppp(sc, value, sc->complex_vector_set_symbol, vec, index, value, sc->type_names[T_COMPLEX], 3));
  {
    s7_int i = integer(index);
    if ((i < 0) || (i >= vector_length(vec)))
      out_of_range_error_nr(sc, sc->complex_vector_set_symbol, int_two, index, (i < 0) ? it_is_negative_string : it_is_too_large_string);
    complex_vector(vec, i) = s7_to_c_complex(value);
  }
  return(value);
}

s7_pointer s7i_complex_vector_set_p_ppp(s7_scheme *sc, s7_pointer vec, s7_pointer index, s7_pointer value) {return(complex_vector_set_p_ppp(sc, vec, index, value));}

/* static s7_pointer g_cv_set_3_nr(s7_scheme *sc, s7_pointer args) {return(complex_vector_set_p_ppp_nr(sc, car(args), cadr(args), caddr(args)));} */

s7_pointer complex_vector_set_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr)
{
  return((args == 3) ? sc->cv_set_3 : func);
}


/* -------------------------------- float-vector-ref -------------------------------- */


/* -------------------------------- float-vector-set! -------------------------------- */

/* -------------------------------- int-vector-ref -------------------------------- */


/* -------------------------------- int-vector-set! -------------------------------- */


/* -------------------------------- byte-vector-ref -------------------------------- */


/* -------------------------------- byte-vector-set -------------------------------- */


/* -------------------------------------------------------------------------------- */

/* -------------------------------- functions -------------------------------- */


/* -------------------------------- procedure? -------------------------------- */

#if !DISABLE_DEPRECATED
#endif


/* -------------------------------- procedure-arglist -------------------------------- */


/* -------------------------------- procedure-source -------------------------------- */


/* -------------------------------- *current-function* -------------------------------- */


/* -------------------------------- funclet -------------------------------- */
 /* c_function_let(func)?? */

/* -------------------------------- s7_define_function and friends --------------------------------
 *
 * all c_func* are semipermanent, but they might be local: (let () (load "libm.scm" (curlet)) ...)
 */


static s7_pointer define_bool_function(s7_scheme *sc, const char *name, s7_function fnc,
				       s7_int optional_args, const char *doc, s7_pointer signature, int32_t sym_to_type,
				       void (*marker)(s7_pointer p, s7_int top),
				       bool simple, s7_function bool_setter)
{
  const s7_pointer func = s7_make_typed_function(sc, name, fnc, 1, optional_args, false, doc, signature); /* includes "safe" bit */
  const s7_pointer sym = T_Sym(c_function_symbol(func));
  s7_define(sc, sc->rootlet, sym, func);
  if (sym_to_type != T_FREE) symbol_set_type(sym, sym_to_type);
  c_function_set_marker(func, marker);
  if (simple) c_function_set_has_simple_elements(func);
  {
    s7_pointer bfunc = s7_make_safe_function(sc, name, bool_setter, 2, 0, false, NULL);
    c_function_set_bool_setter(func, bfunc);
    c_function_set_has_bool_setter(func);
    c_function_set_setter(bfunc, func);
    set_is_bool_function(bfunc);
  }
  return(sym);
}











/* -------------------------------- macro? -------------------------------- */

bool closure_is_aritable(s7_scheme *sc, s7_pointer x, s7_pointer x_args, int32_t args);



/* -------------------------------- documentation -------------------------------- */




/* -------------------------------- help -------------------------------- */

/* -------------------------------- signature -------------------------------- */








/* -------------------------------- c-object? -------------------------------- */

no_return void apply_error_nr(s7_scheme *sc, s7_pointer obj, s7_pointer args)
{
  error_nr(sc, sc->syntax_error_symbol,
	   set_elist_4(sc, wrap_string(sc, "attempt to apply ~A ~$ in ~S?", 29),
		       (is_null(obj)) ? wrap_string(sc, "nil", 3) : ((is_symbol_and_keyword(obj)) ? wrap_string(sc, "a keyword", 9) : type_name_string(sc, obj)),
		       obj,
		       set_ulist_1(sc, obj, args))); /* was current_code(sc) which is unreliable */
}

s7_pointer g_c_object_set_let(s7_scheme *sc, s7_pointer args);
s7_pointer g_c_object_set(s7_scheme *sc, s7_pointer args);
s7_pointer fx_implicit_c_object_ref_a(s7_scheme *sc, s7_pointer args);
void fallback_free(void *value);
void fallback_mark(void *value);
s7_pointer fallback_ref(s7_scheme *sc, s7_pointer args);
s7_pointer fallback_set(s7_scheme *sc, s7_pointer args);
s7_pointer fallback_length(s7_scheme *sc, s7_pointer obj);
void apply_c_object(s7_scheme *sc);
bool op_implicit_c_object_ref_a(s7_scheme *sc);


/* We could add implicit c-pointer ref/set referring to its let, but that seems confusing -- c-object-ref|set! would be different */


/* -------- dilambda -------- */

s7_pointer s7_dilambda_with_environment(s7_scheme *sc, s7_pointer let,
					const char *name,
					s7_pointer (*getter)(s7_scheme *sc, s7_pointer args), s7_int get_req_args, s7_int get_opt_args,
					s7_pointer (*setter)(s7_scheme *sc, s7_pointer args), s7_int set_req_args, s7_int set_opt_args,
					const char *documentation)
{
  s7_pointer get_func, set_func;
  char *internal_set_name;
  s7_int len, name_len;
  if (!name) return(sc->F);
  name_len = safe_strlen(name);
  len = 16 + name_len;
  internal_set_name = (char *)permalloc(sc, len);
  internal_set_name[0] = '\0';
  catstrs_direct(internal_set_name, "#<set-", name, ">", (const char *)NULL); /* was using #\[, 4-June-25 */
  get_func = s7_make_safe_function(sc, name, getter, get_req_args, get_opt_args, false, documentation);
  s7_define(sc, T_Let(let), make_symbol(sc, name, name_len), get_func);
  set_func = s7_make_safe_function(sc, internal_set_name, setter, set_req_args, set_opt_args, false, documentation);
  c_function_set_setter(get_func, set_func);
  return(get_func);
}

s7_pointer s7_dilambda(s7_scheme *sc,
		       const char *name,
		       s7_pointer (*getter)(s7_scheme *sc, s7_pointer args), s7_int get_req_args, s7_int get_opt_args,
		       s7_pointer (*setter)(s7_scheme *sc, s7_pointer args), s7_int set_req_args, s7_int set_opt_args,
		       const char *documentation)
{
  return(s7_dilambda_with_environment(sc, sc->rootlet, name, getter, get_req_args, get_opt_args, setter, set_req_args, set_opt_args, documentation));
}

s7_pointer s7_typed_dilambda(s7_scheme *sc,
			     const char *name,
			     s7_pointer (*getter)(s7_scheme *sc, s7_pointer args), s7_int get_req_args, s7_int get_opt_args,
			     s7_pointer (*setter)(s7_scheme *sc, s7_pointer args), s7_int set_req_args, s7_int set_opt_args,
			     const char *documentation,
			     s7_pointer get_sig, s7_pointer set_sig)
{
  s7_pointer get_func = s7_dilambda(sc, name, getter, get_req_args, get_opt_args, setter, set_req_args, set_opt_args, documentation);
  s7_pointer set_func = c_function_setter(get_func);
  if (get_sig) c_function_set_signature(get_func, get_sig);
  if (set_sig) c_function_set_signature(set_func, set_sig);
  return(get_func);
}


/* -------------------------------- dilambda? -------------------------------- */

/* -------------------------------- dilambda -------------------------------- */


/* -------------------------------- arity -------------------------------- */









/* -------------------------------- aritable? -------------------------------- */








/* -------------------------------- sequence? -------------------------------- */

bool is_sequence_b(s7_pointer seq) {return(is_simple_sequence(seq));}


/* -------------------------------- setter ------------------------------------------------ */
s7_pointer b_simple_setter(s7_scheme *sc, int32_t typer, s7_pointer args) /* see bool_defun -> define_bool_function */
{
  if (type(cadr(args)) != typer)
    error_nr(sc, sc->wrong_type_arg_symbol,
	     set_elist_5(sc, wrap_string(sc, "set! ~S, ~S is ~A but should be ~A", 34),
			 car(args), cadr(args), sc->type_names[type(cadr(args))], sc->type_names[typer]));
  return(cadr(args));
}

/* these are for the simplified setter designation: (let ((x 1)) (set! (setter 'x) integer?) (set! x 3.14)) -> error */

static s7_pointer b_is_boolean_setter(s7_scheme *sc, s7_pointer args)      {return(b_simple_setter(sc, T_BOOLEAN, args));}
static s7_pointer b_is_byte_vector_setter(s7_scheme *sc, s7_pointer args)  {return(b_simple_setter(sc, T_BYTE_VECTOR, args));}
static s7_pointer b_is_c_object_setter(s7_scheme *sc, s7_pointer args)     {return(b_simple_setter(sc, T_C_OBJECT, args));}
static s7_pointer b_is_c_pointer_setter(s7_scheme *sc, s7_pointer args)    {return(b_simple_setter(sc, T_C_POINTER, args));}
static s7_pointer b_is_char_setter(s7_scheme *sc, s7_pointer args)         {return(b_simple_setter(sc, T_CHARACTER, args));}
static s7_pointer b_is_eof_object_setter(s7_scheme *sc, s7_pointer args)   {return(b_simple_setter(sc, T_EOF, args));}
static s7_pointer b_is_float_vector_setter(s7_scheme *sc, s7_pointer args) {return(b_simple_setter(sc, T_FLOAT_VECTOR, args));}
static s7_pointer b_is_complex_vector_setter(s7_scheme *sc, s7_pointer args) {return(b_simple_setter(sc, T_COMPLEX_VECTOR, args));}
static s7_pointer b_is_goto_setter(s7_scheme *sc, s7_pointer args)         {return(b_simple_setter(sc, T_GOTO, args));}
static s7_pointer b_is_hash_table_setter(s7_scheme *sc, s7_pointer args)   {return(b_simple_setter(sc, T_HASH_TABLE, args));}
static s7_pointer b_is_input_port_setter(s7_scheme *sc, s7_pointer args)   {return(b_simple_setter(sc, T_INPUT_PORT, args));}
static s7_pointer b_is_int_vector_setter(s7_scheme *sc, s7_pointer args)   {return(b_simple_setter(sc, T_INT_VECTOR, args));}
static s7_pointer b_is_iterator_setter(s7_scheme *sc, s7_pointer args)     {return(b_simple_setter(sc, T_ITERATOR, args));}
static s7_pointer b_is_let_setter(s7_scheme *sc, s7_pointer args)          {return(b_simple_setter(sc, T_LET, args));}
static s7_pointer b_is_null_setter(s7_scheme *sc, s7_pointer args)         {return(b_simple_setter(sc, T_NIL, args));}
static s7_pointer b_is_output_port_setter(s7_scheme *sc, s7_pointer args)  {return(b_simple_setter(sc, T_OUTPUT_PORT, args));}
static s7_pointer b_is_pair_setter(s7_scheme *sc, s7_pointer args)         {return(b_simple_setter(sc, T_PAIR, args));}
static s7_pointer b_is_random_state_setter(s7_scheme *sc, s7_pointer args) {return(b_simple_setter(sc, T_RANDOM_STATE, args));}
static s7_pointer b_is_string_setter(s7_scheme *sc, s7_pointer args)       {return(b_simple_setter(sc, T_STRING, args));}
static s7_pointer b_is_symbol_setter(s7_scheme *sc, s7_pointer args)       {return(b_simple_setter(sc, T_SYMBOL, args));}
static s7_pointer b_is_syntax_setter(s7_scheme *sc, s7_pointer args)       {return(b_simple_setter(sc, T_SYNTAX, args));}
static s7_pointer b_is_undefined_setter(s7_scheme *sc, s7_pointer args)    {return(b_simple_setter(sc, T_UNDEFINED, args));}
static s7_pointer b_is_unspecified_setter(s7_scheme *sc, s7_pointer args)  {return(b_simple_setter(sc, T_UNSPECIFIED, args));}

#define b_setter(sc, typer, args, str, len)	\
  do {						\
    if (!typer(cadr(args)))			\
      error_nr(sc, sc->wrong_type_arg_symbol,			\
	       set_elist_5(sc, wrap_string(sc, "set! ~S, ~S is ~A but should be ~A", 34), \
			   car(args), cadr(args), sc->type_names[type(cadr(args))], wrap_string(sc, str, len))); \
    return(cadr(args));							\
  } while (0)

static s7_pointer b_is_byte_setter(s7_scheme *sc, s7_pointer args)        {b_setter(sc, is_byte, args, "an unsigned byte", 16);}
static s7_pointer b_is_complex_setter(s7_scheme *sc, s7_pointer args)     {b_setter(sc, s7_is_complex, args, "a number", 8);}
static s7_pointer b_is_dilambda_setter(s7_scheme *sc, s7_pointer args)    {b_setter(sc, s7_is_dilambda, args, "a dilambda", 10);}
s7_pointer b_is_float_setter(s7_scheme *sc, s7_pointer args)       {b_setter(sc, is_t_real, args, "a float", 7);}
static s7_pointer b_is_gensym_setter(s7_scheme *sc, s7_pointer args)      {b_setter(sc, is_gensym, args, "a gensym", 8);}
s7_pointer b_is_integer_setter(s7_scheme *sc, s7_pointer args)     {b_setter(sc, s7_is_integer, args, "an integer", 10);}
static s7_pointer b_is_keyword_setter(s7_scheme *sc, s7_pointer args)     {b_setter(sc, is_symbol_and_keyword, args, "a keyword", 9);}
static s7_pointer b_is_list_setter(s7_scheme *sc, s7_pointer args)        {b_setter(sc, is_list, args, "a list", 6);}
static s7_pointer b_is_macro_setter(s7_scheme *sc, s7_pointer args)       {b_setter(sc, is_any_macro, args, "a macro", 7);}
static s7_pointer b_is_number_setter(s7_scheme *sc, s7_pointer args)      {b_setter(sc, s7_is_complex, args, "a number", 8);}
static s7_pointer b_is_openlet_setter(s7_scheme *sc, s7_pointer args)     {b_setter(sc, has_methods, args, "an open let", 11);}
static s7_pointer b_is_procedure_setter(s7_scheme *sc, s7_pointer args)   {b_setter(sc, is_any_procedure, args, "a procedure", 11);}
static s7_pointer b_is_rational_setter(s7_scheme *sc, s7_pointer args)    {b_setter(sc, is_rational, args, "a rational", 10);}
static s7_pointer b_is_real_setter(s7_scheme *sc, s7_pointer args)        {b_setter(sc, is_real, args, "a real", 6);}
static s7_pointer b_is_sequence_setter(s7_scheme *sc, s7_pointer args)    {b_setter(sc, is_sequence, args, "a sequence", 10);}
static s7_pointer b_is_subvector_setter(s7_scheme *sc, s7_pointer args)   {b_setter(sc, is_subvector, args, "a subvector", 11);}
static s7_pointer b_is_vector_setter(s7_scheme *sc, s7_pointer args)      {b_setter(sc, is_any_vector, args, "a vector", 8);}
static s7_pointer b_is_weak_hash_table_setter(s7_scheme *sc, s7_pointer args) {b_setter(sc, is_weak_hash_table, args, "a weak hash-table", 17);}

static s7_pointer b_is_proper_list_setter(s7_scheme *sc, s7_pointer args)
{
  if (!s7_is_proper_list(sc, car(args)))
    error_nr(sc, sc->wrong_type_arg_symbol,
	     set_elist_5(sc, wrap_string(sc, "set! ~S, ~S is ~A but should be ~A", 34),
			 car(args), cadr(args), sc->type_names[type(cadr(args))], wrap_string(sc, "a proper list", 13)));
  return(cadr(args));
}

static s7_pointer lambda_setter(s7_scheme *sc, s7_pointer clo)
{
  if (is_any_procedure(closure_setter_or_map_list(clo)))        /* setter already known */
    return(closure_setter(clo));
  if (is_pair(closure_setter_or_map_list(clo)))  /* it's a map_list masquerading as a setter */
    return(sc->F);
  if (!closure_no_setter(clo))
    {
      const s7_pointer setter = funclet_entry(sc, clo, sc->local_setter_symbol); /* look for +setter+, save value as closure_setter(clo) */
      if (setter)
	{
	  if (setter == sc->F)
	    {
	      closure_set_no_setter(clo);
	      return(sc->F);
	    }
	  if (!is_any_procedure(setter))
	    sole_arg_wrong_type_error_nr(sc, sc->setter_symbol, clo, wrap_string(sc, "a procedure or a reasonable facsimile thereof", 45));
	  closure_set_setter(clo, setter);
	  return(setter);
	}
      /* we used to search for setter here, but that can find the built-in setter causing an infinite loop (maybe check for that??) */
      closure_set_no_setter(clo);
    }
  return(sc->F);
}

static s7_pointer symbol_setter(s7_scheme *sc, s7_pointer sym, s7_pointer let)
{
  s7_pointer slot;
  if (is_keyword(sym)) return(sc->F);
  if (let == sc->rootlet)
    slot = global_slot(sym);
  else
    {
      s7_pointer old_let = sc->curlet;
      set_curlet(sc, let);
      slot = s7_slot(sc, sym);
      set_curlet(sc, old_let);
    }
  if ((!is_slot(slot)) || (!slot_has_setter(slot))) return(sc->F);
  {
    s7_pointer setter = slot_setter(slot);
    if ((is_any_procedure(setter)) && (is_bool_function(setter))) return(c_function_setter(setter));
    return(setter);
  }
}

s7_pointer setter_p_pp(s7_scheme *sc, s7_pointer obj, s7_pointer let)
{
  if (!is_let(let))
    {
      s7_pointer new_let = find_let(sc, let);
      if ((!is_let(new_let)) || (new_let == sc->rootlet))
	find_let_error_nr(sc, sc->setter_symbol, let, new_let, 2, set_mlist_2(sc, obj, let));
      let = new_let;
    }
  switch (type(obj))
    {
    case T_MACRO:   case T_MACRO_STAR:
    case T_BACRO:   case T_BACRO_STAR:
    case T_CLOSURE: case T_CLOSURE_STAR:
      return(lambda_setter(sc, obj));

    case T_C_FUNCTION: case T_C_FUNCTION_STAR: case T_C_RST_NO_REQ_FUNCTION:
      return(c_function_setter(obj));

    case T_C_MACRO:
      return(c_macro_setter(obj));

    case T_C_OBJECT:
      if_c_object_method_exists_return_value(sc, obj, sc->setter_symbol, set_plist_2(sc, obj, let));
      return((c_object_set(sc, obj) == fallback_set) ? sc->F : sc->c_object_set_function); /* for example ((setter obj) obj 0 1.0) if s7test block */
      /* this could wrap the setter as an s7_function giving p's class-name etc */

    case T_LET:
      if_let_method_exists_return_value(sc, obj, sc->setter_symbol, set_plist_2(sc, obj, let));
      return(global_value(sc->let_set_symbol));

    case T_ITERATOR:                           /* (set! (iter) val) doesn't fit the other setters */
      return((is_any_closure(iterator_sequence(obj))) ? closure_setter(iterator_sequence(obj)) : sc->F);

    case T_PAIR:         return(global_value(sc->list_set_symbol)); /* or maybe initial-value? */
    case T_HASH_TABLE:   return(global_value(sc->hash_table_set_symbol));
    case T_STRING:       return(global_value(sc->string_set_symbol));
    case T_BYTE_VECTOR:  return(global_value(sc->byte_vector_set_symbol));
    case T_VECTOR:       return(global_value(sc->vector_set_symbol));
    case T_INT_VECTOR:   return(global_value(sc->int_vector_set_symbol));
    case T_FLOAT_VECTOR: return(global_value(sc->float_vector_set_symbol));
    case T_COMPLEX_VECTOR: return(global_value(sc->complex_vector_set_symbol));
    case T_SLOT:         return((slot_has_setter(obj)) ? slot_setter(obj) : sc->F);
    case T_SYMBOL:       return(symbol_setter(sc, obj, let)); /* (setter symbol let) */
    }
  /* wrong_type_error_nr(sc, sc->setter_symbol, 1, obj, wrap_string(sc, "something that might have a setter", 34)); */ /* this seems unfriendly */
  return(sc->F);
}

static s7_pointer g_setter(s7_scheme *sc, s7_pointer args)
{
  return(setter_p_pp(sc, car(args), (is_pair(cdr(args))) ? cadr(args) : sc->curlet));
}

s7_pointer s7_setter(s7_scheme *sc, s7_pointer obj) {return(setter_p_pp(sc, obj, sc->curlet));}

s7_pointer g_restore_setter(s7_scheme *sc, s7_pointer args) {closure_set_setter(caar(args), cadar(args)); return(cadar(args));}
/* see dynamic_unwind below -- it passes us list_2(sc, stack_args, sc->value) so we ignore cadr(args) */


/* -------------------------------- set-setter -------------------------------- */
static void protect_setter(s7_scheme *sc, s7_pointer sym, s7_pointer setter)
{
  if (sc->protected_setters_size == sc->protected_setters_loc)
    {
      const s7_int size = sc->protected_setters_size;
      const s7_int new_size = 2 * size;
      block_t *old_b = vector_block(sc->protected_setters);    /* old_b is liberated by reallocate below */
      block_t *new_b = reallocate(sc, old_b, new_size * sizeof(s7_pointer));
      block_info(new_b) = NULL;
      vector_block(sc->protected_setters) = new_b;
      vector_elements(sc->protected_setters) = (s7_pointer *)block_data(new_b);
      vector_length(sc->protected_setters) = new_size;

      old_b = vector_block(sc->protected_setter_symbols);      /* old_b is liberated by reallocate below */
      new_b = reallocate(sc, old_b, new_size * sizeof(s7_pointer));
      vector_block(sc->protected_setter_symbols) = new_b;
      vector_elements(sc->protected_setter_symbols) = (s7_pointer *)block_data(new_b);
      vector_length(sc->protected_setter_symbols) = new_size;

      for (s7_int i = size; i < new_size; i++)
	{
	  vector_element(sc->protected_setters, i) = sc->unused;
	  vector_element(sc->protected_setter_symbols, i) = sc->unused;
	}
      sc->protected_setters_size = new_size;
    }
  {
    s7_int loc = sc->protected_setters_loc++;
    vector_element(sc->protected_setters, loc) = setter; /* has_closure => T_Prc[Clo?](setter) checked earlier */
    vector_element(sc->protected_setter_symbols, loc) = sym;
  }
}

static s7_pointer symbol_set_setter(s7_scheme *sc, s7_pointer sym, s7_pointer args)
{
  s7_pointer func, slot;
  if (is_keyword(sym))
    wrong_type_error_nr(sc, wrap_string(sc, "set! setter", 11), 1, sym, wrap_string(sc, "a normal symbol (a keyword can't be set)", 40));

  if (is_pair(cddr(args)))
    {
      s7_pointer let = cadr(args); /* (let ((x 1)) (set! (setter 'x (curlet)) (lambda (s v e) ...))): args is (x (inlet 'x 1) #<lambda (s v ...)>) */
      func = caddr(args);
      if (let == sc->rootlet)
	slot = global_slot(sym);
      else
	{
	  if (!is_let(let))
	    {
	      s7_pointer new_let = find_let(sc, let);
	      if ((!is_let(new_let)) || (new_let == sc->rootlet))
		find_let_error_nr(sc, wrap_string(sc, "set! setter", 11), let, new_let, 2, args);
	      let = new_let;
	    }
	  slot = lookup_slot_with_let(sc, sym, let);
	}}
  else
    {
      slot = s7_slot(sc, sym); /* (set! (setter 'x) (lambda (s v) ...)): args is: (x #<lambda (s v)>) */
      func = cadr(args);
    }
  if (!is_slot(slot))
    return(sc->F);

  if (func != sc->F)
    {
      if (sym == sc->setter_symbol)
	immutable_object_error_nr(sc, set_elist_2(sc, wrap_string(sc, "can't set (setter 'setter) to ~S", 32), func));
      if (is_syntax_or_qq(slot_value(slot)))         /* (set! (setter 'begin) ...), qq is syntax sez r7rs */
	immutable_object_error_nr(sc, set_elist_3(sc, wrap_string(sc, "can't set (setter '~S) to ~S", 28), sym, func));
      if (!is_any_procedure(func))                   /* this will disallow continuation/goto here */
	wrong_type_error_nr(sc, wrap_string(sc, "set! setter", 11), 3, func, wrap_string(sc, "a function or #f", 16));
      if (func == global_value(sc->values_symbol))
	error_nr(sc, make_symbol(sc, "invalid-setter", 14),
		 set_elist_2(sc, wrap_string(sc, "~S's setter can't be values", 27), sym));
      if ((!is_c_function(func)) || (!c_function_has_bool_setter(func)))
	{
	  if (s7_is_aritable(sc, func, 3))
	    set_has_let_arg(func);
	  else
	    if (!s7_is_aritable(sc, func, 2))
	      error_nr(sc, sc->wrong_type_arg_symbol,
		       set_elist_2(sc, wrap_string(sc, "symbol setter function, ~A, should take 2 or 3 arguments", 56), func));
	}}
  if (slot == global_slot(sym))
    s7_set_setter(sc, sym, func);   /* special GC protection for global vars */
  else slot_set_setter(slot, func); /* func might be #f */
  if (func != sc->F)
    slot_set_has_setter(slot);
  return(func);
}

static s7_pointer g_set_setter(s7_scheme *sc, s7_pointer args)
{
  const s7_pointer obj = car(args), setter = cadr(args);
  if (is_symbol(obj)) /* has to precede cadr(args) checks, (set! (setter 'x let) ...) where setter is caddr(args) */
    return(symbol_set_setter(sc, obj, args));
  if (obj == sc->starlet)
    wrong_type_error_nr(sc, wrap_string(sc, "set! setter", 11), 1, obj, wrap_string(sc, "something other than *s7*", 25));

  if (setter != sc->F)
    {
      if (!is_any_procedure(setter))
	wrong_type_error_nr(sc, wrap_string(sc, "set! setter", 11), 2, setter, wrap_string(sc, "a procedure or #f", 17));
      if (arity_to_int(sc, setter) < 1)          /* we need at least an arg for the set! value */
	error_nr(sc, sc->wrong_type_arg_symbol,
		 set_elist_2(sc, wrap_string(sc, "setter function, ~A, should take at least one argument", 54), setter));
      if (setter == global_value(sc->values_symbol))
	error_nr(sc, make_symbol(sc, "invalid-setter", 14),
		 set_elist_2(sc, wrap_string(sc, "~S's setter can't be values", 27), obj));
    }
  switch (type(obj))
    {
    case T_MACRO:   case T_MACRO_STAR:
    case T_BACRO:   case T_BACRO_STAR:
    case T_CLOSURE: case T_CLOSURE_STAR:
      closure_set_setter(obj, setter);
      if (setter == sc->F)
	closure_set_no_setter(obj);
      break;

    case T_C_FUNCTION: case T_C_FUNCTION_STAR: case T_C_RST_NO_REQ_FUNCTION:
      if (obj == global_value(sc->setter_symbol))      /* (immutable? (setter setter)) is #t, but we aren't checking immutable? here -- maybe we should? */
	immutable_object_error_nr(sc, set_elist_2(sc, wrap_string(sc, "can't set (setter setter) to ~S", 31), setter));
      if (obj == global_value(sc->values_symbol))      /* 6-Oct-23 (set! (setter values) ...) is problematic, see splice_in_values */
	immutable_object_error_nr(sc, set_elist_2(sc, wrap_string(sc, "can't set (setter values) to ~S", 31), setter));
      c_function_set_setter(obj, setter);
      /* below: not any_closure or any_macro because that include c-macros:
       *   twice: (catch #t (lambda () (let () (define (func) (set! (setter map) quasiquote)) (func))) (lambda (t i) 'error)) -> c-macro case!
       */
      if (has_closure_let(setter))
	add_setter(sc, obj, setter);
      break;

    case T_C_MACRO:
      c_macro_set_setter(obj, setter);
      if (has_closure_let(setter))
	add_setter(sc, obj, setter);
      break;

    default:  /* (set! (setter 4) ...) or p==continuation etc */
      wrong_type_error_nr(sc, wrap_string(sc, "set! setter", 11), 1, obj, wrap_string(sc, "a symbol, a procedure, or a macro", 33));
    }
  return(setter);
}

s7_pointer s7_set_setter(s7_scheme *sc, s7_pointer obj, s7_pointer setter)
{
  if (is_symbol(obj))
    {
      if (slot_has_setter(global_slot(obj)))
	for (s7_int index = 0; index < sc->protected_setters_loc; index++)
	  if (vector_element(sc->protected_setter_symbols, index) == obj)
	    {
	      const s7_pointer old_func = vector_element(sc->protected_setters, index);
	      if ((is_any_procedure(old_func)) && /* i.e. not #f! */
		  (is_immutable(old_func)))
		return(setter);
	      vector_element(sc->protected_setters, index) = setter;
	      slot_set_setter(global_slot(obj), setter);
	      if ((setter != sc->F) && (s7_is_aritable(sc, setter, 3)))
		set_has_let_arg(setter);
	      return(setter);
	    }
      if (setter != sc->F)
	{
	  slot_set_has_setter(global_slot(obj));
	  if (!is_c_function(setter)) protect_setter(sc, obj, T_Clo(setter)); /* c_functions don't need GC protection */
	  slot_set_setter(global_slot(obj), setter);
	  if (s7_is_aritable(sc, setter, 3))
	    set_has_let_arg(setter);
	  return(setter);
	}
      slot_set_setter(global_slot(obj), sc->F);
      return(sc->F);
    }
  return(g_set_setter(sc, set_plist_2(sc, obj, setter))); /* if T_Clo(setter), doesn't it need GC protection as above? */
}

/* (let () (define xxx 23) (define (hix) (set! xxx 24)) (hix) (set! (setter 'xxx) (lambda (sym val) (format *stderr* "val: ~A~%" val) val)) (hix))
 *    which does not call the setter presumably because the set! has been optimized to ignore it -- set the setter before use!
 */

s7_pointer call_c_function_setter(s7_scheme *sc, s7_pointer func, s7_pointer symbol, s7_pointer new_value)
{
  if (has_let_arg(func)) /* setter has optional third arg, the let */
    return(c_function_call(func)(sc, with_list_t3(sc, symbol, new_value, sc->curlet)));
  return(c_function_call(func)(sc, with_list_t2(sc, symbol, new_value)));
}

s7_pointer call_setter(s7_scheme *sc, s7_pointer slot, s7_pointer new_value) /* see also op_set1 */
{
  const s7_pointer func = slot_setter(slot);
  if (is_c_function(func))
    return(call_c_function_setter(sc, func, slot_symbol(slot), new_value));
  if (!is_any_procedure(func))
    return(new_value);
  sc->temp9 = (has_let_arg(func)) ? list_3(sc, slot_symbol(slot), new_value, sc->curlet) : list_2(sc, slot_symbol(slot), new_value);
  /* safe lists here are much slower -- the setters are called more often for some reason (see tset.scm) */
  /*  the following s7_call can clobber the temp var (perhaps setter is calling implicit set!?) */
  {
    s7_pointer result = s7_call(sc, func, sc->temp9);
    sc->temp9 = sc->unused;
    return(result);
  }
}

static s7_pointer bind_symbol_with_setter(s7_scheme *sc, opcode_t op, s7_pointer symbol, s7_pointer new_value)
{
  const s7_pointer func = setter_p_pp(sc, symbol, sc->curlet);
  if (is_c_function(func))
    return(call_c_function_setter(sc, func, symbol, new_value));
  if (!is_any_procedure(func))
    return(new_value);
  sc->args = (has_let_arg(func)) ? list_3(sc, symbol, new_value, sc->curlet) : list_2(sc, symbol, new_value);
  push_stack_direct(sc, op);
  sc->code = func;
  return(sc->no_value); /* this means the setter in set! needs to goto APPLY to get the new value */
}


static void add_shared_ref(shared_info_t *ci, s7_pointer x, int32_t ref_x)
{
  /* called only in equality check, not printer */
  if (ci->top == ci->size)
    enlarge_shared_info(ci);
  set_collected(x);
  ci->objs[ci->top] = x;
  ci->refs[ci->top++] = ref_x;
}

bool inline_equal_ref(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci) /* pair_equal:lg/list/io, [read] */
{
  /* here we know x and y are pointers to the same type of structure */
  int32_t ref_y = (is_collected(y)) ? peek_shared_ref_1(ci, y) : 0;
  if (is_collected(x))
    {
      int32_t ref_x = peek_shared_ref_1(ci, x);
      if (ref_y != 0)
	return(ref_x == ref_y);	/* this is a change from the macro version 16-Jan-20 -- only true returns from the caller */
      /* try to harmonize the new guy -- there can be more than one structure equal to the current one */
      if (ref_x != 0)
	add_shared_ref(ci, y, ref_x);
    }
  else
    if (ref_y != 0)
      add_shared_ref(ci, x, ref_y);
    else
      {
	/* assume neither x nor y is in the table, and that they should share a ref value, called only in equality check, not printer */
	if (ci->top >= ci->size2) enlarge_shared_info(ci);
	set_collected(x);
	set_collected(y);
	ci->objs[ci->top] = x;
	ci->refs[ci->top++] = ++ci->ref;
	ci->objs[ci->top] = y;
	ci->refs[ci->top++] = ci->ref;
      }
  return(false);
}

bool equal_ref(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci) {return(inline_equal_ref(sc, x, y, ci));}

#define check_equivalent_method(Sc, X, Y) \
  do {						 \
    if (has_active_methods(sc, X))					\
      {									\
	s7_pointer _Equal_Func_ = find_method_with_let(Sc, X, Sc->is_equivalent_symbol); \
	if (_Equal_Func_ != Sc->undefined)				\
	  return(s7_boolean(Sc, s7_apply_function(Sc, _Equal_Func_, set_plist_2(Sc, X, Y)))); \
      }}								\
    while (0)

static bool hash_table_equal_1(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci, bool equivalent)
{
  hash_entry_t **lists;
  s7_int len;
  shared_info_t *nci = ci;
  hash_check_t hash_func;
  bool (*eqf)(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);

  if (x == y)
    return(true);
  if (!is_hash_table(y))
    {
      if (equivalent)
	check_equivalent_method(sc, y, x);
      return(false);
    }
  if ((ci) && (equal_ref(sc, x, y, ci))) return(true);

  if (hash_table_entries(x) != hash_table_entries(y))
    return(false);
  if (hash_table_entries(x) == 0)
    return(true);
  if ((!equivalent) && ((hash_table_mapper(x) != default_hash_map) || (hash_table_mapper(y) != default_hash_map)))
    {
      if (hash_table_checker(x) != hash_table_checker(y))
	return(false);
      if (hash_table_mapper(x) != hash_table_mapper(y))
	return(false);
    }

  len = (s7_int)hash_table_size(x);
  lists = hash_table_elements(x);
  if (!nci) nci = clear_shared_info(sc->circle_info);
  eqf = (equivalent) ? is_equivalent_1 : is_equal_1;

  hash_func = hash_table_checker(y);
  if ((hash_func != hash_equal) && (hash_func != hash_equivalent))
    {
      for (s7_int i = 0; i < len; i++)
	for (hash_entry_t *entry = lists[i]; entry; entry = hash_entry_next(entry))
	  {
	    hash_entry_t *y_val = hash_func(sc, y, hash_entry_key(entry));
	    if (y_val == sc->unentry)
	      return(false);
	    if (!eqf(sc, hash_entry_value(entry), hash_entry_value(y_val), nci))
	      return(false);
	  }
      /* if we get here, every key/value in x has a corresponding key/value in y, and the number of entries match, so surely the tables are equal??
       * if ci not null or hash-table-checker is equal/eqivalent, can't use hash_func?
       */
      return(true);
    }

  /* we need to protect the current shared_info data (nci) here so the current hash_table_checker won't work --
   *   outside equal?/eqivalent? they can safely assume that they can start a new shared_info process.
   */
  for (s7_int i = 0; i < len; i++)
    for (hash_entry_t *p = lists[i]; p; p = hash_entry_next(p)) /* entry declared below */
      {
	const s7_pointer key = hash_entry_key(p);
	const s7_uint hash = hash_loc(sc, y, key);
	const s7_uint loc = hash % hash_table_mask(y);
	hash_entry_t *entry;

	for (entry = hash_table_element(y, loc); entry; entry = hash_entry_next(entry))
	  if ((hash_entry_raw_hash(entry) == hash) &&
	      (eqf(sc, hash_entry_key(entry), key, nci)))
	    break;
	if (!entry)
	  return(false);
	if (!eqf(sc, hash_entry_value(p), hash_entry_value(entry), nci))
	  return(false);
      }
  return(true);
}

bool hash_table_equal(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)      {return(hash_table_equal_1(sc, x, y, ci, false));}
bool hash_table_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci) {return(hash_table_equal_1(sc, x, y, ci, true));}

static bool slots_match(s7_scheme *sc, s7_pointer x_slot, s7_pointer y_let, shared_info_t *nci)
{
  for (s7_pointer e = y_let; e; e = let_outlet(e))
    for (s7_pointer y_slot = let_slots(e); is_not_slot_end(y_slot); y_slot = next_slot(y_slot))
      if (slot_symbol(x_slot) == slot_symbol(y_slot)) /* we know something will match */
	return(is_equal_1(sc, slot_value(x_slot), slot_value(y_slot), nci));
  return(false);
}

static bool slots_equivalent_match(s7_scheme *sc, s7_pointer x_slot, s7_pointer y_let, shared_info_t *nci)
{
  for (s7_pointer e = y_let; e; e = let_outlet(e))
    for (s7_pointer y_slot = let_slots(e); is_not_slot_end(y_slot); y_slot = next_slot(y_slot))
      if (slot_symbol(x_slot) == slot_symbol(y_slot)) /* we know something will match */
	return(is_equivalent_1(sc, slot_value(x_slot), slot_value(y_slot), nci));
  return(false);
}

static bool let_equal_1(s7_scheme *sc, s7_pointer x_let, s7_pointer y_let, shared_info_t *ci, bool equivalent)
{
  int32_t x_len, y_len;

  if ((!is_let(y_let)) || (x_let == sc->rootlet) || (y_let == sc->rootlet)) /* (equal? (rootlet) (rootlet)) is checked in let_equal below */
    return(false);

  if ((ci) && (equal_ref(sc, x_let, y_let, ci))) return(true);

  clear_small_symbol_set(sc); /* not begin, slots_match below calls equal_1 -> let_equal_1 */
  x_len = 0;
  for (s7_pointer e = x_let; e; e = let_outlet(e))
    for (s7_pointer slot = let_slots(e); is_not_slot_end(slot); slot = next_slot(slot))
      if (!symbol_is_in_small_symbol_set(sc, slot_symbol(slot)))
	{
	  add_symbol_to_small_symbol_set(sc, slot_symbol(slot));
	  x_len++;
	}

  for (s7_pointer e = y_let; e; e = let_outlet(e))
    for (s7_pointer slot = let_slots(e); is_not_slot_end(slot); slot = next_slot(slot))
      if (!symbol_is_in_small_symbol_set(sc, slot_symbol(slot)))     /* symbol in y, not in x */
	return(false);
  y_len = 0;
  for (s7_pointer e = y_let; e; e = let_outlet(e))
    for (s7_pointer slot = let_slots(e); is_not_slot_end(slot); slot = next_slot(slot))
      if (small_symbol_tag(slot_symbol(slot)) != 0)
	{
	  y_len++;
	  set_small_symbol_tag(slot_symbol(slot), 0);
	}
  if (x_len != y_len)                                             /* symbol in x, not in y */
    return(false);
  {
    shared_info_t *nci = ci;
    if (!nci) nci = clear_shared_info(sc->circle_info);
    for (s7_pointer e = x_let; e; e = let_outlet(e))
      for (s7_pointer slot = let_slots(e); is_not_slot_end(slot); slot = next_slot(slot))
	if (small_symbol_tag(slot_symbol(slot)) == 0)                       /* unshadowed */
	  {
	    set_small_symbol_tag(slot_symbol(slot), sc->small_symbol_tag);  /* values don't match */
	    if (((!equivalent) && (!slots_match(sc, slot, y_let, nci))) ||
		((equivalent) && (!slots_equivalent_match(sc, slot, y_let, nci))))
	      return(false);
	  }}
  return(true);
}

bool let_equal(s7_scheme *sc, s7_pointer x_let, s7_pointer y_let, shared_info_t *ci)
{
  /* x_let == y_let if all unshadowed vars match, leaving aside the rootlet, so that for any local variable, we get the same value in either x_let or y_let */
  return((x_let == y_let) || (let_equal_1(sc, x_let, y_let, ci, false)));
}

/* what should these do if there are setters? */
bool let_equivalent(s7_scheme *sc, s7_pointer x_let, s7_pointer y_let, shared_info_t *ci)
{
  if (x_let == y_let) return(true);
  if (!is_global(sc->is_equivalent_symbol))
    {
      check_equivalent_method(sc, x_let, y_let);
      check_equivalent_method(sc, y_let, x_let);
    }
  return(let_equal_1(sc, x_let, y_let, ci, true));
}

bool exact_complex_equal(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)
{
  /* equal?/eqv? on numbers require the same exactness, so an exact complex is never equal? to an inexact one */
  if (is_t_exact_complex(y))
    return(xc_parts_equal(x, y));
  return(false);
}


bool integer_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)
{
  switch (type(y))
    {
    case T_INTEGER:
      return(integer(x) == integer(y));
    case T_RATIO:
      return(floats_are_equivalent(sc, (double)integer(x), (s7_double)fraction(y)));
    case T_REAL:
      return(floats_are_equivalent(sc, (double)integer(x), real(y)));
    case T_COMPLEX:
      return((fabs(imag_part(y)) <= sc->equivalent_float_epsilon) &&
	     (floats_are_equivalent(sc, (double)integer(x), real_part(y))));
    }
  return(false);
}

bool fraction_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)
{
  switch (type(y))
    {
    case T_INTEGER:
      return(floats_are_equivalent(sc, (double)fraction(x), integer(y)));
    case T_RATIO:
      return(floats_are_equivalent(sc, (double)fraction(x), (s7_double)fraction(y)));
    case T_REAL:
      return(floats_are_equivalent(sc, (double)fraction(x), real(y)));
    case T_COMPLEX:
      return((fabs(imag_part(y)) <= sc->equivalent_float_epsilon) &&
	     (floats_are_equivalent(sc, fraction(x), real_part(y))));
    }
  return(false);
}

bool real_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)
{
  switch (type(y))
    {
    case T_INTEGER:
      return(floats_are_equivalent(sc, real(x), integer(y)));
    case T_RATIO:
      return(floats_are_equivalent(sc, real(x), (s7_double)fraction(y)));
    case T_REAL:
      return(floats_are_equivalent(sc, real(x), real(y)));
    case T_COMPLEX:
      return((fabs(imag_part(y)) <= sc->equivalent_float_epsilon) &&
	     (floats_are_equivalent(sc, real(x), real_part(y))));
    }
  return(false);
}

bool complex_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)
{
  switch (type(y))
    {
    case T_INTEGER:
      return((floats_are_equivalent(sc, real_part(x), integer(y))) &&
	     (floats_are_equivalent(sc, imag_part(x), 0.0)));
    case T_RATIO:
      return((floats_are_equivalent(sc, real_part(x), (s7_double)fraction(y))) &&
	     (floats_are_equivalent(sc, imag_part(x), 0.0)));
    case T_REAL:
      return((floats_are_equivalent(sc, real_part(x), real(y))) &&
	     (floats_are_equivalent(sc, imag_part(x), 0.0)));
    case T_COMPLEX:
      return((floats_are_equivalent(sc, real_part(x), real_part(y))) &&
	     (floats_are_equivalent(sc, imag_part(x), imag_part(y))));
    }
  return(false);
}

bool exact_complex_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)
{
  /* equivalent? is epsilon-based, so compare in doubles */
  if (is_t_exact_complex(y)) y = xc_to_inexact(sc, y);
  return(complex_equivalent(sc, xc_to_inexact(sc, x), y, ci));
}



s7_pointer copy_to_same_type(s7_scheme *sc, s7_pointer dest, s7_pointer source, s7_int dest_start, s7_int dest_end, s7_int source_start);
s7_pointer s7i_copy_1(s7_scheme *sc, s7_pointer caller, s7_pointer args);

s7_pointer reverse_p_p(s7_scheme *sc, s7_pointer obj);
s7_pointer g_append(s7_scheme *sc, s7_pointer args);
s7_pointer g_reverse_in_place(s7_scheme *sc, s7_pointer args);
s7_pointer append_p_ppp(s7_scheme *sc, s7_pointer p1, s7_pointer p2, s7_pointer p3);
s7_pointer append_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr);
s7_pointer s7i_vector_append(s7_scheme *sc, s7_pointer args, uint8_t typ, s7_pointer caller);

#define g_fill s7_fill

/* -------------------------------- object->let -------------------------------- */
s7_pointer object_to_list(s7_scheme *sc, s7_pointer obj);
s7_pointer object_to_let_p_p(s7_scheme *sc, s7_pointer obj);







/* ---------------- object->let ---------------- */






/* bridge functions for s7_scheme_predicate.c migration (round 2) */
s7_pointer s7i_cyclic_sequences_p_p(s7_scheme *sc, s7_pointer p) {return(cyclic_sequences_p_p(sc, p));}
s7_pointer s7i_object_to_let_p_p(s7_scheme *sc, s7_pointer p) {return(object_to_let_p_p(sc, p));}
s7_pointer s7i_pair_line_number_p_p(s7_scheme *sc, s7_pointer p) {return(pair_line_number_p_p(sc, p));}
s7_pointer s7i_reverse_p_p(s7_scheme *sc, s7_pointer p) {return(reverse_p_p(sc, p));}
/* s7i_port_line_number_p_p migrated to s7_port.c (g_port_line_number uses port_line_number_p_p directly) */
s7_pointer s7i_unlet_disabled(s7_scheme *sc) {return(sc->unlet_disabled);}
s7_pointer s7i_curlet(s7_scheme *sc) {return(sc->curlet);}
void s7i_capture_let_counter_inc(s7_scheme *sc) {sc->capture_let_counter++;}
bool s7i_is_defined_in_rootlet(s7_scheme *sc, s7_pointer sym) {return((is_slot(global_slot(sym))) && (global_value(sym) != sc->undefined));}


/* -------- s7_history, s7_add_to_history, s7_history_enabled -------- */

s7_pointer s7_add_to_history(s7_scheme *sc, s7_pointer entry)
{
#if WITH_HISTORY
  set_current_code(sc, entry);
#endif
  return(entry);
}

s7_pointer s7_history(s7_scheme *sc)
{
#if WITH_HISTORY
  if (sc->cur_code == sc->history_sink)
    return(sc->old_cur_code);
#endif
  return(sc->cur_code);
}

bool s7_history_enabled(s7_scheme *sc)
{
#if WITH_HISTORY
  return(sc->cur_code != sc->history_sink);
#else
  return(false);
#endif
}

bool s7_set_history_enabled(s7_scheme *sc, bool enabled)
{
#if WITH_HISTORY
  const bool old_enabled = (sc->cur_code == sc->history_sink);
  if (enabled) /* this needs to restore the old cur_code (saving its position in the history_buffer) */
    sc->cur_code = sc->old_cur_code;
  else
    if (sc->cur_code != sc->history_sink)
      {
	sc->old_cur_code = sc->cur_code;
	sc->cur_code = sc->history_sink;
      }
  return(old_enabled);
#else
  return(false);
#endif
}

#if WITH_HISTORY
static s7_pointer history_cons(s7_scheme *sc, s7_pointer code, s7_pointer args)
{
  s7_pointer p = car(sc->history_pairs);
  sc->history_pairs = cdr(sc->history_pairs);
  set_car(p, code);
  set_cdr_unchecked(p, args);
  return(p);
}
#else
#define history_cons(Sc, Code, Args) Code
#endif


/* -------------------------------- profile -------------------------------- */
void swap_stack(s7_scheme *sc, opcode_t new_op, s7_pointer new_code, s7_pointer new_args)
{
  s7_pointer code, args, let;
  opcode_t op;
  sc->stack_end -= 4;
  code = stack_end_code(sc);
  let = stack_end_let(sc);
  args = stack_end_args(sc);
  op = (opcode_t)T_Op(stack_end_op(sc));
  if ((S7_DEBUGGING) && (op != OP_BEGIN_NO_HOOK) && (op != OP_BEGIN_HOOK))
    fprintf(stderr, "%s[%d]: swap %s in %s\n", __func__, __LINE__, op_names[op], display(s7_name_to_value(sc, "estr")));
  push_stack(sc, new_op, new_args, new_code);
  stack_end_code(sc) = code;
  stack_end_let(sc) = let;
  stack_end_args(sc) = args;
  stack_end_op(sc) = (s7_pointer)op;
  sc->stack_end += 4;
}

#define PD_INITIAL_SIZE 16
enum {pd_calls = 0, pd_recur, pd_start, pd_itotal, pd_etotal, pd_block_size};

/* -------------------------------- dynamic-unwind -------------------------------- */



/* -------------------------------- catch -------------------------------- */






/* -------------------------------- owlet -------------------------------- */
/* error reporting info -- save filename and line number */

static s7_pointer init_owlet(s7_scheme *sc)
{
  s7_pointer p; /* watch out for order below */
  const s7_pointer let = make_let(sc, sc->rootlet);
  begin_temp(sc->x, let);
  sc->error_type = add_slot_checked_with_id(sc, let, make_symbol(sc, "error-type", 10), sc->F);    /* the error type or tag ('division-by-zero) */
  sc->error_data = add_slot_unchecked_with_id(sc, let, make_symbol(sc, "error-data", 10), sc->F);  /* the message or information passed by the error function */
  sc->error_code = add_slot_unchecked_with_id(sc, let, make_symbol(sc, "error-code", 10), sc->F);  /* the code that s7 thinks triggered the error */
  sc->error_line = add_slot_unchecked_with_id(sc, let, make_symbol(sc, "error-line", 10), p = make_permanent_integer(0));  /* the line number of that code */
  add_saved_pointer(sc, p);
  sc->error_file = add_slot_unchecked_with_id(sc, let, make_symbol(sc, "error-file", 10), sc->F);  /* the file name of that code */
  sc->error_position = add_slot_unchecked_with_id(sc, let, make_symbol(sc, "error-position", 14), p = make_permanent_integer(0)); /* file-byte position of that code */
  add_saved_pointer(sc, p);
#if WITH_HISTORY
  sc->error_history = add_slot_unchecked_with_id(sc, let, make_symbol(sc, "error-history", 13), sc->F); /* buffer of previous evaluations */
#endif
  end_temp(sc->x);
  return(let);
}

#if WITH_HISTORY
s7_pointer sanitize_history(s7_scheme *sc, s7_pointer code)
{
  begin_small_symbol_set(sc); /* make a list of words banned from the history */
  add_symbol_to_small_symbol_set(sc, sc->starlet_symbol);
  add_symbol_to_small_symbol_set(sc, sc->eval_symbol);
  add_symbol_to_small_symbol_set(sc, make_symbol(sc, "debug", 5));
  add_symbol_to_small_symbol_set(sc, make_symbol(sc, "trace-in", 8));
  add_symbol_to_small_symbol_set(sc, make_symbol(sc, "trace-out", 9));
  add_symbol_to_small_symbol_set(sc, sc->dynamic_unwind_symbol);
  add_symbol_to_small_symbol_set(sc, make_symbol(sc, "history-enabled", 15));
  for (s7_pointer p = code; is_pair(p); p = cdr(p))
    {
      if ((is_pair(car(p))) && (!is_quote(sc, car(p))) && (pair_set_memq(sc, car(p))))
	set_car(p, sc->nil);
      if (cdr(p) == code) break;
    }
  end_small_symbol_set(sc);
  return(code);
}
#endif

#if WITH_HISTORY
  #define H_owlet "(owlet) returns the environment at the point of the last error. \
It has the additional local variables: error-type, error-data, error-code, error-line, error-file, and error-history."
#else
  #define H_owlet "(owlet) returns the environment at the point of the last error. \
It has the additional local variables: error-type, error-data, error-code, error-line, and error-file."
#endif

/* -------- catch handlers -------- (don't free the catcher) */



















/* catch_function_t typedef moved to s7_error.h */
catch_function_t catchers[NUM_OPS];


/* -------------------------------- throw -------------------------------- */


/* -------------------------------- warn -------------------------------- */
#if WITH_GCC
__attribute__ ((format (printf, 3, 4))) void s7_warn(s7_scheme *sc, s7_int len, const char *ctrl, ...)
#else
void s7_warn(s7_scheme *sc, s7_int len, const char *ctrl, ...) /* len = max size of output string (for vsnprintf) */
#endif
{
  if ((current_error_port(sc) != sc->F) && (!sc->muffle_warnings))
    {
      int32_t bytes;
      va_list ap;
      block_t *b = mallocate(sc, len);
      char *str = (char *)block_data(b);
      str[0] = '\0';
      va_start(ap, ctrl);
      bytes = vsnprintf(str, len, ctrl, ap);
      va_end(ap);
      if (port_is_closed(current_error_port(sc)))
	set_current_error_port(sc, sc->standard_error);
      if ((bytes > 0) && (current_error_port(sc) != sc->F))
	port_write_string(current_error_port(sc))(sc, str, bytes, current_error_port(sc));
      liberate(sc, b);
    }
}

/* g_error is now implemented in s7_scheme_base.c */








/* -------------------------------- hooks -------------------------------- */
s7_pointer s7_hook_functions(s7_scheme *sc, s7_pointer hook)
{
  return(s7_symbol_local_value(sc, sc->body_symbol, closure_let(hook)));
}

s7_pointer s7_hook_set_functions(s7_scheme *sc, s7_pointer hook, s7_pointer functions)
{
  if (is_list(functions))
    let_set_2(sc, closure_let(hook), sc->body_symbol, functions);
  return(functions);
}

static s7_pointer g_hook_functions(s7_scheme *sc, s7_pointer args)
{
  s7_pointer hook = car(args), slot;
  if (!is_any_closure(hook)) /* closure* -> closure if no args */
    error_nr(sc, sc->wrong_type_arg_symbol,
	     set_elist_2(sc, wrap_string(sc, "hook-functions hook must be a procedure created by make-hook: ~S", 64), hook));
  slot = lookup_slot_from(sc->body_symbol, closure_let(hook));
  return((is_slot(slot)) ? slot_value(slot) : sc->nil);
}

s7_pointer g_hook_set_functions(s7_scheme *sc, s7_pointer args)
{
  const s7_pointer hook = car(args);
  s7_pointer lst, p;
  if (!is_any_closure(hook)) /* closure* -> closure if no args */
    error_nr(sc, sc->wrong_type_arg_symbol,
	     set_elist_2(sc, wrap_string(sc, "set! hook-functions hook must be a procedure created by make-hook: ~S", 69), hook));
  lst = cadr(args);
  for (p = lst; is_pair(p); p = cdr(p))
    if ((!is_any_procedure(car(p))) || (!s7_is_aritable(sc, car(p), 1)))
      error_nr(sc, sc->wrong_type_arg_symbol,
	       set_elist_2(sc, wrap_string(sc, "new hook-functions value must be nil or a list of functions, each accepting one argument: ~S", 92), lst));
  if (!is_null(p))
      error_nr(sc, sc->wrong_type_arg_symbol,
	       set_elist_2(sc, wrap_string(sc, "new hook-functions value must be nil or a a proper list: ~S", 59), lst));
  {
    s7_pointer slot = lookup_slot_from(sc->body_symbol, closure_let(hook));
    if (is_slot(slot)) slot_set_value(slot, lst);
  }
  return(lst);
}


/* -------------------------------- begin_hook -------------------------------- */
void (*s7_begin_hook(s7_scheme *sc))(s7_scheme *sc, bool *val) {return(sc->begin_hook);}

void s7_set_begin_hook(s7_scheme *sc, void (*hook)(s7_scheme *sc, bool *val))
{
  sc->begin_hook = hook;
  sc->begin_op = (hook) ? OP_BEGIN_HOOK : OP_BEGIN_NO_HOOK;
}

static bool call_begin_hook(s7_scheme *sc)
{
  bool result = false;
  /* originally begin_hook was bool (*hook)(s7_scheme *sc): the value was returned directly,
   *   rather than going through a *bool arg (&result below).  That works in gcc (Linux/OSX),
   *   but does not work in MS Visual C++.  In the latter, the compiler apparently completely
   *   eliminates any local, returning (for example) a thread-relative stack-allocated value
   *   directly, but then by the time we get here, that variable has vanished, and we get
   *   garbage.  We had to thwart the optimization by adding if ((flag) && (!flag)) fprintf(...);
   *   So, in the new form (26-Jun-13), the value is passed directly into an s7 variable
   *   that I hope can't be optimized out of existence.
   *
   * cm/src/Scheme.cpp, used in Snd (listener looking for C-g I think)
   *   originally this facility was aimed at interrupting infinite loops, and the expected usage was:
   *     set begin_hook, eval-string(...), unset begin_hook
   */
  const opcode_t op = sc->cur_op;
  const s7_pointer saved_value = sc->value;
  push_stack_direct(sc, OP_BARRIER);
  gc_protect_via_stack(sc, saved_value); /* the hook can clobber sc->value and trigger GC, so saved_value needs GC protection */
  sc->begin_hook(sc, &result);
  if (result)
    {
      const s7_pointer cur_code = current_code(sc);
      /* set (owlet) in case we were interrupted and need to see why something was hung */
      slot_set_value(sc->error_type, sc->F);
      slot_set_value(sc->error_data, sc->value); /* was sc->F but we now clobber this below */
      slot_set_value(sc->error_code, cur_code);
      if (has_location(cur_code))
	{
	  set_integer(slot_value(sc->error_line), (s7_int)pair_line_number(cur_code));
	  slot_set_value(sc->error_file, sc->file_names[pair_file_number(cur_code)]);
	  set_integer(slot_value(sc->error_position), (s7_int)pair_position(cur_code));
	}
      else
	{
	  set_integer(slot_value(sc->error_line), 0);
	  set_integer(slot_value(sc->error_position), 0);
	  slot_set_value(sc->error_file, sc->F);
	}
#if WITH_HISTORY
      slot_set_value(sc->error_history, sc->F);
#endif
      let_set_outlet(sc->owlet, sc->curlet);
      sc->value = make_symbol(sc, "begin-hook-interrupt", 20);
      /* otherwise the evaluator returns whatever random thing is in sc->value (normally #<closure>)
       *   which makes debugging unnecessarily difficult. ?? why not return something useful? make return s7_pointer*, not bool*
       */
      s7_quit(sc);     /* don't call gc here -- eval_c_string is the context -- allows interrupt of infinite loop */
      return(true);
    }
  if (stack_top_op(sc) == OP_GC_PROTECT) unstack_gc_protect(sc);
  pop_stack_no_op(sc);
  sc->cur_op = op;     /* for better error handling.  otherwise we get "barrier" as the offending function name in syntax_error */
  sc->value = saved_value;
  return(false);
}


/* -------------------------------- apply -------------------------------- */

s7_pointer apply_c_function_unopt(s7_scheme *sc, s7_pointer func, s7_pointer args);

#define apply_c_function_star(Sc) Sc->value = c_function_call(Sc->code)(Sc, set_c_function_star_args(Sc))
#define apply_c_function_star_fill_defaults(Sc, Num) Sc->value = c_function_call(Sc->code)(Sc, set_c_function_star_defaults(Sc, Num))

/* -------------------------------- eval -------------------------------- */
s7_pointer s7_eval(s7_scheme *sc, s7_pointer code, s7_pointer let)
{
  declare_jump_info();
  TRACK(sc);
  if (sc->safety > no_safety)
    {
      if (!s7_is_valid(sc, code))
	s7_warn(sc, 256, "the second argument to %s (the code to be evaluated): %p, is not an s7 object\n", __func__, code);
      if (!s7_is_valid(sc, let))
	s7_warn(sc, 256, "the third argument to %s (the environment): %p, is not an s7 object\n", __func__, let);
    }
  store_jump_info(sc);
  set_jump_info(sc, eval_set_jump);
  if (jump_loc != no_jump)
    {
      if (jump_loc != error_jump)
	eval(sc, sc->cur_op);
    }
  else
    {
      push_stack_direct(sc, OP_EVAL_DONE);
      sc->code = code;
      set_curlet(sc, (is_let(let)) ? let : sc->rootlet);
      eval(sc, OP_EVAL);
    }
  restore_jump_info(sc);

  if (is_multiple_value(sc->value))
    sc->value = splice_in_values(sc, multiple_value(sc->value));
  return(sc->value);
}

s7_pointer s7_eval_with_location(s7_scheme *sc, s7_pointer code, s7_pointer let, const char *caller, const char *file, s7_int line)
{
  s7_pointer result;
  if (caller)
    {
      sc->s7_call_name = caller;
      sc->s7_call_file = file;
      sc->s7_call_line = line;
    }
  result = s7_eval(sc, code, (let == sc->nil) ? sc->rootlet : let);
  if (caller)
    {
      sc->s7_call_name = NULL;
      sc->s7_call_file = NULL;
      sc->s7_call_line = -1;
    }
  return(result);
}

static s7_pointer g_eval(s7_scheme *sc, s7_pointer args)
{

  if (is_pair(cdr(args)))
    {
      s7_pointer let = cadr(args);
      if (!is_let(let))
	{
	  s7_pointer new_let = find_let(sc, let);
	  if (!is_let(new_let))
	    find_let_error_nr(sc, sc->eval_symbol, let, new_let, 2, args);
	  let = new_let;
	}
      set_curlet(sc, let);
    }
  sc->code = car(args);
  if ((sc->safety > no_safety) &&
      (is_pair(sc->code)))
    {
      check_free_heap_size(sc, 8192);
      sc->code = copy_body(sc, sc->code);
    }
  else
    if (is_optimized(sc->code))
      clear_all_optimizations(sc, sc->code); /* clears "unsafe" ops, not all ops */
  set_current_code(sc, sc->code);
  if (stack_top(sc) < 12)
    push_stack_op(sc, OP_BARRIER);
  push_stack_direct(sc, OP_EVAL);
  return(sc->nil);
}


s7_pointer s7_call(s7_scheme *sc, s7_pointer func, s7_pointer args)
{
  if (is_c_function(func))
    return(c_function_call(func)(sc, args));         /* no check for wrong-number-of-args -- is that reasonable? maybe use apply_c_function(sc, func, args) */
  {
    declare_jump_info();
    TRACK(sc);
    set_current_code(sc, history_cons(sc, func, args));
    if (SHOW_EVAL_OPS) safe_print(fprintf(stderr, "%s: %s %s\n", __func__, display_truncated(func), display_truncated(args)));

    sc->temp4 = T_App(func);                           /* this is feeble GC protection */
    sc->temp2 = T_Lst(args);                           /* only use of temp2 */
    store_jump_info(sc);
    set_jump_info(sc, s7_call_set_jump);
    if (jump_loc != no_jump)
      {
	if (jump_loc != error_jump)
	  eval(sc, sc->cur_op);
	if ((jump_loc == catch_jump) &&                /* we're returning (back to eval) from an error in catch */
	    (sc->stack_end == sc->stack_start))
	  push_stack_op(sc, OP_ERROR_QUIT);
      }
    else
      {
	if (sc->safety > no_safety)
	  check_list_validity(sc, __func__, args);
	push_stack_direct(sc, OP_EVAL_DONE); /* this saves the current evaluation and will eventually finish this (possibly) nested call */
	sc->code = func;
	sc->args = (needs_copied_args(func)) ? copy_proper_list(sc, args) : args;
	eval(sc, OP_APPLY);
      }
    restore_jump_info(sc);
    /* don't clear temp4 or temp2 here -- lots of (Snd) code calls s7_call repeatedly and assumes the "func" arg is protected between calls */
    return(sc->value);
  }
}

s7_pointer s7_call_with_location(s7_scheme *sc, s7_pointer func, s7_pointer args, const char *caller, const char *file, s7_int line)
{
  s7_pointer result;
  if (caller)
    {
      sc->s7_call_name = caller;
      sc->s7_call_file = file;
      sc->s7_call_line = line;
    }
  result = s7_call(sc, func, args);
  if (caller)
    {
      sc->s7_call_name = NULL;
      sc->s7_call_file = NULL;
      sc->s7_call_line = -1;
    }
  return(result);
}


/* -------------------------------- type-of -------------------------------- */
#if !WITH_GCC
static inline bool gen_type_match(s7_scheme *sc, s7_pointer val, uint8_t typ)  /* opt3_byte = uint8_t */
{
  return((type(val) == typ) ||
	 ((has_active_methods(sc, val)) &&
	  (apply_boolean_method(sc, val, sc->type_to_typers[typ]) != sc->F)));
}
#else
#define gen_type_match(Sc, Val, Typ) \
         ({s7_pointer _val_ = Val; \
           ((type(_val_) == Typ) || \
            ((has_active_methods(Sc, _val_)) && \
             (apply_boolean_method(Sc, _val_, Sc->type_to_typers[Typ]) != Sc->F)));})
#endif

s7_pointer s7_type_of(s7_scheme *sc, s7_pointer arg) {return(sc->type_to_typers[type(arg)]);}

/* -------------------------------- exit emergency-exit -------------------------------- */
void s7_quit(s7_scheme *sc)
{
  sc->longjmp_ok = false;
  pop_input_port(sc);
  stack_reset(sc);
  push_stack_op_let(sc, OP_EVAL_DONE);
}

#ifndef EXIT_SUCCESS
  #define EXIT_SUCCESS 0
  #define EXIT_FAILURE 1
#endif

static s7_pointer g_emergency_exit(s7_scheme *sc, s7_pointer args)
{

  s7_pointer obj;
  if (is_null(args)) _exit(EXIT_SUCCESS);  /* r7rs spec says use _exit here (which does not call any functions registered with atexit or on_exit */
  obj = car(args);
  if (obj == sc->F) _exit(EXIT_FAILURE);
  if ((obj == sc->T) || (!s7_is_integer(obj))) _exit(EXIT_SUCCESS);
  _exit((int)s7_integer_clamped_if_gmp(sc, obj));
  return(sc->F);
}

gc_list_t *call_c_object_frees(s7_scheme *sc)
{
  gc_list_t *gp = sc->c_objects;
  for (s7_int i = 0; i < gp->loc; i++)
    {
      s7_pointer cobj = gp->list[i];
      if (c_object_gc_free(sc, cobj))
	(*(c_object_gc_free(sc, cobj)))(sc, cobj);
      else (*(c_object_free(sc, cobj)))(c_object_value(cobj));
    }
  return(gp); /* for s7_free */
}

static s7_pointer g_exit(s7_scheme *sc, s7_pointer args)
{

  /* calling s7_eval_c_string in an atexit function seems to be problematic -- it works, but args can be changed? */
  /* r7rs.pdf says exit checks the stack for dynamic-winds and runs the "after" functions, if any,
   *   and that it allows atexit functions to be called, so we need to use libc's exit, not _exit --
   *   there's an example C program at the end of s7test.scm.
   */
  for (s7_int op_loc = stack_top(sc) - 1; op_loc > 0; op_loc -= 4)
    if (stack_op(sc->stack, op_loc) == OP_DYNAMIC_WIND)
      {
	s7_pointer dwind = T_Dyn(stack_code(sc->stack, op_loc));
	if (dynamic_wind_state(dwind) == dwind_body) /* otherwise init func never ran? */
	  {
	    dynamic_wind_state(dwind) = dwind_finish;
	    if (dynamic_wind_out(dwind) != sc->F)
	      s7_call(sc, dynamic_wind_out(dwind), sc->nil);
	  }}
  /* another case that Victor Lazzarini mentioned: there's no easy way in s7 to ask that all c-object free methods be run before exiting.
   *   I think I'll add that code here under an optional second argument.
   */
  if ((is_pair(args)) && (is_pair(cdr(args))))
    {
      s7_pointer cobj = cadr(args);
      if (!is_boolean(cobj))
	wrong_type_error_nr(sc, sc->exit_symbol, 2, cobj, a_boolean_string);
      if (cobj == sc->T)
	call_c_object_frees(sc);
    }
  if (hook_has_functions(sc->exit_hook))
    {
      s7_pointer exit_code;
      if (is_null(args))
	exit_code = s7_make_integer(sc, EXIT_SUCCESS);
      else
	{
	  s7_pointer obj = car(args);
	  if (obj == sc->F)
	    exit_code = s7_make_integer(sc, EXIT_FAILURE);
	  else if ((obj == sc->T) || (!s7_is_integer(obj)))
	    exit_code = s7_make_integer(sc, EXIT_SUCCESS);
	  else
	    exit_code = obj;
	}
      s7_apply_function(sc, sc->exit_hook, set_plist_1(sc, exit_code));
    }

  s7_quit(sc);
  if (show_gc_stats(sc))
    s7_warn(sc, 256, "gc calls %" ld64 " total time: %f\n", sc->gc_calls, (double)(sc->gc_total_time) / ticks_per_second());

  if (is_null(args)) exit(EXIT_SUCCESS); /* allow atexit functions etc */
  {
    s7_pointer obj = car(args);
    if (obj == sc->F) exit(EXIT_FAILURE);
    if ((obj == sc->T) || (!s7_is_integer(obj))) exit(EXIT_SUCCESS);
    exit((int)s7_integer_clamped_if_gmp(sc, obj));
  }
#if __TINYC__
  return(sc->F); /* never reached, but tcc complains */
#endif
}

/* -------------------------------- optimizer stuff -------------------------------- */
/* There is a problem with cache misses:  a bigger cache reduces one test from 24 seconds to 17 (cachegrind agrees).
 *   But how to optimize s7 for cache hits?  The culprits are eval and gc.  Looking at the numbers,
 *   I think the least affected tests are able to use opt_info optimization which makes everything local?
 */

#if S7_DEBUGGING
static void check_t_1(s7_scheme *sc, s7_pointer let, const char *func, s7_pointer expr, s7_pointer var)
{
  if (let_slots(let) != s7_t_slot(sc, var))
    {
      fprintf(stderr, "%s%s %s is out of date (%s in %s -> %s)%s\n", bold_text, func, display(expr), display(var), display(sc->curlet),
	      (is_not_slot_end(let_slots(let))) ? display(let_slots(let)) : "no slots", unbold_text);
      if (sc->stop_at_error) abort();
      /* this usually signals a problem with enviroments (or arglists if optimize_lambda) */
    }
}

static s7_pointer t_lookup_1(s7_scheme *sc, s7_pointer symbol, const char *func, s7_pointer expr)
{
  check_t_1(sc, sc->curlet, func, expr, symbol);
  return(slot_value(let_slots(sc->curlet)));
}

static s7_pointer T_lookup_1(s7_scheme *sc, s7_pointer symbol, const char *func, s7_pointer expr)
{
  check_t_1(sc, let_outlet(sc->curlet), func, expr, symbol);
  return(slot_value(let_slots(let_outlet(sc->curlet))));
}

static void check_u_1(s7_scheme *sc, s7_pointer let, const char *func, s7_pointer expr, s7_pointer var)
{
  if (next_slot(let_slots(let)) != s7_t_slot(sc, var))
    {
      fprintf(stderr, "%s%s %s is out of date (%s in %s -> %s)%s\n", bold_text, func, display(expr), display(var), display(let),
	      (is_not_slot_end(next_slot(let_slots(let)))) ? display(next_slot(let_slots(let))) : "no next slot", unbold_text);
      if (sc->stop_at_error) abort();
    }
}

static s7_pointer u_lookup_1(s7_scheme *sc, s7_pointer symbol, const char *func, s7_pointer expr)
{
  check_u_1(sc, sc->curlet, func, expr, symbol);
  return(slot_value(next_slot(let_slots(sc->curlet))));
}

static s7_pointer U_lookup_1(s7_scheme *sc, s7_pointer symbol, const char *func, s7_pointer expr)
{
  check_u_1(sc, let_outlet(sc->curlet), func, expr, symbol);
  return(slot_value(next_slot(let_slots(let_outlet(sc->curlet)))));
}

static void check_v_1(s7_scheme *sc, s7_pointer let, const char *func, s7_pointer expr, s7_pointer var)
{
  if (next_slot(next_slot(let_slots(let))) != s7_t_slot(sc, var))
    {
      fprintf(stderr, "%s%s %s is out of date (%s in %s -> %s)%s\n", bold_text, func, display(expr), display(var), display(let),
	      (is_not_slot_end(next_slot(next_slot(let_slots(let))))) ? display(next_slot(next_slot(let_slots(let)))) : "no next slot", unbold_text);
      if (sc->stop_at_error) abort();
    }
}

static s7_pointer v_lookup_1(s7_scheme *sc, s7_pointer symbol, const char *func, s7_pointer expr)
{
  check_v_1(sc, sc->curlet, func, expr, symbol);
  return(slot_value(next_slot(next_slot(let_slots(sc->curlet)))));
}

static s7_pointer V_lookup_1(s7_scheme *sc, s7_pointer symbol, const char *func, s7_pointer expr)
{
  check_v_1(sc, let_outlet(sc->curlet), func, expr, symbol);
  return(slot_value(next_slot(next_slot(let_slots(let_outlet(sc->curlet))))));
}

static void check_o_1(s7_scheme *sc, s7_pointer let, const char *func, s7_pointer expr, s7_pointer var)
{
  s7_pointer slot = s7_t_slot(sc, var);
  if (lookup_slot_with_let(sc, var, let) != slot)
    {
      fprintf(stderr, "%s%s %s is out of date (%s in %s -> %s)%s\n", bold_text, func, display(expr), display(var), display(let),
	      (is_not_slot_end(slot)) ? display(slot) : "undefined", unbold_text);
      if (sc->stop_at_error) abort();
    }
}

static s7_pointer o_lookup_1(s7_scheme *sc, s7_pointer symbol, const char *func, s7_pointer expr)
{
  check_o_1(sc, let_outlet(sc->curlet), func, expr, symbol);
  return(inline_lookup_from(sc, symbol, let_outlet(sc->curlet)));
}

#define t_lookup(Sc, Symbol, Expr) t_lookup_1(Sc, Symbol, __func__, Expr)
#define u_lookup(Sc, Symbol, Expr) u_lookup_1(Sc, Symbol, __func__, Expr)
#define v_lookup(Sc, Symbol, Expr) v_lookup_1(Sc, Symbol, __func__, Expr)
#define T_lookup(Sc, Symbol, Expr) T_lookup_1(Sc, Symbol, __func__, Expr)
#define U_lookup(Sc, Symbol, Expr) U_lookup_1(Sc, Symbol, __func__, Expr)
#define V_lookup(Sc, Symbol, Expr) V_lookup_1(Sc, Symbol, __func__, Expr)
#define o_lookup(Sc, Symbol, Expr) o_lookup_1(Sc, Symbol, __func__, Expr)
#else
#define t_lookup(Sc, Symbol, Expr) slot_value(let_slots(Sc->curlet))
#define u_lookup(Sc, Symbol, Expr) slot_value(next_slot(let_slots(Sc->curlet)))
#define v_lookup(Sc, Symbol, Expr) slot_value(next_slot(next_slot(let_slots(Sc->curlet))))
#define T_lookup(Sc, Symbol, Expr) slot_value(let_slots(let_outlet(Sc->curlet)))
#define U_lookup(Sc, Symbol, Expr) slot_value(next_slot(let_slots(let_outlet(Sc->curlet))))
#define V_lookup(Sc, Symbol, Expr) slot_value(next_slot(next_slot(let_slots(let_outlet(Sc->curlet)))))
#define o_lookup(Sc, Symbol, Expr) inline_lookup_from(Sc, Symbol, let_outlet(Sc->curlet))
#endif

#define s_lookup(Sc, Sym, Expr) lookup(Sc, Sym)
#define g_lookup(Sc, Sym, Expr) lookup_global(Sc, Sym)

/* arg here is the full expression */





s7_function *fx_function = NULL;






s7_pointer check_quote(s7_scheme *sc, s7_pointer code);

s7_p_dd_t s7_p_dd_function(s7_pointer f);
s7_p_pi_t s7_p_pi_function(s7_pointer f);
s7_p_ii_t s7_p_ii_function(s7_pointer f);

#define is_unchanged_global(P) ((is_symbol(P)) && (is_defined_global(P)) && (is_eq_initial_value(P, global_value(P))))
#define is_global_and_has_func(P, Func) ((is_unchanged_global(P)) && (Func(global_value(P)))) /* Func = s7_p_pp_function and friends */



typedef bool (safe_sym_t)(s7_scheme *sc, s7_pointer sym, s7_pointer var_list);
#include "s7_fx_choose.h"
s7_function fx_choose(s7_scheme *sc, const s7_pointer holder, const s7_pointer var_list, safe_sym_t *checker);
int32_t fx_count(s7_scheme *sc, s7_pointer expr);

/* #define fx_choose(Sc, Holder, Var_List, Checker) fx_choose_1(Sc, Holder, Var_List, Checker, __func__, __LINE__) */


#if S7_DEBUGGING
#define with_fx(P, F) with_fx_1(sc, P, F)
static bool with_fx_1(s7_scheme *sc, s7_pointer p, s7_function f) /* sc needed for set_opt2 under debugger = set_opt2_1(sc,...) */
#else
static bool with_fx(s7_pointer p, s7_function f)
#endif
{
  set_fx_direct(p, f);
  return(true);
}

/* -------------------------------------------------------------------------------- */
/* optimizer function prototypes (mirrors s7_internal.h) */
void s7_set_d_7p_function(s7_scheme *sc, s7_pointer f, s7_d_7p_t df);
s7_d_7p_t s7_d_7p_function(s7_pointer f);
void s7_set_d_7pii_function(s7_scheme *sc, s7_pointer f, s7_d_7pii_t df);
s7_d_7pii_t s7_d_7pii_function(s7_pointer f);
void s7_set_d_7dd_function(s7_scheme *sc, s7_pointer f, s7_d_7dd_t df);
s7_d_7dd_t s7_d_7dd_function(s7_pointer f);
void s7_set_i_7i_function(s7_scheme *sc, s7_pointer f, s7_i_7i_t df);
s7_i_7i_t s7_i_7i_function(s7_pointer f);
void s7_set_i_7ii_function(s7_scheme *sc, s7_pointer f, s7_i_7ii_t df);
s7_i_7ii_t s7_i_7ii_function(s7_pointer f);
void s7_set_i_iii_function(s7_scheme *sc, s7_pointer f, s7_i_iii_t df);
s7_i_iii_t s7_i_iii_function(s7_pointer f);
void s7_set_p_pi_function(s7_scheme *sc, s7_pointer f, s7_p_pi_t df);
s7_p_pi_t s7_p_pi_function(s7_pointer f);
void s7_set_p_ppi_function(s7_scheme *sc, s7_pointer f, s7_p_ppi_t df);
s7_p_ppi_t s7_p_ppi_function(s7_pointer f);
void s7_set_i_7pi_function(s7_scheme *sc, s7_pointer f, s7_i_7pi_t df);
s7_i_7pi_t s7_i_7pi_function(s7_pointer f);
void s7_set_i_7pii_function(s7_scheme *sc, s7_pointer f, s7_i_7pii_t df);
s7_i_7pii_t s7_i_7pii_function(s7_pointer f);
void s7_set_i_7piii_function(s7_scheme *sc, s7_pointer f, s7_i_7piii_t df);
s7_i_7piii_t s7_i_7piii_function(s7_pointer f);
void s7_set_b_d_function(s7_scheme *sc, s7_pointer f, s7_b_d_t df);
s7_b_d_t s7_b_d_function(s7_pointer f);
void s7_set_b_i_function(s7_scheme *sc, s7_pointer f, s7_b_i_t df);
s7_b_i_t s7_b_i_function(s7_pointer f);
void s7_set_b_7p_function(s7_scheme *sc, s7_pointer f, s7_b_7p_t df);
s7_b_7p_t s7_b_7p_function(s7_pointer f);
void s7_set_b_pp_function(s7_scheme *sc, s7_pointer f, s7_b_pp_t df);
s7_b_pp_t s7_b_pp_function(s7_pointer f);
void s7_set_b_7pp_function(s7_scheme *sc, s7_pointer f, s7_b_7pp_t df);
s7_b_7pp_t s7_b_7pp_function(s7_pointer f);
void s7_set_d_7d_function(s7_scheme *sc, s7_pointer f, s7_d_7d_t df);
s7_d_7d_t s7_d_7d_function(s7_pointer f);
void s7_set_b_pi_function(s7_scheme *sc, s7_pointer f, s7_b_pi_t df);
s7_b_pi_t s7_b_pi_function(s7_pointer f);
void s7_set_b_ii_function(s7_scheme *sc, s7_pointer f, s7_b_ii_t df);
s7_b_ii_t s7_b_ii_function(s7_pointer f);
void s7_set_b_7ii_function(s7_scheme *sc, s7_pointer f, s7_b_7ii_t df);
s7_b_7ii_t s7_b_7ii_function(s7_pointer f);
void s7_set_b_dd_function(s7_scheme *sc, s7_pointer f, s7_b_dd_t df);
s7_b_dd_t s7_b_dd_function(s7_pointer f);
void s7_set_p_function(s7_scheme *sc, s7_pointer f, s7_p_t df);
s7_p_t s7_p_function(s7_pointer f);
void s7_set_p_pip_function(s7_scheme *sc, s7_pointer f, s7_p_pip_t df);
s7_p_pip_t s7_p_pip_function(s7_pointer f);
void s7_set_p_pii_function(s7_scheme *sc, s7_pointer f, s7_p_pii_t df);
s7_p_pii_t s7_p_pii_function(s7_pointer f);
void s7_set_p_piip_function(s7_scheme *sc, s7_pointer f, s7_p_piip_t df);
s7_p_piip_t s7_p_piip_function(s7_pointer f);
void s7_set_p_pi_unchecked_function(s7_scheme *sc, s7_pointer f, s7_p_pi_t df);
s7_p_pi_t s7_p_pi_unchecked_function(s7_pointer f);
void s7_set_p_pip_unchecked_function(s7_scheme *sc, s7_pointer f, s7_p_pip_t df);
s7_p_pip_t s7_p_pip_unchecked_function(s7_pointer f);
void s7_set_b_pp_unchecked_function(s7_scheme *sc, s7_pointer f, s7_b_pp_t df);
s7_b_pp_t s7_b_pp_unchecked_function(s7_pointer f);
void s7_set_p_i_function(s7_scheme *sc, s7_pointer f, s7_p_i_t df);
s7_p_i_t s7_p_i_function(s7_pointer f);
void s7_set_p_ii_function(s7_scheme *sc, s7_pointer f, s7_p_ii_t df);
s7_p_ii_t s7_p_ii_function(s7_pointer f);
void s7_set_d_7piid_function(s7_scheme *sc, s7_pointer f, s7_d_7piid_t df);
s7_d_7piid_t s7_d_7piid_function(s7_pointer f);
void s7_set_p_dd_function(s7_scheme *sc, s7_pointer f, s7_p_dd_t df);
s7_p_dd_t s7_p_dd_function(s7_pointer f);

#define backup_pc(sc) sc->pc--
#define return_false(Sc, Expr) return(return_false_1(Sc, Expr, __func__, __LINE__))
#define return_true(Sc, Expr) return(return_true_1(Sc, Expr, __func__, __LINE__))
#define return_success(Sc, P, Expr) return(return_success_1(Sc, P, Expr, __func__, __LINE__))
#define return_null(Sc, Expr) return(return_null_1(Sc, Expr, __func__, __LINE__))
#define return_bool(Sc, Bool, Expr) return(return_bool_1(Sc, Bool, Expr, __func__, __LINE__))
#define return_false(Sc, Expr) return(false)
#define return_true(Sc, Expr) return(true)
#define return_success(Sc, P, Expr) return(P)
#define return_null(Sc, Expr) return(NULL)
#define return_bool(Sc, Bool, Expr) return(Bool)
#define q_arg1(o)      o->v[1]
#define q_arg2(o)      o->v[2]
#define q_arg3(o)      o->v[12]
#define q_arg4(o)      o->v[13]
#define q_arg5(o)      o->v[14] /* 14 shared with q_temp, q_sort maybe others */
#define q_func(o)      o->v[3]
#define q_func1(o)     o->v[5]
#define q_func1_arg(o) o->v[4]
#define q_func2(o)     o->v[11]
#define q_func2_arg(o) o->v[10]
#define q_func3(o)     o->v[9]
#define q_func3_arg(o) o->v[8]
#define q_func4(o)     o->v[7]
#define q_func4_arg(o) o->v[6]
#define q_i_func1_call(o) q_func1(o).fi(q_func1_arg(o).o1)
#define q_d_func1_call(o) q_func1(o).fd(q_func1_arg(o).o1)
#define q_b_func1_call(o) q_func1(o).fb(q_func1_arg(o).o1)
#define q_p_func1_call(o) q_func1(o).fp(q_func1_arg(o).o1)
#define q_i_func2_call(o) q_func2(o).fi(q_func2_arg(o).o1)
#define q_d_func2_call(o) q_func2(o).fd(q_func2_arg(o).o1)
#define q_b_func2_call(o) q_func2(o).fb(q_func2_arg(o).o1)
#define q_p_func2_call(o) q_func2(o).fp(q_func2_arg(o).o1)
#define q_i_func3_call(o) q_func3(o).fi(q_func3_arg(o).o1)
#define q_d_func3_call(o) q_func3(o).fd(q_func3_arg(o).o1)
#define q_b_func3_call(o) q_func3(o).fb(q_func3_arg(o).o1) /* none?? */
#define q_p_func3_call(o) q_func3(o).fp(q_func3_arg(o).o1)
#define q_i_func4_call(o) q_func4(o).fi(q_func4_arg(o).o1)
#define q_d_func4_call(o) q_func4(o).fd(q_func4_arg(o).o1)
#define q_b_func4_call(o) q_func4(o).fb(q_func4_arg(o).o1) /* none?? */
#define q_p_func4_call(o) q_func4(o).fp(q_func4_arg(o).o1)
#define q_i_am_args(o)      o->v[1]
#define q_i_am_arg(o, i)    o->v[i + 2]
#define q_i_am_func(o, i)   o->v[i + 6] /* the following are for the special cases (2-4 args), not i_add_any_f */
#define q_i_am_func1_arg(o) o->v[2]
#define q_i_am_func1(o)     o->v[6]
#define q_i_am_func2_arg(o) o->v[3]
#define q_i_am_func2(o)     o->v[7]
#define q_i_am_func3_arg(o) o->v[4]
#define q_i_am_func3(o)     o->v[8]
#define q_i_am_func4_arg(o) o->v[5]
#define q_i_am_func4(o)     o->v[9]
#define q_i_am_func1_call(o) q_i_am_func1(o).fi(q_i_am_func1_arg(o).o1)
#define q_i_am_func2_call(o) q_i_am_func2(o).fi(q_i_am_func2_arg(o).o1)
#define q_i_am_func3_call(o) q_i_am_func3(o).fi(q_i_am_func3_arg(o).o1)
#define q_i_am_func4_call(o) q_i_am_func4(o).fi(q_i_am_func4_arg(o).o1)
#define check_mutability(Sc, O, Func, Line)
#define q_d_am_arg(o, i) o->v[i + 2]
#define q_bool_call(o, i) o->v[i + 3]
#define is_opt_safe(P) ((optimize_op(P) >= OP_SAFE_C_S) && (!is_unknown_op(optimize_op(P))))
#define cf_call(Sc, expr, S_func, Num) \
   (((is_optimized(expr)) && (is_opt_safe(expr))) ? fn_proc(expr) : c_function_call(c_function_chooser(S_func)(Sc, S_func, Num, expr))) /* was ops=false 19-Mar-24 */
#define loop_end(A) denominator(check_loop_end_ref(sc, A, __func__, __LINE__))
#define loop_end(A) denominator(T_Int(slot_value(A)))
#define set_loop_end(A, B) set_denominator(T_Int(slot_value(A)), B)
#define p_call_o1 3
#define q_p_call_f(o)      o->v[2]
#define q_p_call_arg(o, i) o->v[i]
#define q_begin_arg(o, i) o->v[i + 2]
#define q_when_body_len(o) o->v[1]
#define q_when_test_arg(o) o->v[3]
#define q_when_test_func(o) o->v[4]
#define q_when_test_call(o) o->v[4].fb(o->v[3].o1)
#define q_when_body(o, i) o->v[i + 5]
#define q_when_p1_call(o) o->v[6].fp(o->v[5].o1)
#define q_when_p1_func(o) o->v[6]
#define q_when_p1_arg(o) o->v[5]
#define q_when_p2_call(o) o->v[8].fp(o->v[7].o1)
#define q_when_p2_func(o) o->v[8]
#define q_when_p2_arg(o) o->v[7]
#define q_cond_o1 3
#define q_cond_clause_o1 5
#define q_cond_val1(o) o->v[6]
#define q_cond_val2(o) o->v[7]
#define q_cond_clause(o, i) o->v[i + q_cond_clause_o1]
#define q_cond(o, i) o->v[i + q_cond_o1]
#define q_or_clause(o, i) o->v[i + 3]
#define q_case_start 3
#define q_max_case_clauses (num_vunions - 4)
#define q_case_selector(o)    o->v[2]
#define q_case_clause(o, i)   o->v[i + 4]
#define q_case(o, i)          o->v[i]
#define q_case_clause_keys(o) o->v[2]
#define q_let_temp_o1 5
#define q_let_temp(o, i)        o->v[i + q_let_temp_o1]
#define q_let_temp_old_value(o) o->v[3]
#define q_let_temp_new_value(o) o->v[4]
#define do_curlet(o)           T_Let(q_arg2(o).p)
#define do_curlet_unchecked(o) o->v[2].p
#define do_body_length(o)      o->v[3].i
#define do_result_length(o)    o->v[4].i
#define do_any_inits(o)        o->v[7].o1
#define do_any_body(o)         o->v[10].o1
#define do_any_results(o)      o->v[11].o1
#define do_any_test(o)         o->v[12].o1
#define do_any_steps(o)        o->v[13].o1
#define do_stepper_opt(o)      o->v[9].o1
#define do_expr(o, i)          o->v[i]
#define do_no_vars_test(o) o->v[6].o1
#define do_no_vars_body(o) o->v[7].o1
#define do_stepper_init(o) o->v[11].o1
#define do_stepper_safe(o) o->v[8].i
#define do_n_body(o) o->v[7].o1
#define do_times_end(o) o->v[6]
#define do_end(o) o->v[3]
#define do_prepack_end(o)     o->v[1].i
#define do_prepack_stepper(o) o->v[6].p
#define do_dpnr_func(o)       o->v[7]
#define DO_PRINT 0

void fx_curlet_tree(s7_scheme *sc, s7_pointer code)
{
  s7_pointer slot1 = let_slots(sc->curlet), slot3 = NULL, outer_e;
  bool more_vars;
  s7_pointer slot2 = next_slot(slot1);
  if (is_not_slot_end(slot2)) slot3 = next_slot(slot2);

  more_vars = (is_not_slot_end(slot3)) && (is_not_slot_end(next_slot(slot3)));
  fx_tree(sc, code,
	  slot_symbol(slot1),
	  (is_not_slot_end(slot2)) ? slot_symbol(slot2) : NULL,
	  (is_not_slot_end(slot3)) ? slot_symbol(slot3) : NULL,
	  more_vars);

  outer_e = let_outlet(sc->curlet);
  if ((!more_vars) &&
      (is_let(outer_e)) &&
      (!is_funclet(outer_e)) &&
      (is_not_slot_end(let_slots(outer_e))) &&
      (slot_symbol(let_slots(outer_e)) != slot_symbol(slot1)))
    {
      slot1 = let_slots(outer_e);
      slot2 = next_slot(slot1);
      slot3 = (is_not_slot_end(slot2)) ? next_slot(slot2) : NULL;
      fx_tree_outer(sc, code,
		    slot_symbol(slot1),
		    (is_not_slot_end(slot2)) ? slot_symbol(slot2) : NULL,
		    (is_not_slot_end(slot3)) ? slot_symbol(slot3) : NULL,
		    (is_not_slot_end(slot3)) && (is_not_slot_end(next_slot(slot3))));
    }
}

void fx_curlet_tree_in(s7_scheme *sc, s7_pointer code)
{
  s7_pointer slot1 = let_slots(sc->curlet), slot3 = NULL;
  s7_pointer slot2 = next_slot(slot1);
  if (is_not_slot_end(slot2)) slot3 = next_slot(slot2);
  fx_tree_in(sc, code,
	  slot_symbol(slot1),
	  (is_not_slot_end(slot2)) ? slot_symbol(slot2) : NULL,
	  (is_not_slot_end(slot3)) ? slot_symbol(slot3) : NULL,
	  (is_not_slot_end(slot3)) && (is_not_slot_end(next_slot(slot3))));
}

typedef bool (*s7_bfunc)(s7_scheme *sc, s7_pointer expr); /* used in eval */

static bool fb_lt_ss(s7_scheme *sc, s7_pointer expr)
{
  s7_pointer x = lookup(sc, cadr(expr));
  s7_pointer y = lookup(sc, opt1_sym(cdr(expr)));
  return(((is_t_integer(x)) && (is_t_integer(y))) ? (integer(x) < integer(y)) : lt_b_7pp(sc, x, y));
}

static bool fb_lt_ts(s7_scheme *sc, s7_pointer expr)
{
  s7_pointer x = t_lookup(sc, cadr(expr), expr);
  s7_pointer y = lookup(sc, opt1_sym(cdr(expr)));
  return(((is_t_integer(x)) && (is_t_integer(y))) ? (integer(x) < integer(y)) : lt_b_7pp(sc, x, y));
}

static bool fb_num_eq_ss(s7_scheme *sc, s7_pointer expr)
{
  s7_pointer x = lookup(sc, cadr(expr));
  s7_pointer y = lookup(sc, opt1_sym(cdr(expr)));
  return(((is_t_integer(x)) && (is_t_integer(y))) ? (integer(x) == integer(y)) : num_eq_b_7pp(sc, x, y));
}

static bool fb_num_eq_s0(s7_scheme *sc, s7_pointer expr)
{
  s7_pointer x = lookup(sc, cadr(expr));
  return((is_t_integer(x)) ? (integer(x) == 0) : num_eq_b_7pp(sc, x, int_zero));
}

static bool fb_num_eq_s0f(s7_scheme *sc, s7_pointer expr)
{
  s7_pointer x = lookup(sc, cadr(expr));
  return((is_t_real(x)) ? (real(x) == 0.0) : num_eq_b_7pp(sc, x, real_zero));
}

static bool fb_gt_tu(s7_scheme *sc, s7_pointer expr)
{
  s7_pointer x = t_lookup(sc, cadr(expr), expr), y = u_lookup(sc, opt1_sym(cdr(expr)), expr);
  return(((is_t_integer(x)) && (is_t_integer(y))) ? (integer(x) > integer(y)) : gt_b_7pp(sc, x, y));
}

static bool fb_gt_ss(s7_scheme *sc, s7_pointer expr)
{
  s7_pointer x = s_lookup(sc, cadr(expr), expr);
  s7_pointer y = s_lookup(sc, opt1_sym(cdr(expr)), expr);
  return(((is_t_integer(x)) && (is_t_integer(y))) ? (integer(x) > integer(y)) : gt_b_7pp(sc, x, y));
}

static bool fb_geq_ss(s7_scheme *sc, s7_pointer expr)
{
  s7_pointer x = s_lookup(sc, cadr(expr), expr);
  s7_pointer y = s_lookup(sc, opt1_sym(cdr(expr)), expr);
  return(((is_t_integer(x)) && (is_t_integer(y))) ? (integer(x) >= integer(y)) : geq_b_7pp(sc, x, y));
}

static bool fb_leq_ss(s7_scheme *sc, s7_pointer expr)
{
  s7_pointer x = s_lookup(sc, cadr(expr), expr);
  s7_pointer y = s_lookup(sc, opt1_sym(cdr(expr)), expr);
  return(((is_t_integer(x)) && (is_t_integer(y))) ? (integer(x) <= integer(y)) : leq_b_7pp(sc, x, y));
}

static bool fb_leq_ti(s7_scheme *sc, s7_pointer expr)
{
  s7_pointer x = t_lookup(sc, cadr(expr), expr);
  if (is_t_integer(x)) return(integer(x) <= integer(opt1_con(cdr(expr))));
  return(g_leq_xi(sc, set_plist_2(sc, x, opt1_con(cdr(expr)))));
}

static bool fb_leq_ui(s7_scheme *sc, s7_pointer expr)
{
  s7_pointer x = u_lookup(sc, cadr(expr), expr);
  if (is_t_integer(x)) return(integer(x) <= integer(opt1_con(cdr(expr))));
  return(g_leq_xi(sc, set_plist_2(sc, x, opt1_con(cdr(expr)))));
}

static s7_pointer fx_to_fb(s7_scheme *sc, s7_function fx) /* eventually parallel arrays? */
{
  if (fx == fx_num_eq_ss) return((s7_pointer)fb_num_eq_ss);
  if (fx == fx_lt_ss) return((s7_pointer)fb_lt_ss);
  if (fx == fx_lt_ts) return((s7_pointer)fb_lt_ts);
  if (fx == fx_gt_ss) return((s7_pointer)fb_gt_ss);
  if (fx == fx_leq_ss) return((s7_pointer)fb_leq_ss);
  if (fx == fx_leq_ti) return((s7_pointer)fb_leq_ti);
  if (fx == fx_leq_ui) return((s7_pointer)fb_leq_ui);
  if (fx == fx_geq_ss) return((s7_pointer)fb_geq_ss);
  if (fx == fx_gt_tu) return((s7_pointer)fb_gt_tu);
  if (fx == fx_num_eq_s0) return((s7_pointer)fb_num_eq_s0);
  if (fx == fx_num_eq_s0f) return((s7_pointer)fb_num_eq_s0f);
  return(NULL);
}

static void fb_annotate(s7_scheme *sc, s7_pointer form, s7_pointer fx_expr, opcode_t op)
{
  s7_pointer bfunc;
  if ((is_fx_treeable(cdr(form))) && (curlet_has_slots(sc))) fx_curlet_tree(sc, cdr(form)); /* and not already treed? just the one expr? */
  bfunc = fx_to_fb(sc, fx_proc(fx_expr));
  if (bfunc)
    {
      set_opt3_any(cdr(form), bfunc);
      pair_set_syntax_op(form, op);
    }
#if 0
  /* fb_annotate additions? [these currently require new "B" ops] */
  else
    {
      fprintf(stderr, "fx: %s %s\n", ((is_pair(fx_expr)) && (is_pair(car(fx_expr)))) ? op_names[optimize_op(car(fx_expr))] : "", display_truncated(fx_expr));
      if (caar(fx_expr) == sc->num_eq_symbol) abort();
      /* [fx_leq_ti] fx_lt_t0 fx_gt_ti fx_num_eq_u0 */
    }
#endif
}

/* when_b cond? do end-test? num_eq_vs|us */


/* ---------------------------------------- for-each ---------------------------------------- */






#define MUTLIM 32 /* was 1000, sets when (in vector-length) to start using a mutated real, rather than make_real during the loop through the vector */



















/* for-each et al remake the local let, but that's only needed if the local let is exported,
 *   and that can only happen through make-closure in various guises and curlet.
 *   owlet captures, but it would require a deliberate error to use it in this context.
 *   c_objects call object_set_let but that requires a prior curlet or sublet.  So we have
 *   sc->capture_let_counter that is incremented every time a let is captured, then
 *   here we save that ctr, call body, on rerun check ctr, if it has not changed we are safe and
 *   can reuse let.  But that reuse assumes no new slots were added (by define etc), because
 *   update_let* only update the symbol_id's they expect, and that can happen even in op_for_each_2.
 */






/* ---------------------------------------- map ---------------------------------------- */


















/* -------------------------------- multiple-values -------------------------------- */

#define stack_top4_op(Sc)             ((opcode_t)T_Op(Sc->stack_end[-5])) /* top4 == top - 4 */
#define stack_top4_args(Sc)           (Sc->stack_end[-6])
/* #define stack_top4_let(Sc)         (Sc->stack_end[-7]) */
/* #define stack_top4_code(Sc)        (Sc->stack_end[-8]) */

void apply_c_rst_no_req_function(s7_scheme *sc);















/* -------------------------------- values -------------------------------- */






/* -------------------------------- list-values -------------------------------- */





/* -------------------------------- apply-values -------------------------------- */

/* (apply values ...) replaces (unquote_splicing ...)
 *   (define-macro (hi a) `(+ 1 ,a) == (list '+ 1 a)
 *   (define-macro (hi a) `(+ 1 ,@a) == (list '+ 1 (apply values a))
 * this is not the same as CL's quasiquote; for example:
 *   [1]> (let ((a 1) (b 2)) `(,a ,@b)) -> '(1 . 2) but in s7 this is an error.
 * also in CL the target of ,@ can apparently be a circular list
 */


/* -------------------------------- quasiquote -------------------------------- */







/* -------------------------------- choosers -------------------------------- */









/* ---------------- *unbound-variable-hook* ---------------- */
#if !DISABLE_AUTOLOAD
static s7_pointer loaded_library(s7_scheme *sc, const char *file)
{
  for (s7_pointer libs = global_value(sc->libraries_symbol); is_pair(libs); libs = cdr(libs))
    if (local_strcmp(file, string_value(caar(libs))))
      return(cdar(libs));
  return(sc->nil);
}
#endif

void pair_set_current_input_location(s7_scheme *sc, s7_pointer p)
{
  if (current_input_port(sc) != sc->standard_input) /* (port_file_number(current_input_port(sc)) > 1) -- maybe 0 is legit? */
    {
      pair_set_location(p, port_location(current_input_port(sc)));
      set_has_location(p);	      /* current_input_port(sc) above can't be nil(?) -- it falls back on stdin now */
    }
}

#define LEVEN_MIN_LEN 2
#define LEVEN_MAX_LEN 23
static int32_t **original_distance;

void init_leven(void)
{
  int32_t i, j;
  original_distance = (int32_t **)malloc((LEVEN_MAX_LEN + 1) * sizeof(int32_t *));
  for (i = 0; i <= LEVEN_MAX_LEN; i++) original_distance[i] = (int32_t *)calloc(LEVEN_MAX_LEN + 1, sizeof(int32_t));
  for (j = 0; j <= LEVEN_MAX_LEN; j++) original_distance[0][j] = j;
  for (i = 0; i <= LEVEN_MAX_LEN; i++) original_distance[i][0] = i;
}

static int32_t levenshtein(s7_scheme *sc, const char *s1, int32_t len1, const char *s2, int32_t len2)
{
  int32_t i, j;
  int32_t mx = (len1 > len2) ? len1 : len2;
  if ((mx > LEVEN_MAX_LEN) || (mx < LEVEN_MIN_LEN)) return(100);
  for (i = 0; i <= mx; i++)
    memcpy((void *)(sc->current_distance[i]), (void *)(original_distance[i]), mx * sizeof(int32_t)); /* TODO: (mx+1?) */
  for (i = 1; i <= len2; i++)
    for (j = 1; j <= len1; j++)
      {
	int32_t c1, c2, c3;
	c1 = sc->current_distance[i][j - 1] + 1;
	c2 = sc->current_distance[i - 1][j] + 1;
	c3 = sc->current_distance[i - 1][j - 1] + ((s2[i - 1] == s1[j - 1]) ? 0 : 1);
	if (c1 > c2) c1 = c2;
	if (c1 > c3) c1 = c3;
	sc->current_distance[i][j] = c1;
      }
  return(sc->current_distance[len2][len1]);
}

static no_return void unbound_variable_error_nr(s7_scheme *sc, s7_pointer sym)
{
  s7_pointer err_code = NULL;
  if ((is_pair(current_code(sc))) && (s7_tree_memq(sc, sym, current_code(sc))))
    err_code = current_code(sc);
  else
    if ((is_pair(sc->code)) && (s7_tree_memq(sc, sym, sc->code)))
      err_code = sc->code;
#if WITH_HISTORY
  else
    {
      s7_pointer p;
      for (p = cdr(sc->cur_code); cdr(p) != sc->cur_code; p = cdr(p));
      if ((is_pair(car(p))) && (s7_tree_memq(sc, sym, car(p)))) err_code = car(p);
    }
#endif

  if (starlet_symbol_id(T_Sym(sym)) != sl_no_field)
    {
      if (err_code)
	error_nr(sc, sc->unbound_variable_symbol,
		 set_elist_4(sc, wrap_string(sc, "unbound variable ~S in ~S, perhaps you meant (*s7* '~S)?", 56), sym, err_code, sym));
      error_nr(sc, sc->unbound_variable_symbol,
	       set_elist_3(sc, wrap_string(sc, "unbound variable ~S, perhaps you meant (*s7* '~S)?", 50), sym, sym));
    }
  /* fprintf(stderr, "%s: %s in %s %" ld64 "\n", __func__, display(sym), (err_code) ? display(err_code) : "no code", (err_code && (has_location(err_code))) ? pair_line_number(err_code) : -1); */
  {
    const s7_int sym_len = symbol_name_length(sym);
    int32_t min_diff = (sym_len == 1) ? 0 : ((sym_len == 2) ? 2 : 3);
    if (min_diff > 0)
      {
	/* check let chain */
	const char *sym_name = symbol_name(sym);
	s7_pointer min_sym = NULL;
	for (s7_pointer let = sc->curlet; let; let = let_outlet(let))
	  for (s7_pointer slot = let_slots(let); is_not_slot_end(slot); slot = next_slot(slot))
	    {
	      const s7_pointer cur_sym = slot_symbol(slot);
	      if (s7_int_abs(sym_len - symbol_name_length(cur_sym)) < 2)
		{
		  int32_t diff = levenshtein(sc, sym_name, sym_len, symbol_name(cur_sym), symbol_name_length(cur_sym));
		  if (sym_name[0] != symbol_name(cur_sym)[0]) diff++;
		  if (diff < min_diff)
		    {
		      min_diff = diff;
		      min_sym = cur_sym;
		    }}}
	/* fprintf(stderr, "min_sym: %s, err_code: %s\n", (min_sym) ? display(min_sym) : "none", display(err_code)); */
	if ((!min_sym) && (err_code) && (is_pair(err_code)) &&
	    (sym == car(err_code)) && (sym_len < 24))     /* don't treat these as common variables */
	  {         /* perhaps also check that the suggested new name actually fits the rest of err_code!: "char -> caar (char #\a)" */
	    /* check main symbols, from t865.scm */
	    #define MAIN_NAMES_SIZE 443
	    static const char *main_names[MAIN_NAMES_SIZE] = {
      "<=", ">=", "do", "gc", "if", "or", "pi", "abs", "and", "ash", "car", "cdr", "cos", "eq?", "exp", "gcd",
        "lcm", "let", "log", "map", "s7-max", "s7-min", "nan", "not", "sin", "sym", "tan", "*s7*", "acos", "asin",
        "assq", "assv", "atan", "caar", "cadr", "case", "cdar", "cddr", "cond", "cons", "copy", "cosh", "else",
        "eqv?", "eval", "exit", "expt", "help", "let*", "let?", "list", "load", "memq", "memv", "nan?", "odd?",
        "read", "set!", "sinh", "sqrt", "tanh", "when", "abort", "acosh", "angle", "apply", "arity", "asinh",
        "assoc", "atanh", "bacro", "begin", "byte?", "caaar", "caadr", "cadar", "caddr", "catch", "cdaar",
        "cdadr", "cddar", "cdddr", "char?", "error", "even?", "fill!", "floor", "goto?", "index", "inlet",
        "list?", "macro", "null?", "owlet", "pair?", "quote", "real?", "s7-round", "sort!", "throw", "unlet",
        "write", "zero?", "append", "bacro*", "bignum", "caaaar", "caaadr", "caadar", "caaddr", "cadaar",
        "cadadr", "caddar", "cadddr", "cdaaar", "cdaadr", "cdadar", "cdaddr", "cddaar", "cddadr", "cdddar",
        "cddddr", "char<?", "char=?", "char>?", "curlet", "cutlet", "define", "equal?", "exact?", "float?",
        "format", "gensym", "getenv", "lambda", "length", "letrec", "logand", "logior", "lognot", "logxor",
        "macro*", "macro?", "member", "s7-modulo", "outlet", "random", "setter", "string", "sublet", "symbol",
        "system", "unless", "values", "varlet", "vector", "bignum?", "call/cc", "s7-ceiling", "char<=?",
        "char>=?", "complex", "define*", "display", "funclet", "gensym?", "iterate", "lambda*", "let-ref",
        "letrec*", "logbit?", "newline", "number?", "openlet", "provide", "require", "reverse", "rootlet",
        "string?", "symbol?", "syntax?", "type-of", "unquote", "vector?", "boolean?", "complex?", "coverlet",
        "defined?", "dilambda", "for-each", "funclet?", "inexact?", "integer?", "keyword?", "let-set!",
        "list-ref", "openlet?", "quotient", "reverse!", "set-car!", "set-cdr!", "string<?", "string=?",
        "string>?", "s7-truncate", "with-let", "aritable?", "c-object?", "c-pointer", "constant?", "dilambda?",
        "hash-code", "imag-part", "infinite?", "iterator?", "let->list",
        "list-set!", "list-tail", "magnitude", "make-hook", "make-list", "negative?", "numerator", "peek-char",
        "port-file", "positive?", "provided?", "rational?", "read-byte", "read-char", "read-line", "real-part",
        "remainder", "sequence?", "signature", "string<=?", "string>=?", "substring", "subvector",
        "*function*", "c-pointer?", "directory?", "file-mtime", "hash-table",
        "immutable!", "immutable?", "int-vector", "make-polar", "procedure?", "profile-in", "quasiquote",
        "stacktrace", "string-ref", "subvector?", "tree-count", "tree-memq?", "undefined?", "vector-ref", "write-byte",
        "write-char", "byte-vector", "char-ready?", "char-upcase", "cond-expand", "delete-file", "denominator",
        "eof-object?", "equivalent?", "eval-string", "hash-table?", "input-port?", "int-vector?",
        "list-values", "macroexpand", "make-string", "make-vector", "nan-payload", "object->let",
        "port-string", "rationalize", "read-string", "reader-cond", "string-copy", "string-set!",
        "tree-leaves", "vector-rank", "vector-set!",
        "with-baffle", "apply-values", "byte-vector?", "c-object-let", "define-bacro", "define-macro",
        "dynamic-wind", "file-exists?", "float-vector", "list->string", "list->vector", "output-port?",
        "port-closed?", "proper-list?", "random-state", "string->list",
        "string-fill!", "symbol-table", "tree-cyclic?", "tree-member?", "unspecified?", "vector->list", "vector-fill!",
        "vector-typer", "write-string", "c-object-type", "char->integer", "char-downcase", "char-numeric?",
        "char-position", "continuation?", "define-bacro*", "define-macro*", "documentation", "float-vector?",
        "integer->char", "make-iterator", "pair-filename", "port-filename", "port-position", "random-state?",
        "string-append", "string-length", "symbol->value", "tree-set-memq", "vector-append",
        "vector-length", "c-pointer-info", "c-pointer-type", "call-with-exit", "complex-vector",
        "dynamic-unwind", "emergency-exit", "exact->inexact", "hash-table-ref", "hook-functions",
        "inexact->exact", "int-vector-ref", "integer-length", "number->string", "object->string",
        "string->number", "string->symbol", "symbol->string", "byte-vector-ref", "c-pointer->list",
        "c-pointer-weak1", "c-pointer-weak2", "complex-vector?", "define-constant", "directory->list",
        "int-vector-set!", "keyword->symbol", "let-temporarily", "make-int-vector", "open-input-file",
        "string->keyword", "string-position", "symbol->keyword", "weak-hash-table",
        "byte-vector-set!", "call-with-values", "char-alphabetic?", "char-upper-case?", "char-whitespace?",
        "close-input-port", "cyclic-sequences", "define-expansion", "float-vector-ref", "iterator-at-end?",
        "make-byte-vector", "make-rectangular", "open-output-file", "pair-line-number", "port-line-number",
        "procedure-source", "subvector-vector", "vector-dimension", "weak-hash-table?", "close-output-port",
        "define-expansion*", "float-vector-set!", "flush-output-port", "get-output-string",
        "iterator-sequence", "make-float-vector", "open-input-string", "procedure-arglist",
        "vector-dimensions", "complex-vector-ref", "current-error-port", "current-input-port",
        "hash-table-entries", "open-output-string", "random-state->list", "s7-hash-table-set!",
        "s7-make-hash-table", "substring-uncopied", "subvector-position", "byte-vector->string",
        "complex-vector-set!", "current-output-port", "make-complex-vector", "multiple-value-bind",
        "open-input-function", "string->byte-vector", "with-output-to-file", "call-with-input-file",
        "hash-table-key-typer", "integer-decode-float", "make-weak-hash-table", "open-output-function",
        "symbol-initial-value", "with-input-from-file", "call-with-output-file", "symbol->dynamic-value",
        "with-output-to-string", "call-with-input-string", "hash-table-value-typer", "set-current-error-port",
        "set-current-input-port", "with-input-from-string", "call-with-output-string",
        "set-current-output-port"
      };

	    static const int32_t main_names_index[LEVEN_MAX_LEN] = {0, 7, 27, 62, 103, 156, 184, 206, 243, 265, 296, 321, 344, 361,
							 378, 397, 407, 417, 425, 432, 435, 440, 442}; /* 443==NULL, 7858 - 3576 bytes */
	    const int32_t start = main_names_index[sym_len - 2], end = main_names_index[sym_len - 1];
#if 0
	    { /* if above list changed, this might help: */
	      const char *starts[22] = {"<=", "cos", "acos", "error", "define", "letrec*", "quotient", "substring",
					"int-vector", "object->let", "float-vector", "string-append",
					"hook-functions", "c-pointer-weak2", "iterator-at-end?", "open-input-string",
					"open-output-string", "string->byte-vector", "with-input-from-file",
					"with-output-to-string", "set-current-error-port", "set-current-output-port"};
	      fprintf(stderr, "starts[22] = {");
	      for (int32_t i = 0; i < 22; i++)
		for (int32_t j = 0; j < MAIN_NAMES_SIZE; j++)
		  if (strcmp(main_names[j], starts[i]) == 0)
		    {
		      fprintf(stderr, "%d, ", j);
		      break;
		    }}
	    for (int32_t i = 0; i < LEVEN_MAX_LEN; i++) fprintf(stderr, "%s\n", main_names[main_names_index[i]]);
#endif
	    for (int32_t i = start; i < end; i++)
	      {
		/* main_names has only 430 entries but main_names_index is sized
		   for 443, so the length-20..23 buckets run into trailing NULL
		   slots; skip NULLs to avoid dereferencing them in levenshtein. */
		if (main_names[i] == NULL) continue;
		int32_t diff = levenshtein(sc, sym_name, sym_len, main_names[i], sym_len) + 1; /* perhaps same but i+/-1 as well */
		if (sym_name[0] != main_names[i][0]) diff++;
		if (diff < min_diff)
		  {
		    min_diff = diff;
		    min_sym = make_symbol(sc, main_names[i], sym_len);
		  }}}
	if (min_sym)
	  {
	    if (err_code)
	      error_nr(sc, sc->unbound_variable_symbol, set_elist_4(sc, wrap_string(sc, "unbound variable ~S in ~S, perhaps ~S?", 38), sym, err_code, min_sym));
	    error_nr(sc, sc->unbound_variable_symbol, set_elist_3(sc, wrap_string(sc, "unbound variable ~S, perhaps ~S?", 32), sym, min_sym));
	  }}}

  if (err_code) /* these cases look ok */
    error_nr(sc, sc->unbound_variable_symbol, set_elist_3(sc, wrap_string(sc, "unbound variable ~S in ~S", 25), sym, err_code));
  if ((symbol_name(sym)[symbol_name_length(sym) - 1] == ',') &&
      (lookup_unexamined(sc, make_symbol(sc, symbol_name(sym), symbol_name_length(sym) - 1))))
    error_nr(sc, sc->unbound_variable_symbol, set_elist_2(sc, wrap_string(sc, "unbound variable ~S (perhaps a stray comma?)", 44), sym));
  error_nr(sc, sc->unbound_variable_symbol, set_elist_2(sc, wrap_string(sc, "unbound variable ~S", 19), sym));
}

static s7_pointer check_autoload_and_error_hook(s7_scheme *sc, s7_pointer sym)
{
  /* this always occurs in a context where we're trying to find anything, so I'll move a couple of those checks here */
  if ((sc->curlet != sc->nil) &&
      (has_let_ref_fallback(sc->curlet))) /* an experiment -- see s7test (with-let *db* (+ int32_t (length str))) */
    return(call_let_ref_fallback(sc, sc->curlet, sym));
  /* but if the thing we want to hit this fallback happens to exist at a higher level, oops... */

  if (sym == sc->unquote_symbol)
    syntax_error_nr(sc, "unquote (',') occurred outside quasiquote: ~S", 45, current_code(sc));

  if (safe_strcmp(symbol_name(sym), "|#"))
    read_error_nr(sc, "unmatched |#");

  /* check *autoload*, autoload_names, then *unbound-variable-hook* */
  if ((sc->autoload_names) ||
      (is_hash_table(sc->autoload_table)) ||
      ((is_procedure(sc->unbound_variable_hook)) &&
       (hook_has_functions(sc->unbound_variable_hook))))
    {
      s7_pointer cur_code = current_code(sc);
      const s7_pointer value = sc->value;
      const s7_pointer code = sc->code;
      const s7_pointer current_let = sc->curlet;
      /* sc->args and sc->code are pushed on the stack by s7_call, then
       *   restored by eval, so they are normally protected, but sc->value and current_code(sc) are
       *   not protected.  We need current_code(sc) so that the possible eventual error
       *   call can tell where the error occurred, and we need sc->value because it might
       *   be awaiting addition to sc->args in e.g. OP_EVAL_ARGS5, and then be clobbered
       *   by the hook function.  (+ 1 asdf) will end up evaluating (+ asdf asdf) if sc->value
       *   is not protected.  We also need to save/restore sc->curlet in case s7_load is called.
       */
      const s7_pointer args = (sc->args) ? sc->args : sc->nil;
      s7_pointer result = sc->undefined;
      sc->temp9 = cur_code;
      sc->temp7 = cons_unchecked(sc, current_let, cons_unchecked(sc, code,    /* perhaps elist_7 except we use elist_3 above? */
                    cons_unchecked(sc, args, list_2(sc, value, cur_code))));  /* not s7_list (debugger checks) */
      sc->temp9 = sc->unused;
      if (!is_pair(cur_code))
	{
	  /* isolated typo perhaps -- no pair to hold the position info, so make one. current_code(sc) is GC-protected, so this should be safe */
	  cur_code = list_1(sc, sym);     /* the error will say "(sym)" which is not too misleading */
	  pair_set_current_input_location(sc, cur_code);
	}
#if !DISABLE_AUTOLOAD
      if ((sc->is_autoloading) &&
	  (sc->autoload_names)) /* created by s7_autoload_set_names which requires alphabetization by the caller (e.g. snd-xref.c) */
	{
	  bool loaded = false;
	  const char *file = find_autoload_name(sc, sym, &loaded, true);
	  if ((file) && (!loaded))
	    {
	      /* if we've already loaded this file, we can get the library (let) from a table [(file lib) ...]
	       * here it was possible to get caught in a loop:
	       *   change file, reload, unbound var seen, check autoload, it says "load file"... (where file does not get added to *libraries*)
	       *   so the "loaded" arg tries to catch such cases
	       */
	      s7_pointer let = loaded_library(sc, file);
	      if ((!let) || (!is_let(let)))
		{
		  if (hook_has_functions(sc->autoload_hook))
		    s7_apply_function(sc, sc->autoload_hook, set_plist_2(sc, sym, s7_make_string(sc, file)));
		  let = s7_load(sc, file);         /* s7_load can return NULL */
		}
	      result = s7_symbol_value(sc, sym); /* calls lookup, does not trigger unbound_variable search */
	      if ((result == sc->undefined) && (let) && (is_let(let)))
		{
		  /* the current_let refs here are trying to handle local autoloads, but that is problematic -- we'd need to
		   *   save the autoload curlet when autoload is called, and hope the current reference can still access that let?
		   *   but if the same symbol is autloaded in several lets, we are in trouble, and how to handle a function that
		   *   has an autoload?  I think I'll just assume rootlet, even though that is not very elegant.  Actually in the
		   *   libgsl case, we're trying to export a name from *libgsl* -- should that be done with define rather than autoload?
		   */
		  result = let_ref_p_pp(sc, let, sym);  /* add '(sym . result) to current_let (was sc->nil, s7_load can set sc->curlet to sc->nil) */
		  if (result != sc->undefined)
		    s7_define(sc, sc->rootlet, sym, result);
		}}}
#endif
      if (result == sc->undefined)
	{
#if !DISABLE_AUTOLOAD
	  /* check the *autoload* hash table */
	  if ((sc->is_autoloading) &&
	      (is_hash_table(sc->autoload_table)))
	    {
	      /* it was possible to get in a loop here: missing paren in x.scm, checks last symbol, sees
	       *   autoload sym -> x.scm, loads x.scm, missing paren...
	       */
	      const s7_pointer val = s7_hash_table_ref(sc, sc->autoload_table, sym);
	      s7_pointer let = NULL;
	      if (is_string(val))       /* val should be a filename. *load-path* is searched if necessary */
		{
		  if (hook_has_functions(sc->autoload_hook))
		    s7_apply_function(sc, sc->autoload_hook, set_plist_2(sc, sym, val));
		  let = s7_load(sc, string_value(val));
		}
	      else
		if (is_closure(val))   /* val should be a function of one argument, the current (calling) environment */
		  {
		    if (hook_has_functions(sc->autoload_hook))
		      s7_apply_function(sc, sc->autoload_hook, set_plist_2(sc, sym, val));
		    let = s7_call(sc, val, set_ulist_1(sc, sc->curlet, sc->nil));
		  }
	      result = s7_symbol_value(sc, sym);                       /* calls lookup, does not trigger unbound_variable search */
	      if ((result == sc->undefined) && (let) && (is_let(let))) /* added 31-Mar-23 to match sc->autoload_names case above */
		{
		  result = let_ref_p_pp(sc, let, sym);
		  if (result != sc->undefined)
		    s7_define(sc, sc->rootlet, sym, result); /* as above, was sc->nil -- s7_load above can set sc->curlet to sc->nil */
		}}
#endif
	  /* check *unbound-variable-hook* */
	  if ((result == sc->undefined) &&
	      (is_procedure(sc->unbound_variable_hook)) &&
	      (hook_has_functions(sc->unbound_variable_hook)))
	    {
	      /* (let () (set! (hook-functions *unbound-variable-hook*) (list (lambda (v) _asdf_))) _asdf_) */
	      const s7_pointer old_hook = sc->unbound_variable_hook;
	      const bool old_history_enabled = s7_set_history_enabled(sc, false);
	      gc_protect_via_stack(sc, old_hook);
	      sc->unbound_variable_hook = sc->nil;
	      result = s7_call(sc, old_hook, set_plist_1(sc, sym)); /* not s7_apply_function */
	      if (result == sc->unspecified) result = sc->undefined;
	      sc->unbound_variable_hook = old_hook;
	      s7_set_history_enabled(sc, old_history_enabled);
	      unstack_gc_protect(sc);
	    }}
      sc->value = T_Ext(value);
      sc->args = T_Pos(args); /* can be #<unused> or #<counter>! */
      sc->code = code;
      set_curlet(sc, current_let);
      sc->temp7 = sc->unused;
      return(result);
    }
  return(sc->undefined);
}

s7_pointer unbound_variable(s7_scheme *sc, s7_pointer sym)
{
  s7_pointer result = check_autoload_and_error_hook(sc, sym);
  if (result != sc->undefined) return(result);
  unbound_variable_error_nr(sc, sym);
  return(sc->unbound_variable_symbol);
}

#define choose_c_function(Sc, Expr, Func, Args) set_class_and_fn_proc(Expr, c_function_chooser(Func)(Sc, Func, Args, Expr))

void fx_annotate_arg(s7_scheme *sc, s7_pointer arg, s7_pointer let_or_list)
{
#if S7_DEBUGGING
  s7_function fx;
  if (has_fx(arg)) return;
  fx = fx_choose(sc, arg, let_or_list, (is_list(let_or_list)) ? pair_symbol_is_safe : let_symbol_is_safe);
  if (fx) set_fx_direct(arg, fx);
  /* else fprintf(stderr, "%s[%d]: no fx for %s in %s\n", __func__, __LINE__, display(arg), display(let_or_list)); */
#else
  if (has_fx(arg)) return;
  set_fx(arg, fx_choose(sc, arg, let_or_list, (is_list(let_or_list)) ? pair_symbol_is_safe : let_symbol_is_safe));
#endif
}

void fx_annotate_args(s7_scheme *sc, s7_pointer args, s7_pointer let_or_list)
{
  for (s7_pointer p = args; is_pair(p); p = cdr(p))
#if S7_DEBUGGING
    fx_annotate_arg(sc, p, let_or_list); /* checks has_fx */
#else
    if (!has_fx(p))
      set_fx(p, fx_choose(sc, p, let_or_list, (is_list(let_or_list)) ? pair_symbol_is_safe : let_symbol_is_safe));
#endif
}





static bool arg_findable(s7_scheme *sc, s7_pointer arg1, s7_pointer let_or_list)
{
  if (pair_symbol_is_safe(sc, arg1, let_or_list)) return(true); /* includes global_slot check */
  return((!sc->in_with_let) &&
	 (is_bound_symbol(sc, arg1)));
}









static inline s7_pointer find_uncomplicated_symbol(s7_scheme *sc, s7_pointer symbol, s7_pointer symbols)
{
  if ((symbol_is_in_big_symbol_set(sc, symbol)) &&
      (direct_memq(symbol, symbols)))   /* it's probably a local variable reference */
    return(sc->nil);
  /* ((!symbol_is_in_big_symbol_set(sc, symbol)) && (direct_memq(symbol, symbols))) can happen if there's an intervening lambda:
   *   (let loop () (with-let (for-each (lambda (a) a) (list))) (loop))
   * misses 'loop (it's not in big_symbol_set when recursive call is encountered) -- tricky to fix
   */
  if (is_defined_global(symbol))
    return(global_slot(symbol));
  /* see 59108 (OP_DEFINE_* in optimize_syntax) -- keyword version of name is used if a definition is
   *   contingent on some run-time decision, so we're looking here for local defines that might not happen.
   *   s7test.scm has a test case using acos.
   */
  if ((has_keyword(symbol)) &&
      (symbol_is_in_big_symbol_set(sc, symbol_to_keyword(sc, symbol))))
    return(sc->nil);
  {
    s7_pointer let = sc->curlet;
    s7_int id = symbol_id(symbol);
    for (; let_id(let) > id; let = let_outlet(let));
    for (; let; let = let_outlet(let))
      {
	if (let_id(let) == id) return(local_slot(symbol));
	for (s7_pointer slot = let_slots(let); is_not_slot_end(slot); slot = next_slot(slot))
	  if (slot_symbol(slot) == symbol)
	    return(slot);
      }}
  return(global_slot(symbol)); /* it's no longer global perhaps (local definition now inaccessible) */
}







static bool walk_fxable(s7_scheme *sc, s7_pointer tree)
{
  for (s7_pointer p = cdr(tree); is_pair(p); p = cdr(p))
    {
      s7_pointer q = car(p);
      if ((is_pair(q)) &&
	  (is_optimized(q)))
	{
	  opcode_t op = optimize_op(q);
	  if (is_safe_c_op(op)) return(true);
	  if ((op >= OP_TC_AND_A_OR_A_LA) ||
	      ((op >= OP_THUNK) && (op < OP_BEGIN)) ||
	      (!walk_fxable(sc, q)))
	    return(false);
	}}
  return(true);
}

bool is_safe_fxable(s7_scheme *sc, s7_pointer p)
{
  if (!is_pair(p)) return(true);
  if (is_optimized(p))
    {
      if ((fx_function[optimize_op(p)]) &&
	  (walk_fxable(sc, (p))))
	return(true);
    }
  if (is_proper_quote(sc, p)) return(true);
  if ((S7_DEBUGGING) && (is_optimized(p)) && (fx_function[optimize_op(p)]))
    fprintf(stderr, "%s[%d]: omit %s: %s\n", __func__, __LINE__, op_names[optimize_op(p)], display(p));
  return(false);
}


























int32_t check_lambda(s7_scheme *sc, s7_pointer form, bool optl);










static bool vars_syntax_ok(s7_pointer vars)
{
  for (s7_pointer p = vars; is_pair(p); p = cdr(p))
    {
      const s7_pointer var = car(p);
      if ((!is_pair(var)) ||
	  (!is_normal_symbol(car(var))) ||
	  (!is_pair(cdr(var))) ||
	  (is_pair(cddr(var))))
	return(false);
    }
  return(true);
}

opt_t optimize_expression(s7_scheme *sc, s7_pointer expr, int32_t hop, s7_pointer let_or_list, bool export_ok);

static bool vars_opt_ok(s7_scheme *sc, s7_pointer vars, int32_t hop, s7_pointer let_or_list)
{
  for (s7_pointer p = vars; is_pair(p); p = cdr(p))
    {
      const s7_pointer init = cadar(p);
      const s7_pointer var = caar(p);  /* (define (f) (let ((+ -)) (with-let (curlet) (#_integer? (+))))) (f) */
      if ((initial_value_is_defined(sc, var)) &&  /* is_normal_symbol is checked above in vars_syntax_ok */
	  (is_slot(global_slot(var))) && (is_c_function(global_value(var))))
	{ /* this is ridiculous. vars_opt_ok needs to be smarter! */
	  return(false);
	}
      if ((is_pair(init)) &&
	  (!is_checked(init)) &&
	  (optimize_expression(sc, init, hop, let_or_list, false) == opt_oops))
	return(false);
    }
  return(true);
}

void cleanup_big_symbol_set(s7_scheme *sc, s7_pointer orig_e, s7_pointer var_list)
{
  for (s7_pointer p = var_list; ((is_pair(p)) && (p != orig_e)); p = cdr(p))
    {
      s7_pointer sym = car(p);
      if (is_symbol(sym))
	{
	  if (symbol_shadows(sym) > 0)
	    symbol_shadows(sym)--;
	  else set_big_symbol_tag(sym, 0);
	}}
}

static opt_t optimize_syntax(s7_scheme *sc, s7_pointer expr, s7_pointer func, int32_t hop, s7_pointer let_or_list, bool export_ok)
{
  const opcode_t op = syntax_opcode(func);
  s7_pointer body = cdr(expr), vars;
  const s7_pointer init_let_or_list = let_or_list;
  bool body_export_ok = true;
  if (SHOW_EVAL_OPS) fprintf(stderr, "  %s[%d]: expr: %s, func: %s, let_or_list: %s, op: %s, hop: %d, export_ok: %d\n", __func__, __LINE__,
			     display_truncated(expr), display(func), display(let_or_list), op_names[op], hop, export_ok);
  sc->w = let_or_list;
  switch (op)
    {
    case OP_QUOTE:
    case OP_MACROEXPAND:
      if (is_proper_list_1(sc, body))
	{
	  cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
	  return(opt_bad);
	}
      return(opt_oops);

    case OP_LET: case OP_LETREC:
    case OP_LET_STAR: case OP_LETREC_STAR:
      if (is_symbol(cadr(expr)))
	{
	  if (!is_pair(cddr(expr))) /* (let name . x) */
	    {
	      cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
	      return(opt_bad);
	    }
	  vars = caddr(expr);
	  if (!is_list(vars)) return(opt_oops);
	  body = cdddr(expr);
	}
      else
	{
	  vars = cadr(expr);
	  body = cddr(expr);
	  if (is_null(vars))
	    let_or_list = cons(sc, sc->nil, let_or_list); /* () in let_or_list = empty let */
	  else
	    if (!is_pair(vars))
	      return(opt_oops);
	}
      if (!is_pair(body)) return(opt_oops);

      if (!vars_syntax_ok(vars))
	return(opt_oops);

      if ((op == OP_LETREC) || (op == OP_LETREC_STAR))
	{
	  let_or_list = collect_variables(sc, vars, let_or_list);
	  if (!vars_opt_ok(sc, vars, hop, let_or_list))
	    return(opt_oops);
	}
      else
	if (op == OP_LET)
	  {
	    if (!vars_opt_ok(sc, vars, hop, let_or_list))
	      return(opt_oops);
	    let_or_list = collect_variables(sc, vars, let_or_list);
	  }
	else
	  for (s7_pointer p = vars; is_pair(p); p = cdr(p))
	    {
	      s7_pointer var = car(p);
	      if ((is_pair(cadr(var))) &&
		  (!is_checked(cadr(var))) &&
		  (optimize_expression(sc, cadr(var), hop, let_or_list, false) == opt_oops))
		return(opt_oops);
	      let_or_list = cons(sc, add_symbol_to_big_symbol_set(sc, car(var)), let_or_list);
	      sc->w = let_or_list;
	    }
      if (is_symbol(cadr(expr)))
	{
	  let_or_list = cons(sc, add_symbol_to_big_symbol_set(sc, cadr(expr)), let_or_list);
	  sc->w = let_or_list;
	}
      break;

    case OP_LET_TEMPORARILY:
      vars = cadr(expr);
      if (!is_list(vars)) return(opt_oops);
      body = cddr(expr);
      for (s7_pointer p = vars; is_pair(p); p = cdr(p))
	{
	  s7_pointer var = car(vars);
	  if ((is_pair(var)) &&
	      (is_pair(cdr(var))) &&
	      (is_pair(cadr(var))) &&
	      (!is_checked(cadr(var))) &&
	      (optimize_expression(sc, cadr(var), hop, let_or_list, false) == opt_oops))
	    return(opt_oops);
	}
      /* let_or_list = cons(sc, sc->nil, let_or_list); */ /* !? currently let-temporarily does not make a new let, so it is like begin? */
      body_export_ok = export_ok;     /* (list x (let-temporarily () (define x 0))) just as in begin */
      break;

    case OP_DO:
      vars = cadr(expr);
      if (is_null(vars))
	let_or_list = cons(sc, sc->nil, let_or_list);
      else
	if (!is_pair(vars))
	  return(opt_oops);
      body = cddr(expr);

      for (s7_pointer p = vars; is_pair(p); p = cdr(p))
	{
	  const s7_pointer var = car(p);
	  if ((!is_pair(var)) ||
	      (!is_symbol(car(var))) ||
	      (!is_pair(cdr(var))))
	    return(opt_oops);
	  if ((is_pair(cadr(var))) &&
	      (!is_checked(cadr(var))) &&
	      (optimize_expression(sc, cadr(var), hop, let_or_list, false) == opt_oops)) /* the init field -- locals are not defined yet */
	    return(opt_oops);
	}
      let_or_list = collect_variables(sc, vars, let_or_list);
      for (s7_pointer p = vars; is_pair(p); p = cdr(p))
	{
	  const s7_pointer var = cddar(p);
	  if ((is_pair(var)) &&
	      (is_pair(car(var))) &&
	      (!is_checked(car(var))) &&
	      (optimize_expression(sc, car(var), hop, let_or_list, false) == opt_oops)) /* the step field -- locals are defined */
	    return(opt_oops);
	}
      break;

    case OP_BEGIN:
      body_export_ok = export_ok; /* (list x (begin (define x 0))) */
      break;

    case OP_WITH_BAFFLE:
      let_or_list = cons(sc, sc->nil, let_or_list);
      break;

    case OP_DEFINE_BACRO: case OP_DEFINE_BACRO_STAR:
    case OP_BACRO:  case OP_BACRO_STAR:
      cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
      return(opt_bad);

    case OP_DEFINE_MACRO:    case OP_DEFINE_MACRO_STAR:
    case OP_DEFINE_CONSTANT: case OP_DEFINE_EXPANSION: case OP_DEFINE_EXPANSION_STAR:
    case OP_DEFINE:          case OP_DEFINE_STAR:
      /* define adds a name to the incoming let (let_or_list), the added name is inserted into let_or_list after the first, so the caller
       *   can flush added symbols by maintaining its own pointer into the list if blockers set the car.
       * the list is used both to see local symbols and to catch "complicated" functions (find_uncomplicated_symbol).
       * In cases like (if expr (define...)) we can't tell at this level whether the define takes place, so
       *   its name should not be in "let_or_list", but it needs to be marked for find_uncomplicated_symbol in a way
       *   that can be distinguished from members of "let_or_list".  So in that (rare) case, we use the associated keyword.
       *   Then find_uncomplicated_symbol can use has_keyword to tell if the keyword search is needed.
       * export_ok is trying to protect against optimizing (list x (define x 0)) as op_safe_c_sp and all related cases
       * define et al here can be #_define, not the symbol 'define
       */
      vars = cadr(expr);
      body = cddr(expr);
      if (is_pair(vars))
	{
	  if ((export_ok) &&
	      (is_symbol(car(vars))))
	    {
	      add_symbol_to_big_symbol_set(sc, car(vars));
	      if ((is_pair(let_or_list)) && (car(let_or_list) != sc->if_keyword))
		set_cdr(let_or_list, cons(sc, car(vars), cdr(let_or_list))); /* export it */
	      else let_or_list = cons(sc, car(vars), let_or_list);
	    }
	  let_or_list = collect_parameters(sc, cdr(vars), let_or_list);
	  body_export_ok = export_ok;
	}
      else /* vars must be a symbol */
	{
	  if (!is_symbol(vars)) return(opt_oops); /* (define 1 2) */

	  /* actually if this is defining a function, the name should probably be included in the local let
	   *   but that's next-to-impossible to guarantee unless it's (define x (lambda...)) of course.
	   */
	  if (initial_value_is_defined(sc, vars))
	    {
	      if ((SHOW_EVAL_OPS) && (!is_maybe_shadowed(vars))) fprintf(stderr, "  %s set maybe shadowed\n", display(vars));
	      set_is_maybe_shadowed(vars);
	    }
	  sc->temp7 = let_or_list;
	  for (s7_pointer p = body; is_pair(p); p = cdr(p))
	    if ((is_pair(car(p))) &&
		(!is_checked(car(p))) && /* ((full_type(p) & (TYPE_MASK | T_CHECKED)) == T_PAIR) is not faster */
		(optimize_expression(sc, car(p), hop, let_or_list, false) == opt_oops)) /* "body" here is not body in terms of export_ok */
	      {
		sc->temp7 = sc->unused;
		return(opt_oops);
	      }
	  sc->temp7 = sc->unused;
	  if (export_ok)
	    {
	      if ((is_pair(let_or_list)) && (car(let_or_list) != sc->if_keyword))
		set_cdr(let_or_list, cons(sc, vars, cdr(let_or_list)));     /* export it */
	      cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
	    }
	  return(opt_bad);
	}
      break;

    case OP_LAMBDA: case OP_LAMBDA_STAR:
    case OP_MACRO:  case OP_MACRO_STAR:
      vars = cadr(expr);
      if (is_null(vars))
	let_or_list = cons(sc, sc->nil, let_or_list);
      else
	if ((!is_pair(vars)) && (!is_symbol(vars)))
	  return(opt_oops);
      let_or_list = collect_parameters(sc, vars, let_or_list);
      body = cddr(expr);
      break;

    case OP_SET:
      if ((is_pair(cadr(expr))) && (caadr(expr) == sc->outlet_symbol))
	return(opt_oops);
      if (!is_pair(cddr(expr)))
	return(opt_oops);
      if ((is_pair(cadr(expr))) &&
	  (!is_checked(cadr(expr))))
	{
	  const bool old_in_with_let = sc->in_with_let;
	  set_checked(cadr(expr));
	  if (caadr(expr) == sc->with_let_symbol) sc->in_with_let = true;
	  for (s7_pointer lp = cdadr(expr); is_pair(lp); lp = cdr(lp))
	    if ((is_pair(car(lp))) &&
		(!is_checked(car(lp))) &&
		(optimize_expression(sc, car(lp), hop, let_or_list, body_export_ok) == opt_oops))
	      {
		sc->in_with_let = old_in_with_let;
		return(opt_oops);
	      }
	  sc->in_with_let = old_in_with_let;
	}
      if ((is_pair(caddr(expr))) &&
	  (!is_checked(caddr(expr))) &&
	  (optimize_expression(sc, caddr(expr), hop, let_or_list, body_export_ok) == opt_oops))
	return(opt_oops);

      if ((is_pair(cadr(expr))) && (caadr(expr) == sc->starlet_symbol))
	{
	  cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
	  return(opt_ok);
	}
      cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
      return(opt_bad);

    case OP_WITH_LET:
      /* we usually can't trust anything here, so hop ought to be off.  For example,
       *   (define (hi) (let ((e (sublet (curlet) :abs (lambda (a) (- a 1))))) (with-let e (abs -1))))
       * returns 1 if hop is 1, but -2 otherwise.  (with-let (unlet)...) is safe however.
       */
      {
	const bool old_with_let = sc->in_with_let;
	sc->temp9 = let_or_list;
	clear_big_symbol_set(sc);
	sc->in_with_let = (old_with_let) || (!is_pair(body)) || (!is_pair(car(body))) ||
	                  ((caar(body) != sc->unlet_symbol) && /* (caar(body) != sc->rootlet_symbol) && */ (caar(body) != sc->curlet_symbol));
	/* not rootlet here: (let ((i 0)) (_rd3_ (with-let (rootlet) ((null? i) i)))) */
	for (s7_pointer p = body; is_pair(p); p = cdr(p))
	  if ((is_pair(car(p))) &&
	      (!is_checked(car(p))) &&
	      (optimize_expression(sc, car(p), 0, sc->nil, body_export_ok) == opt_oops))
	    {
	      sc->in_with_let = old_with_let;
	      sc->temp9 = sc->unused;
	      return(opt_oops);
	    }
	sc->in_with_let = old_with_let;
	cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
	sc->temp9 = sc->unused;
	return(opt_bad);
      }

    case OP_CASE:
      if ((is_pair(cadr(expr))) &&
	  (!is_checked(cadr(expr))) &&
	  (optimize_expression(sc, cadr(expr), hop, let_or_list, false) == opt_oops))
	return(opt_oops);
      for (s7_pointer p = cddr(expr); is_pair(p); p = cdr(p))
	if ((is_pair(car(p))) &&
	    (is_pair(cdar(p))))
	  for (s7_pointer rst = cdar(p); is_pair(rst); rst = cdr(rst))
	    if ((is_pair(car(rst))) &&
		(!is_checked(car(rst))) &&
		(optimize_expression(sc, car(rst), hop, let_or_list, false) == opt_oops))
	      return(opt_oops);
      cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
      return(opt_bad);

    case OP_COND: /* split opt is necessary: (cond (lambda (x) ...)) */
      for (s7_pointer p = cdr(expr); is_pair(p); p = cdr(p))
	if (is_pair(car(p)))
	  {
	    const s7_pointer test = caar(p);
	    let_or_list = cons(sc, sc->if_keyword, let_or_list);  /* I think this is a marker in case define is encountered? (see above) */
	    if ((is_pair(test)) &&
		(!is_checked(test)) &&
		(optimize_expression(sc, test, hop, let_or_list, false) == opt_oops))
	      return(opt_oops);
	    for (s7_pointer rst = cdar(p); is_pair(rst); rst = cdr(rst))
	      if ((is_pair(car(rst))) &&
		  (!is_checked(car(rst))) &&
		  (optimize_expression(sc, car(rst), hop, let_or_list, false) == opt_oops))
		return(opt_oops);
	  }
      {
	s7_pointer p;
	for (p = cdr(expr); is_pair(p); p = cdr(p))
	  {
	    s7_pointer q;
	    if ((!is_pair(car(p))) || (!is_fxable(sc, caar(p))))
	      break;
	    if (!is_pair(cdar(p)))
	      break;
	    for (q = cdar(p); is_pair(q); q = cdr(q))
	      if ((car(q) == sc->feed_to_symbol) || (!is_fxable(sc, car(q))))
		break;
	    if (!is_null(q)) break;
	  }
	if (!is_null(p)) {cleanup_big_symbol_set(sc, init_let_or_list, let_or_list); return(opt_bad);}
	set_safe_optimize_op(expr, OP_COND_NA_NA);
      }
      for (s7_pointer p = cdr(expr); is_pair(p); p = cdr(p))
	{
	  set_fx_direct(car(p), fx_choose(sc, car(p), let_or_list, pair_symbol_is_safe));
	  for (s7_pointer q = cdar(p); is_pair(q); q = cdr(q))
	    set_fx_direct(q, fx_choose(sc, q, let_or_list, pair_symbol_is_safe));
	}
      cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
      return(opt_ok);

    case OP_IF: case OP_WHEN: case OP_UNLESS:
      if ((!is_pair(cdr(expr))) || (!is_pair(cddr(expr))))
	return(opt_oops);
    case OP_OR: case OP_AND:
      let_or_list = cons(sc, sc->if_keyword, let_or_list);
      break;

    default: break;
    }

  sc->temp7 = let_or_list;
  for (s7_pointer p = body; is_pair(p); p = cdr(p))
    if ((is_pair(car(p))) &&
	(!is_checked(car(p))) && /* ((full_type(p) & (TYPE_MASK | T_CHECKED)) == T_PAIR) is not faster */
	(optimize_expression(sc, car(p), hop, let_or_list, body_export_ok) == opt_oops))
      {
	sc->temp7 = sc->unused;
	return(opt_oops);
      }
  sc->temp7 = sc->unused;

  if ((hop == 1) &&
      ((is_syntax(car(expr))) ||
       (is_global(car(expr)))))
    {
      if (op == OP_IF)
	{
	  const s7_pointer test = cdr(expr);
	  const s7_pointer b1 = cdr(test);
	  const s7_pointer b2 = cdr(b1);
	  s7_pointer p;
	  for (p = cdr(expr); is_pair(p); p = cdr(p))
	    if (!is_fxable(sc, car(p)))
	      {
		cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
		return(opt_bad);
	      }
	  if (!is_null(p)) return(opt_oops);
	  if ((is_pair(cdr(test))) && (is_pair(cddr(test))) && (!is_null(cdddr(test))))
	    return(opt_oops);

	  for (s7_pointer p1 = cdr(expr); is_pair(p1); p1 = cdr(p1))
	    set_fx_direct(p1, fx_choose(sc, p1, let_or_list, pair_symbol_is_safe));

	  if ((fx_proc(b1) == fx_q) && (is_pair(b2)))
	    {
	      set_opt3_con(test, cadar(b1));
	      if (fx_proc(b2) == fx_q)
		{
		  set_safe_optimize_op(expr, OP_IF_A_C_C);
		  set_opt1_con(expr, cadar(b1));
		  set_opt2_con(expr, cadar(b2));
		  cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
		  return(opt_ok);
		}
	      set_opt1_pair(expr, b1);
	      set_opt2_pair(expr, b2);
	      set_safe_optimize_op(expr, OP_IF_A_A_A);
	    }
	  else
	    {
	      if ((is_pair(car(test))) &&
		  (caar(test) == sc->not_symbol) &&
		  (is_fxable(sc, cadar(test))))
		{
		  set_fx_direct(cdar(test), fx_choose(sc, cdar(test), let_or_list, pair_symbol_is_safe));
		  set_opt1_pair(expr, cdar(test));
		  set_opt2_pair(expr, b1);
		  if (is_pair(b2)) set_opt3_pair(expr, b2);
		  set_safe_optimize_op(expr, (is_null(b2)) ? OP_IF_NOT_A_A : OP_IF_NOT_A_A_A);
		}
	      else
		{
		  if ((is_pair(b2)) && (fx_proc(b1) == fx_c) && (fx_proc(b2) == fx_c))
		    {
		      set_safe_optimize_op(expr, OP_IF_A_C_C);
		      set_opt1_con(expr, car(b1));
		      set_opt2_con(expr, car(b2));
		      cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
		      return(opt_ok);
		    }
		  if ((fx_proc(test) == fx_and_2a) && (fx_proc(b1) == fx_s))
		    {
		      set_opt1_pair(expr, cdadr(expr));
		      set_opt2_pair(expr, cddadr(expr));
		      set_opt3_sym(expr, car(b1));
		      set_safe_optimize_op(expr, OP_IF_AND2_S_A);
		      cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
		      return(opt_ok);
		    }
		  set_opt1_pair(expr, b1);
		  if (is_pair(b2)) set_opt2_pair(expr, b2);
		  set_safe_optimize_op(expr, (is_null(b2)) ? OP_IF_A_A : ((fx_proc(test) == fx_s) ? OP_IF_S_A_A : OP_IF_A_A_A));
		}}
	  cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
	  return(opt_ok);
	}
      else
	{
	  if ((op == OP_OR) || (op == OP_AND))
	    {
	      int32_t args = 0, pairs = 0;
	      bool c_s_is_ok = true;
	      {
		s7_pointer p;
		for (p = cdr(expr); is_pair(p); p = cdr(p))
		  if (!is_fxable(sc, car(p)))
		    {
		      cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
		      return(opt_bad);
		    }
		if (!is_null(p)) return(opt_oops);
	      }
	      for (s7_pointer p1 = cdr(expr), sym = NULL; is_pair(p1); p1 = cdr(p1), args++) /* this only applies to or/and */
		if (is_pair(car(p1)))
		  {
		    pairs++;
		    if ((c_s_is_ok) &&
			((!is_h_safe_c_s(car(p1))) ||
			 ((sym) && (sym != cadar(p1)))))
		      c_s_is_ok = false;
		    else sym = (is_pair(cdar(p1))) ? cadar(p1) : sc->unspecified;
		  }

	      if ((c_s_is_ok) && (args == 2) && (pairs == 2))
		{
		  if (op == OP_OR)
		    {
		      set_opt3_sym(cdr(expr), cadadr(expr));
		      if ((is_symbol(caadr(expr))) && (symbol_type(caadr(expr)) > 0) && (is_defined_global(caadr(expr))) &&
			  ((is_symbol(caaddr(expr))) && (symbol_type(caaddr(expr)) > 0) && (is_defined_global(caaddr(expr)))))
			{
			  set_opt3_int(expr, symbol_type(caadr(expr)));
			  set_opt2_int(cdr(expr), symbol_type(caaddr(expr)));
			  set_safe_optimize_op(expr, OP_OR_S_TYPE_2);
			}
		      else set_safe_optimize_op(expr, OP_OR_S_2);
		    }
		  else
		    {
		      set_opt3_sym(cdr(expr), cadadr(expr));
		      set_safe_optimize_op(expr, OP_AND_S_2);
		    }
		  cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
		  return(opt_ok);
		}

	      for (s7_pointer p1 = cdr(expr); is_pair(p1); p1 = cdr(p1))
		set_fx_direct(p1, fx_choose(sc, p1, let_or_list, pair_symbol_is_safe));
	      if (op == OP_OR)
		{
		  if (args == 2)
		    set_safe_optimize_op(expr, OP_OR_2A);
		  else
		    {
		      if (args == 3)
			set_safe_optimize_op(expr, OP_OR_3A);
		      else set_safe_optimize_op(expr, OP_OR_N);
		    }
		  cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
		  return(opt_ok);
		}
	      if (args == 2)
		set_safe_optimize_op(expr, OP_AND_2A);
	      else set_safe_optimize_op(expr, (args == 3) ? OP_AND_3A : OP_AND_N);
	      cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
	      return(opt_ok);
	    }
	  else
	    if (op == OP_BEGIN)
	      {
		s7_pointer p;
		if (!is_pair(cdr(expr))) {cleanup_big_symbol_set(sc, init_let_or_list, let_or_list); return(opt_bad);}
		for (p = cdr(expr); is_pair(p); p = cdr(p))
		  if (!is_fxable(sc, car(p)))
		    {
		      cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
		      return(opt_bad);
		    }
		if (!is_null(p)) return(opt_oops);
		for (s7_pointer p1 = cdr(expr); is_pair(p1); p1 = cdr(p1))
		  set_fx_direct(p1, fx_choose(sc, p1, let_or_list, pair_symbol_is_safe));
		set_safe_optimize_op(expr, ((is_pair(cddr(expr))) && (is_null(cdddr(expr)))) ? OP_BEGIN_AA : OP_BEGIN_NA);
		cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
		return(opt_ok);
	      }}}   /* fully fxable lets don't happen much: even let-2a-a is scarcely used */
  cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
  return(opt_bad);
}



opt_t optimize_expression(s7_scheme *sc, s7_pointer expr, int32_t hop, s7_pointer let_or_list, bool export_ok)
{
  const s7_pointer head = car(expr), args = cdr(expr);
  const int32_t orig_hop = hop;
  if (SHOW_EVAL_OPS) fprintf(stderr, "  %s[%d]: %s, let_or_list: %s, hop: %d\n", __func__, __LINE__, display_truncated(expr), display(let_or_list), hop);
  set_checked(expr);

  if (is_symbol(head))
    {
      s7_pointer slot;
      if (is_syntactic_symbol(head))
	{
	  if (!is_pair(args))
	    return(opt_oops);
	  return(optimize_syntax(sc, expr, T_Syn(global_value(head)), hop, let_or_list, export_ok));
	}
      slot = find_uncomplicated_symbol(sc, head, let_or_list);     /* local vars (recursive calls too??) are considered complicated */
      if (is_slot(slot))
	{
	  const s7_pointer func = slot_value(slot);
	  if (is_syntax(func))                           /* not is_syntactic -- here we have the value */
	    return((is_pair(args)) ? optimize_syntax(sc, expr, func, hop, let_or_list, export_ok) : opt_oops);  /* e can be extended via set-cdr! here */

	  if (is_any_macro(func))
	    return(opt_bad);

	  /* we miss implicit indexing here because at this time, the data are not set */
	  if ((is_t_procedure(func)) ||                  /* t_procedure_p: c_funcs, closures, etc */
	      ((is_applicable(func)) &&
	       (is_safe_procedure(func))))               /* built-in applicable objects like vectors */
	    {
	      /* if (is_maybe_shadowed(head)) fprintf(stderr, "%d: is_maybe_shadowed: %s in %s\n", __LINE__, display(head), display(expr)); */
	      if ((hop != 0) &&
		  ((is_maybe_shadowed(head)) ||          /* for globals that are possibly clobbered at run-time (i.e. not yet) */
		   (((is_any_closure(func)) ||           /* see use-redef in s7test -- I'm not sure about this */
		     ((!is_global(head)) &&
		      ((!is_slot(global_slot(head))) ||
		       (global_value(head) != func)))) &&
		    (!is_immutable(head)) && /* list|apply-values -- can't depend on opt1 here because it might not be global, or might be redefined locally */
		    (!is_immutable_slot(slot)))))        /* (define-constant...) */
		{
		  /* (let () (define (f2 a) (+ a 1)) (define (f1 a) (f2 a)) (define (f2 a) (- a)) (f1 12))
		   * (let () (define (f2 a) (+ a 1)) (define (f1 a) (f2 a)) (define (f2 a) (- a 1)) (f1 12))
		   * and similar define* cases
		   */
		  hop = 0;
		  /* this is very tricky!  See s7test for some cases.  Basically, we need to protect a recursive call
		   *   of the current function being optimized from being confused with some previous definition
		   *   of the same name.  But method lists have global names so the global bit is off even though the
		   *   thing is actually a safe global.  But no closure can be considered safe in the hop sense --
		   *   even a global function might be redefined at any time, and previous uses of it in other functions
		   *   need to reflect its new value.
		   *   So, closures are always checked, but built-in functions are used as if never redefined until that redefinition.
		   * Syntax handling is already impure in s7, so the special handling of built-in functions doesn't
		   *   offend me much.  Consider each a sort of reader macro until someone redefines it -- previous
		   *   uses might not be affected because they might have been optimized away -- the result depends on the
		   *   current optimizer.
		   * Another case (from K Matheussen):
		   *   (define (call-func func arg1 arg2) (define (call) (func arg1 arg2)) (call)) (call-func + 1 2.5) (call-func - 5 2)
		   *   when we get here originally "func" is +, hop=1, but just checking for !is_defined_global(head) is
		   *   not good enough -- if we load mockery.scm, nothing is global!
		   * Yet another case (define (test-abs) (define (abs x) (+ x 1)) (format *stderr* "abs ~A~%" (abs -1)))
		   *   when optimize_syntax sees the (define abs ...), it inserts abs into e so that the caller's e is extended (set-cdr!)
		   *   so that find_uncomplicated_symbol above will be unhappy when we reach (abs -1) as the format arg.
		   *   This can be confused if lambda is redefined at some point, but...
		   */
		}
	      return(optimize_funcs(sc, expr, func, hop, orig_hop, let_or_list));
	    }}
      else
	if ((sc->undefined_identifier_warnings) &&
	    (slot == sc->undefined) &&           /* head is not in let_or_list or global */
	    (big_symbol_tag(head) == 0))         /*    and we haven't looked it up earlier */
	  {
	    const s7_pointer port = current_input_port(sc);
	    if ((is_input_port(port)) &&
		(port_file(port) != stdin) &&
		(!port_is_closed(port)) &&
		(port_filename(port)))
	      s7_warn(sc, 1024, "%s might be undefined (%s %u)\n", display(head), port_filename(port), port_line_number(port));
	    else s7_warn(sc, 1024, "; %s might be undefined\n", display(head));
	    set_big_symbol_tag(head, 1);        /* one warning is enough */
	  }

      /* head is a symbol but it's not a built-in procedure or a safe case = vector etc */
      {
	/* else maybe it's something like a let variable binding: (sqrtfreq (sqrt frequency)) */
	s7_pointer p;
	int32_t len = 0, pairs = 0, symbols = 0;

	for (p = args; is_pair(p); p = cdr(p), len++)
	  {
	    const s7_pointer arg = car(p);
	    if (is_pair(arg))
	      {
		pairs++;
		if ((!is_checked(arg)) &&
		    (optimize_expression(sc, arg, hop, let_or_list, false) == opt_oops))
		  return(opt_oops);
	      }
	    else
	      if (is_symbol(arg))
		symbols++;
	  }
	if ((is_null(p)) &&              /* (+ 1 . 2) */
	    (!is_optimized(expr)))
	  {
	    /* len=0 case is almost entirely arglists */
	    set_opt1_con(expr, sc->unused);
	    if (pairs == 0)
	      {
		if (len == 0)
		  {
		    /* hoping to catch object application here, as in readers in Snd */
		    set_unsafe_optimize_op(expr, OP_UNKNOWN);
		    return(opt_bad);
		  }
		if (len == 1)
		  {
		    if (!is_quote(sc, head)) /* !! quote can be redefined locally, unsetting the T_SYNTACTIC flag -- can this happen elsewhere? */
		      set_unsafe_optimize_op(expr, (is_normal_symbol(cadr(expr))) ? OP_UNKNOWN_S : OP_UNKNOWN_A);
		    fx_annotate_arg(sc, args, let_or_list); /* g->a later if closure */
		    return(opt_bad);
		  }
		if (len == 2)
		  {
		    set_unsafely_optimized(expr);
		    set_optimize_op(expr, OP_UNKNOWN_GG);
		    return(opt_bad);
		  }
		if (len >= 3)
		  {
		    if (len == symbols)
		      {
			set_unsafe_optimize_op(expr, OP_UNKNOWN_NS);
			set_opt3_arglen(args, len);
			return(opt_bad);
		      }
		    if (fx_count(sc, expr) == len)
		      {
			set_unsafe_optimize_op(expr, OP_UNKNOWN_NA);
			set_opt3_arglen(args, len);
			return(opt_bad);
		      }}}
	    else /* pairs != 0 */
	      {
		const s7_pointer arg1 = cadr(expr);
		if ((pairs == 1) && (len == 1))
		  {
		    if ((is_quote(sc, head)) &&
			(direct_memq(sc->quote_symbol, let_or_list)))
		      return(opt_oops);
		    if (is_fxable(sc, arg1))
		      {
			set_opt3_arglen(args, 1);
			fx_annotate_arg(sc, args, let_or_list);
			set_unsafe_optimize_op(expr, OP_UNKNOWN_A);
			return(opt_bad);
		      }}
		if (fx_count(sc, expr) == len)
		  {
		    set_unsafe_optimize_op(expr, (len == 1) ? OP_UNKNOWN_A : ((len == 2) ? OP_UNKNOWN_AA : OP_UNKNOWN_NA));
		    set_opt3_arglen(args, len);
		    if (len <= 2) fx_annotate_args(sc, args, let_or_list);
		    return(opt_bad);
		  }
		set_unsafe_optimize_op(expr, OP_UNKNOWN_NP);
		set_opt3_arglen(args, len);
		return(opt_bad);
	      }}}}
  else
    {
      /* car(expr) is not a symbol, but there might be interesting stuff here */
      /* (define (hi a) (case 1 ((1) (if (> a 2) a 2)))) */

      if ((head == sc->quote_function) && (is_pair(args))) /* very common */
	return(optimize_syntax(sc, expr, sc->quote_function, hop, let_or_list, export_ok));

      if (is_c_function(head)) /* (#_abs x) etc */
	return(optimize_funcs(sc, expr, head, /* (direct_memq(c_function_symbol(head), let_or_list)) ? 0 : */ 1, orig_hop, let_or_list));

      if (is_syntax(head))     /* (#_cond...) etc */
	{
	  if (!is_pair(args))
	    return(opt_oops);
	  return(optimize_syntax(sc, expr, head, orig_hop, let_or_list, export_ok));
	}
      if (is_any_macro(head))
	return(opt_bad);

      /* if car is a pair, we can't easily tell whether its value is (say) + or cond, so we need to catch this case and fixup fx settings */
      for (s7_pointer p = expr; is_pair(p); p = cdr(p))
	if (((is_symbol(car(p))) && (is_syntactic_symbol(car(p)))) ||
	    ((is_pair(car(p))) && (!is_checked(car(p))) &&
	     (optimize_expression(sc, car(p), hop, let_or_list, false) == opt_oops)))
	  return(opt_oops);
      /* here we get for example:
       *  ((if (not (let? p)) write write-to-vector) obj p) ; not uncomplicated/c-function [((if 3d fourth third) p) in index]
       *  ((if (symbol? (cadr f)) cadr (if (pair? (cadr f)) caadr not)) f) ; fx not symbol -- opif_a_aaq_a
       *  ((if (input-port? port) call-with-input-file call-with-output-file) port proc) ; not safe I guess
       */
    }
  return(opt_bad);
}

opt_t optimize(s7_scheme *sc, s7_pointer code, int32_t hop, s7_pointer let_or_list)
{
  s7_pointer expr;
  if (SHOW_EVAL_OPS) fprintf(stderr, "  %s[%d]: %s, let_or_list: %s, hop: %d\n", __func__, __LINE__, display_truncated(code), display(let_or_list), hop);
  for (expr = code; (is_pair(expr)) && (!is_checked(expr)); expr = cdr(expr))
    {
      const s7_pointer obj = car(expr);
      set_checked(expr);
      if (is_pair(obj))
	{
	  if ((!is_checked(obj)) &&
	      (optimize_expression(sc, obj, hop, let_or_list, true) == opt_oops))
	    {
	      s7_pointer p;
	      for (p = cdr(expr); is_pair(p); p = cdr(p));
	      if (!is_null(p))
		syntax_error_nr(sc, "stray dot in function body: ~S", 30, code);
	      return(opt_oops);
	    }}
      else
	if (is_symbol(obj))
	  set_optimize_op(obj, (is_keyword(obj)) ? OP_CONSTANT : OP_SYMBOL);
	else set_optimize_op(obj, OP_CONSTANT);
    }
  if (!is_list(expr))
    syntax_error_nr(sc, "stray dot in function body: ~S", 30, code);
  return(opt_bad);
}








static void set_rec_tc_args(s7_scheme *sc, s7_int args)
{
  if (sc->rec_tc_args == -1)
    sc->rec_tc_args = args;
  else
    if (sc->rec_tc_args != args)
      sc->rec_tc_args = -2;
}

typedef enum {unsafe_body=0, recur_body, safe_body, very_safe_body} body_t;
static body_t min_body(body_t b1, body_t b2) {return((b1 < b2) ? b1 : b2);}
static body_t body_is_safe(s7_scheme *sc, s7_pointer func, s7_pointer body, bool at_end);

static body_t form_is_safe(s7_scheme *sc, s7_pointer func, s7_pointer form, bool at_end) /* called only from body_is_safe */
{
  const s7_pointer expr = car(form);
  body_t result = very_safe_body;

  if (is_symbol_and_syntactic(expr))
    {
      if (!is_pair(cdr(form))) return(unsafe_body);
      switch (symbol_syntax_op_checked(form))
	/* symbol_syntax_op(expr) here gets tangled in fx_annotation order problems! -- fix this?!?
	 *   it appears that safe bodies are marked unsafe because the opts are out-of-order?
	 */
	{
	case OP_OR: case OP_AND: case OP_BEGIN:	case OP_WITH_BAFFLE:
	  return(body_is_safe(sc, func, cdr(form), at_end));

	case OP_MACROEXPAND:
	  return(unsafe_body);

	case OP_QUOTE: case OP_QUOTE_UNCHECKED:
	  return(((!is_pair(cdr(form))) || (!is_null(cddr(form)))) ? unsafe_body : very_safe_body);  /* (quote . 1) or (quote 1 2) etc */

	case OP_IF:
	  if (!is_pair(cddr(form))) return(unsafe_body);
	  if (is_pair(cadr(form)))
	    {
	      result = form_is_safe(sc, func, cadr(form), false);
	      if (result == unsafe_body) return(unsafe_body);
	    }
	  if (is_pair(caddr(form)))
	    {
	      result = min_body(result, form_is_safe(sc, func, caddr(form), at_end));
	      if (result == unsafe_body) return(unsafe_body);
	    }
	  if ((is_pair(cdddr(form))) &&
	      (is_pair(cadddr(form))))
	    return(min_body(result, form_is_safe(sc, func, cadddr(form), at_end)));
	  return(result);

	case OP_WHEN: case OP_UNLESS:
	  if (!is_pair(cddr(form))) return(unsafe_body);
	  if (is_pair(cadr(form)))
	    {
	      result = form_is_safe(sc, func, cadr(form), false);
	      if (result == unsafe_body) return(unsafe_body);
	    }
	  return(min_body(result, body_is_safe(sc, func, cddr(form), at_end)));

	case OP_COND:
	  {
	    bool follow = false;
	    s7_pointer clauses = cdr(form);
	    for (s7_pointer sp = form; is_pair(clauses); clauses = cdr(clauses))
	      {
		const s7_pointer clause = car(clauses);
		if (!is_pair(clause)) return(unsafe_body);
		if (is_pair(car(clause)))
		  {
		    result = min_body(result, form_is_safe(sc, func, car(clause), false));
		    if (result == unsafe_body) return(unsafe_body);
		  }
		if (is_pair(cdr(clause)))
		  {
		    result = min_body(result, body_is_safe(sc, func, cdr(clause), at_end));
		    if (result == unsafe_body) return(unsafe_body);
		  }
		if (follow) {sp = cdr(sp); if (clauses == sp) return(unsafe_body);}
		follow = (!follow);
	      }
	    return((is_null(clauses)) ? result : unsafe_body);
	  }

	case OP_CASE:
	  {
	    bool follow = false;
	    s7_pointer sp;
	    if (!is_pair(cddr(form))) return(unsafe_body);
	    if (is_pair(cadr(form)))
	      {
		result = form_is_safe(sc, func, cadr(form), false);
		if (result == unsafe_body) return(unsafe_body);
	      }
	    sp = cdr(form);
	    for (s7_pointer clauses = cdr(sp); is_pair(clauses); clauses = cdr(clauses))
	      {
		if (!is_pair(car(clauses))) return(unsafe_body);
		if (is_pair(cdar(clauses)))
		  {
		    result = min_body(result, body_is_safe(sc, func, cdar(clauses), at_end)); /* null cdar(p) ok here */
		    if (result == unsafe_body) return(unsafe_body);
		  }
		if (follow) {sp = cdr(sp); if (clauses == sp) return(unsafe_body);}
		follow = (!follow);
	      }
	    return(result);
	  }

	case OP_SET:
	  /* if we set func, we have to abandon the tail call scan: (let () (define (hi a) (let ((v (vector 1 2 3))) (set! hi v) (hi a))) (hi 1)) */
	  if (!is_pair(cddr(form))) return(unsafe_body);
	  if (cadr(form) == func) return(unsafe_body);

	  /* car(form) is set!, cadr(form) is settee or obj, caddr(form) is val */
	  if (is_pair(caddr(form)))
	    {
	      result = form_is_safe(sc, func, caddr(form), false);
	      if (result == unsafe_body) return(unsafe_body);
	    }
	  return((is_pair(cadr(form))) ? min_body(result, form_is_safe(sc, func, cadr(form), false)) : result);
	  /* not OP_DEFINE even in simple cases (safe_closure assumes constant funclet) */

	case OP_WITH_LET:
	  if (!is_pair(cddr(form))) return(unsafe_body);
	  return((is_pair(cadr(form))) ? unsafe_body : min_body(body_is_safe(sc, sc->F, cddr(form), at_end), safe_body));
	  /* shadowing can happen in with-let -- symbols are global so local_slots are shadowable */

	case OP_LET_TEMPORARILY:
	  if (!is_pair(cadr(form))) return(unsafe_body);
	  for (s7_pointer vars = cadr(form); is_pair(vars); vars = cdr(vars))
	    {
	      if ((!is_pair(car(vars))) ||
		  (!is_pair(cdar(vars))))
		return(unsafe_body);
	      if (is_pair(cadar(vars)))
		{
		  result = min_body(result, form_is_safe(sc, sc->F, cadar(vars), false));
		  if (result == unsafe_body) return(unsafe_body);
		}}
	  return(min_body(result, body_is_safe(sc, sc->F, cddr(form), at_end)));

	  /* in the name binders, we first have to check that "func" actually is the same thing as the caller's func */
	case OP_LET: case OP_LET_STAR: case OP_LETREC: case OP_LETREC_STAR:
	  {
	    bool follow = false;
	    s7_pointer let_name, vars = cadr(form), body = cddr(form);
	    if (is_symbol(vars))
	      {
		if (!is_pair(body)) return(unsafe_body);        /* (let name . res) */
		if (vars == func) return(unsafe_body);          /* named let shadows caller */
		let_name = vars;
		vars = caddr(form);
		body = cdddr(form);
		if (is_symbol(func))
		  add_symbol_to_small_symbol_set(sc, func);
	      }
	    else let_name = func;

	    for (s7_pointer sp = NULL; is_pair(vars); vars = cdr(vars))
	      {
		const s7_pointer let_var = car(vars);
		s7_pointer var_name;
		if ((!is_pair(let_var)) ||
		    (!is_pair(cdr(let_var))))
		  return(unsafe_body);
		var_name = car(let_var);
		if ((!is_symbol(var_name)) ||
		    (var_name == let_name) || /* let var shadows caller */
		    (var_name == func))
		  return(unsafe_body);
		add_symbol_to_small_symbol_set(sc, var_name);

		if (is_pair(cadr(let_var)))
		  {
		    result = min_body(result, form_is_safe(sc, let_name, cadr(let_var), false));
		    if (result == unsafe_body) return(unsafe_body);
		  }
		follow = (!follow);
		if (follow)
		  {
		    if (!sp)
		      sp = vars;
		    else
		      {
			sp = cdr(sp);
			if (vars == sp) return(unsafe_body);
		      }}}
	    return(min_body(result, body_is_safe(sc, let_name, body, (let_name != func) || at_end)));
	  }

	case OP_DO:	  /* (do (...) (...) ...) */
	  if (!is_pair(cddr(form))) return(unsafe_body);
	  if (is_pair(cadr(form)))
	    {
	      s7_pointer vars = cadr(form);
	      s7_pointer slow_vars = vars;
	      for (bool follow = false; is_pair(vars); vars = cdr(vars))
		{
		  const s7_pointer do_var = car(vars);
		  if ((!is_pair(do_var)) ||
		      (!is_pair(cdr(do_var))) ||   /* (do ((a . 1) (b . 2)) ...) */
		      (car(do_var) == func) ||
		      (!is_symbol(car(do_var))))
		    return(unsafe_body);

		  add_symbol_to_small_symbol_set(sc, car(do_var));

		  if (is_pair(cadr(do_var)))
		    result = min_body(result, form_is_safe(sc, func, cadr(do_var), false));
		  if ((is_pair(cddr(do_var))) && (is_pair(caddr(do_var))))
		    result = min_body(result, form_is_safe(sc, func, caddr(do_var), false));
		  if (result == unsafe_body)
		    return(unsafe_body);
		  if (slow_vars != vars)
		    {
		      if (follow) {slow_vars = cdr(slow_vars); if (vars == slow_vars) return(unsafe_body);}
		      follow = (!follow);
		    }}}
	  if (is_pair(caddr(form)))
	    result = min_body(result, body_is_safe(sc, func, caddr(form), at_end));
	  return(min_body(result, body_is_safe(sc, func, cdddr(form), false)));

	  /* define and friends are not safe: (define (a) (define b 3)...) tries to put b in the current let,
	   *   but in a safe func, that's a constant.  See s7test L 1865 for an example.
	   */
	default:
	  /* OP_LAMBDA is major case here */
	  /* try to catch weird cases like:
	   * (let () (define (hi1 a) (define (hi1 b) (+ b 1)) (hi1 a)) (hi1 1))
	   * (let () (define (hi1 a) (define (ho1 b) b) (define (hi1 b) (+ b 1)) (hi1 a)) (hi1 1))
	   */
	  return(unsafe_body);
	}}
  else /* car(form) is not syntactic */
    {
      if (expr == func) /* try to catch tail call, expr is car(form) */
	{
	  bool follow = false;
	  s7_pointer slow_form = form, p;
	  sc->got_rec = true; /* (walk (car tree)) lint and almost all others in s7test */
	  set_rec_tc_args(sc, proper_list_length(cdr(form)));
	  if (!at_end) {result = recur_body; sc->not_tc = true;}
	  for (p = cdr(form); is_pair(p); p = cdr(p))
	    {
	      if (is_pair(car(p)))
		{
		  if (caar(p) == func)    /* func called as arg, so not tail call */
		    {
		      sc->not_tc = true;
		      result = recur_body;
		    }
		  result = min_body(result, form_is_safe(sc, func, car(p), false));
		  if (result == unsafe_body) return(unsafe_body);
		}
	      else
		if (car(p) == func) /* func itself as arg */
		  return(unsafe_body);

	      if (follow) {slow_form = cdr(slow_form); if (p == slow_form) return(unsafe_body);}
	      follow = (!follow);
	    }
	  if ((at_end) && (!sc->not_tc) && (is_null(p))) /* tail call, so safe */
	    {
	      sc->got_tc = true;
	      set_rec_tc_args(sc, proper_list_length(cdr(form)));
	      return(result);
	    }
	  if (result != unsafe_body) result = recur_body;
	  return(result);
	}
      if (is_symbol(expr)) /* expr=car(form) */
	{
	  s7_pointer head_f, f_slot;
	  bool c_safe;

	  if (symbol_is_in_small_symbol_set(sc, expr)) return(unsafe_body);
	  if ((is_slot(global_slot(expr))) && (is_syntax(global_value(expr))))
	    return(unsafe_body); /* syntax hidden behind some other name */

	  f_slot = s7_slot(sc, expr);
	  if (!is_slot(f_slot)) return(unsafe_body);

	  head_f = slot_value(f_slot);
	  if (is_c_function(head_f))
	    {
	      if ((expr == sc->apply_symbol) && (is_pair(cdr(form))) && (is_symbol(cadr(form)))) /* (apply <safe_c_function> ...) */
		{
		  s7_pointer apply_f = lookup_unexamined(sc, cadr(form)); /* "unexamined" to skip unbound_variable */
		  c_safe = ((apply_f) && /* (apply_f != sc->undefined) && */
			    ((is_safe_c_function(apply_f)) ||
			     ((is_closure(apply_f)) && (is_very_safe_closure(apply_f)))));
		}
	      else c_safe = (is_safe_or_scope_safe_procedure(head_f));
	    }
	  else c_safe = false;

	  result = ((is_simple_sequence(head_f)) || /* was is_sequence? */
		    ((is_closure(head_f)) && (is_very_safe_closure(head_f))) ||
		    ((c_safe) && ((is_immutable_slot(f_slot)) || (is_defined_global(expr))))) ? very_safe_body : safe_body;

	  if ((c_safe) ||
	      ((is_any_closure(head_f)) && (is_safe_closure(head_f))) ||
	      (is_simple_sequence(head_f)))  /* was is_sequence? */
	    {
	      bool follow = false;
	      s7_pointer slow_form = form, p = cdr(form);
	      for (; is_pair(p); p = cdr(p))
		{
		  if (is_unquoted_pair(sc, car(p)))
		    {
		      if (caar(p) == func)
			{
			  sc->got_rec = true; /* (+ 1 (recur (- x 1))) t123 (and others) */
			  set_rec_tc_args(sc, proper_list_length(cdar(p)));
			  return(recur_body);
			}
		      if ((is_c_function(head_f)) && (is_scope_safe(head_f)) &&
			  (caar(p) == sc->lambda_symbol))
			{
			  s7_pointer argp, lbody;
			  body_t lresult;

			  if (!is_pair(cdar(p))) /* (lambda . /) */
			    return(unsafe_body);
			  argp = cadar(p);
			  lbody = cddar(p);
			  for (s7_pointer q = argp; is_pair(q); q = cdr(q))
			    {
			      if (!is_symbol(car(q)))
				return(unsafe_body);
			      add_symbol_to_small_symbol_set(sc, car(q));
			    }
			  lresult = body_is_safe(sc, func, lbody, false);
			  result = min_body(result, lresult);
			}
		      else result = min_body(result, form_is_safe(sc, func, car(p), false));
		      if (result == unsafe_body) return(unsafe_body);
		    }
		  else
		    if (car(p) == func)          /* the current function passed as an argument to something */
		      return(unsafe_body);

		  if (follow) {slow_form = cdr(slow_form); if (p == slow_form) return(unsafe_body);}
		  follow = (!follow);
		}
	      return((is_null(p)) ? result : unsafe_body);
	    }
	  if ((is_safe_quote(sc, expr)) &&
	      (is_proper_list_1(sc, cdr(form))))
	    return(result);

	  if (expr == sc->values_symbol)      /* (values) is safe, as is (values x) if x is: (values (define...)) */
	    {
	      if (is_null(cdr(form))) return(result);
	      if ((is_pair(cdr(form))) && (is_null(cddr(form))))
		return((is_pair(cadr(form))) ? min_body(result, form_is_safe(sc, func, cadr(form), false)) : result);
	    }}
      else
	if (expr == sc->quote_function)
	  return(((!is_pair(cdr(form))) || (!is_null(cddr(form)))) ? unsafe_body : very_safe_body);  /* (#_quote . 1) or (#_quote 1 2) etc */

      return(unsafe_body); /* not recur_body here if at_end -- possible defines in body etc */
    }
  return(result);
}

static body_t body_is_safe(s7_scheme *sc, s7_pointer func, s7_pointer body, bool at_end)
{
  bool follow = false;
  s7_pointer forms = body;
  body_t result = very_safe_body;
  for (s7_pointer slow_body = body; is_pair(forms); forms = cdr(forms))
    {
      if (is_pair(car(forms)))
	{
	  result = min_body(result, form_is_safe(sc, func, car(forms), (at_end) && (is_null(cdr(forms)))));
	  if (result == unsafe_body) return(unsafe_body);
	}
      if (forms != body) /* checking for cycles -- this can happen (t101-1.scm) */
	{
	  if (follow) {slow_body = cdr(slow_body); if (forms == slow_body) return(unsafe_body);}
	  follow = (!follow);
	}}
  return((is_null(forms)) ? result : unsafe_body);
}

static body_t wrapped_body_is_safe(s7_scheme *sc, s7_pointer func, s7_pointer body, bool at_end)
{
  body_t result;
  begin_small_symbol_set(sc);
  result = body_is_safe(sc, func, body, at_end);
  end_small_symbol_set(sc);
  return(result);
}


#define rec_test_clause(p)        opt2_pair(p)
#define rec_done_clause(p)        opt1_pair(p)
#define rec_call_clause(p)        opt3_pair(p)
#define rec_set_test_clause(p, c) set_opt2_pair(p, T_Pair(c)) /* these check T_Lst in set_opt2_pair, but here we want pairs */
#define rec_set_done_clause(p, c) set_opt1_pair(p, T_Pair(c))
#define rec_set_call_clause(p, c) set_opt3_pair(p, T_Pair(c))

















/* tc lets can be let* or let+pars that don't refer to previous names, and there are more cond/if choices */



static void mark_fx_treeable(s7_scheme *sc, s7_pointer body)
{ /* it is possible to encounter a cyclic body here -- need s7test example! */
  if (is_pair(body)) /* slightly faster than the other way of writing this, checking treeable (to catch cyclic trees) slows us down by a lot! */
    {
      if ((S7_DEBUGGING) && (s7_list_length(sc, body) == 0)) {fprintf(stderr, "body: %s\n", display(body)); abort();}
      if (is_pair(car(body)))
	{
	  set_is_fx_treeable(body);
	  mark_fx_treeable(sc, car(body));
	}
      mark_fx_treeable(sc, cdr(body));
    }
}

void optimize_lambda(s7_scheme *sc, bool unstarred_lambda, s7_pointer func, s7_pointer pars, s7_pointer body)
{                                                                 /* func is either sc->unused or a symbol */
  const s7_int len = s7_list_length(sc, body);
  if (SHOW_EVAL_OPS) fprintf(stderr, "  %s[%d]: %s %s %s\n", __func__, __LINE__, display(func), display(pars), display_truncated(body));
  if (len < 0)                /* (define (hi) 1 . 2) */
    error_nr(sc, sc->syntax_error_symbol,
	     set_elist_3(sc, wrap_string(sc, "~A: function body messed up, ~A", 31),
			 (unstarred_lambda) ? sc->lambda_symbol : sc->lambda_star_symbol,
			 sc->code));
  if (len > 0)  /* i.e. not circular */
    {
      body_t result;
      s7_pointer p, lst, cleared_pars;

      begin_small_symbol_set(sc);
      for (p = pars; is_pair(p); p = cdr(p))
	add_symbol_to_small_symbol_set(sc, (is_symbol(car(p))) ? car(p) : caar(p));
      if (!is_null(p))
	add_symbol_to_small_symbol_set(sc, p);
      sc->got_tc = false;
      sc->not_tc = false;
      sc->got_rec = false;
      sc->rec_tc_args = -1;
      /* I think cyclic code has already been caught in check_lambda et al */
      result = ((is_symbol(func)) && (symbol_is_in_small_symbol_set(sc, func))) ? unsafe_body : body_is_safe(sc, func, body, true);  /* (define (f f)...) */
      end_small_symbol_set(sc);

      /* if the body is safe, we can optimize the calling sequence */
      if (!unstarred_lambda)
	{
	  bool happy = true;
	  /* check default vals -- if none is an expression or symbol, set simple args */
	  for (s7_pointer p1 = pars; is_pair(p1); p1 = cdr(p1))
	    {
	      const s7_pointer par = car(p1);
	      if ((is_pair(par)) &&                /* has default value */
		  (is_pair(cdr(par))) &&           /*   is not a ridiculous improper list */
		  ((is_symbol(cadr(par))) ||       /*   if default value might involve eval in any way, it isn't simple */
		   (is_unquoted_pair(sc, cadr(par))))) /*   pair as default only ok if it is (quote ...) */
		{
		  happy = false;
		  if ((result > unsafe_body) &&
		      (tree_has_definer_or_binder(sc, cadr(par)))) /* if the default has a definer, body is not safe (funclet is not stable) */
		    result = unsafe_body;
		  break;
		}}
	  if (happy)
	    lambda_set_simple_defaults(body);
	}
      if (result >= safe_body) /* not recur_body here (need new let for cons-r in s7test) */
	{
	  set_safe_closure_body(body);
	  if (result == very_safe_body)
	    set_very_safe_closure_body(body);
	}
      if (is_symbol(func))
	{
	  lst = list_1(sc, add_symbol_to_big_symbol_set(sc, func));
	  sc->temp1 = lst;
	}
      else lst = sc->nil;

      if (optimize(sc, body, 1, cleared_pars = collect_parameters(sc, pars, lst)) == opt_oops)
	clear_all_optimizations(sc, body);
      else
	if (result >= recur_body)
	  {
	    int32_t npars;
	    mark_fx_treeable(sc, body);
	    if ((!unstarred_lambda) && (is_pair(cleared_pars)))
	      {
		cleared_pars = proper_list_reverse_in_place(sc, cleared_pars);
		/* we need pars in decl order below, else (e.g.) fx_o out-of-date because pars does not represent lambda pars (as in its let) */
		if (car(cleared_pars) == func) cleared_pars = cdr(cleared_pars);
	      }
	    else cleared_pars = pars;
	    for (npars = 0, p = pars; (is_pair(p)) && (!is_symbol_and_keyword(car(p))); npars++, p = cdr(p)); /* npars should not include a dotted (rest) arg */
	    if ((is_null(p)) &&
		(npars > 0))
	      {
		fx_annotate_args(sc, body, cleared_pars); /* almost useless -- we need a recursive traversal here but that collides with check_if et al */
		fx_tree(sc, body, /* this usually costs more than it saves! */
			car(cleared_pars),
			(npars > 1) ? cadr(cleared_pars) : NULL,
			(npars > 2) ? caddr(cleared_pars) : NULL,
			npars > 3);
	      }
	    if (((unstarred_lambda) || ((is_null(p)) && (npars == sc->rec_tc_args))) &&
		(is_null(cdr(body))))
	      { /* (if <a> #t|#f...) happens only rarely */
		if (sc->got_tc)
		  {
		    if (check_tc(sc, func, npars, cleared_pars, car(body)))
		      set_safe_closure_body(body);	      /* (very_)safe_closure set above if > recur_body */
		    /* if not check_tc, car(body) is either not a tc op or it is not optimized so that is_fxable will return false */
		  }
		if ((sc->got_rec) &&
		    (!is_tc_op(optimize_op(car(body)))) &&
		    (check_recur(sc, func, npars, cleared_pars, car(body))))
		  set_safe_closure_body(body);
	      }}
      clear_big_symbol_set(sc);
      if (is_symbol(func)) sc->temp1 = sc->unused;
      sc->got_tc = false;
      sc->not_tc = false;
      sc->got_rec = false;
    }
}



s7_pointer op_lambda(s7_scheme *sc, s7_pointer code)
{
  int32_t arity = check_lambda(sc, code, false);
  code = cdr(code);
  set_opt3_any(code, (s7_pointer)((intptr_t)arity));
  return(make_closure(sc, car(code), cdr(code), T_CLOSURE | ((arity < 0) ? T_COPY_ARGS : 0), arity));
}

static inline s7_pointer op_lambda_unchecked(s7_scheme *sc, s7_pointer code)
{
  int32_t arity = (int32_t)((intptr_t)opt3_any(cdr(code)));
  return(make_closure_gc_checked(sc, cadr(code), cddr(code), T_CLOSURE | ((arity < 0) ? T_COPY_ARGS : 0), arity));
}




/* -------------------------------- case -------------------------------- */








#define if_pair_set_up_begin(Sc) if (is_pair(cdr(Sc->code))) {check_stack_size(Sc); push_stack_no_args(Sc, Sc->begin_op, cdr(Sc->code));} Sc->code = car(Sc->code);
#define if_pair_set_up_begin_unchecked(Sc) if (is_pair(cdr(Sc->code))) push_stack_no_args(Sc, Sc->begin_op, cdr(Sc->code)); Sc->code = car(Sc->code);
/* using the one_form bit here was slower */







/* -------------------------------- let -------------------------------- */






static s7_pointer check_let(s7_scheme *sc) /* called only from op_let */
{
  s7_pointer start;
  const s7_pointer code = cdr(sc->code), form = sc->code;
  bool named_let;

  if (!is_pair(code))               /* (let . 1) */
    {
      if (is_null(code))            /* (let) */
	syntax_error_nr(sc, "let has no variables or body: ~A", 32, form);
      syntax_error_nr(sc, "let form is an improper list? ~A", 32, form);
    }

  if (!is_pair(cdr(code)))          /* (let () ) or (let () . 1) */
    syntax_error_nr(sc, "let has no body: ~A", 19, form);

  if ((!is_list(car(code))) &&      /* (let 1 ...) */
      (!is_normal_symbol(car(code))))
    syntax_error_nr(sc, "let variable list is messed up or missing: ~A", 45, form);

  named_let = (is_symbol(car(code)));
  if (named_let)
    {
      if (!is_list(cadr(code)))             /* (let hi #t) */
	syntax_error_nr(sc, "let variable list is messed up: ~A", 34, form);
      if (!is_pair(cddr(code)))             /* (let hi () . =>) or (let hi () ) */
	{
	  if (is_null(cddr(code)))
	    syntax_error_nr(sc, "named let has no body: ~A", 25 , form);
	  syntax_error_nr(sc, "named let stray dot? ~A", 23, form);
	}
      if (is_constant_symbol(sc, car(code)))
	error_nr(sc, sc->wrong_type_arg_symbol, set_elist_3(sc, cant_bind_immutable_string, sc->let_symbol, form));
      set_local(car(code));
      start = cadr(code);
    }
  else start = car(code);

  begin_small_symbol_set(sc);
  {
    s7_pointer vars;
    int32_t num_vars;
    for (num_vars = 0, vars = start; is_pair(vars); num_vars++, vars = cdr(vars))
      {
	s7_pointer sym;
	const s7_pointer var = car(vars);

	if ((!is_pair(var)) || (is_null(cdr(var))))  /* (let ((x)) ...) or (let ((x 1) . (y 2)) ...) */
	  error_nr(sc, sc->syntax_error_symbol,
		   set_elist_3(sc, wrap_string(sc, "let variable declaration, but no value?: ~A in ~A", 49),
			       vars, object_to_string_truncated(sc, form)));

	if (!is_pair(cdr(var)))                       /* (let ((x . 1))...) */
	  error_nr(sc, sc->syntax_error_symbol,
		   set_elist_3(sc, wrap_string(sc, "let variable declaration, ~A, is not a proper list in ~A", 56),
			       vars, object_to_string_truncated(sc, form)));

	if (is_not_null(cddr(var)))                   /* (let ((x 1 2 3)) ...) */
	  error_nr(sc, sc->syntax_error_symbol,
		   set_elist_3(sc, wrap_string(sc, "let variable declaration, ~A, has more than one value in ~A", 59),
			       vars, object_to_string_truncated(sc, form)));
	sym = car(var);
	if (!is_symbol(sym))
	  {
	    if (is_c_function(sym))                   /* (let ((#_abs 3)) ...) */
	      {
		s7_pointer fsym = c_function_symbol(sym);
		if (initial_value_is_defined(sc, fsym))
		  error_nr(sc, sc->syntax_error_symbol,
			   set_elist_2(sc, wrap_string(sc, "variable name #_~S in let is a function, not a symbol", 53), fsym));
	      }
	    error_nr(sc, sc->syntax_error_symbol,      /* (let ('1) quote) -> bad variable name #_quote in let (it is syntactic, not a symbol) */
		     set_elist_4(sc, wrap_string(sc, "bad variable name ~W in let (it is ~A, not a symbol) in ~A", 58),
				 sym, object_type_name(sc, sym),
				 object_to_string_truncated(sc, form)));
	  }
	if (is_constant_symbol(sc, sym))               /* let ((pi 3)) ...) */
	  error_nr(sc, sc->wrong_type_arg_symbol, set_elist_3(sc, cant_bind_immutable_string, sc->let_symbol, vars));

	/* check for name collisions -- not sure this is required by Scheme */
	if (symbol_is_in_small_symbol_set(sc, sym))
	  error_nr(sc, sc->syntax_error_symbol,
		   set_elist_3(sc, wrap_string(sc, "duplicate identifier in let: ~S in ~S", 37), sym, form));
	add_symbol_to_small_symbol_set(sc, sym);
	set_local(sym);
      }
    end_small_symbol_set(sc);

    if (is_not_null(vars))                     /* (let* ((a 1) . b) a) */
      syntax_error_nr(sc, "let variable list improper?: ~A", 31, form);

    if (!s7_is_proper_list(sc, cdr(code))) /* (let ((a 1)) a . 1) */
      syntax_error_nr(sc, "stray dot in let body: ~S", 25, cdr(code));

    if (named_let)
      return(check_named_let(sc, num_vars));
    /* set_opt2_int(code, num_vars); */ /* maybe set on vars? */

    if (num_vars == 0)        /* !in_heap does not happen much here */
      pair_set_syntax_op(form, OP_LET_NO_VARS);
    else
      {
	pair_set_syntax_op(form, OP_LET_UNCHECKED);
	if (num_vars == 1)
	  check_let_one_var(sc, form, start);
	else
	  {
	    /* this used to check that num_vars < gc_trigger_size, but I can't see why */
	    opcode_t opt = OP_UNOPT;
	    for (vars = start; is_pair(vars); vars = cdr(vars))
	      {
		s7_pointer var = car(vars);
		if (is_fxable(sc, cadr(var)))
		  {
		    set_fx_direct(cdr(var), fx_choose(sc, cdr(var), sc->curlet, let_symbol_is_safe));
		    if (opt == OP_UNOPT)
		      opt = OP_LET_NA_OLD;
		  }
		else opt = OP_LET_UNCHECKED;
	      }
	    pair_set_syntax_op(form, opt);
	    if ((opt == OP_LET_NA_OLD) &&
		(is_null(cddr(code))))        /* 1 form in body */
	      {
		if (num_vars == 2)
		  {
		    pair_set_syntax_op(form, OP_LET_2A_OLD);
		    set_opt1_pair(code, caar(code));
		    set_opt2_pair(code, cadar(code));
		  }
		else
		  if (num_vars == 3)
		    {
		      pair_set_syntax_op(form, OP_LET_3A_OLD);
		      set_opt1_pair(code, cadar(code));
		      set_opt2_pair(code, caddar(code));
		    }}}}}

  /* if safe_c or safe_closure as car(body), null cdr(body), see if only vars as args */
  if (optimize_op(form) >= OP_LET_NA_OLD)
    {
      if ((!in_heap(form)) &&
	  (wrapped_body_is_safe(sc, sc->unused, cdr(code), true) >= safe_body)) /* recur_body is apparently never hit */
	set_opt3_let(code, make_semipermanent_let(sc, car(code)));
      else
	{
	  set_optimize_op(form, optimize_op(form) + 1); /* *_old -> *_new */
	  set_opt3_let(code, sc->rootlet);
	}}

  /* fx_tree inits */
  if ((is_pair(code)) &&
      (is_fx_treeable(code)) &&      /* was is_funclet(sc->curlet) 27-Sep-21, but that seems too restrictive */
      (curlet_has_slots(sc)))
    {
      s7_pointer slot1 = let_slots(sc->curlet), slot2 = next_slot(slot1), slot3 = NULL;
      bool more_vars = false;
      if (is_not_slot_end(slot2))
	{
	  if (is_not_slot_end(next_slot(slot2)))
	    {
	      slot3 = next_slot(slot2);
	      more_vars = is_not_slot_end(next_slot(slot3));
	      slot3 = slot_symbol(slot3);
	    }
	  slot2 = slot_symbol(slot2);
	}
      slot1 = slot_symbol(slot1);
      for (s7_pointer p = car(code); is_pair(p); p = cdr(p)) /* var list */
	{
	  s7_pointer init = cdar(p);
	  fx_tree(sc, init, slot1, slot2, slot3, more_vars);
	}}
  return(code);
}

static void op_named_let_1(s7_scheme *sc, s7_pointer args) /* sc->code = (name vars . body), args = vals in decl order */
{
  const s7_pointer body = cddr(sc->code);
  const s7_int n = opt2_int(sc->code); /* num pars, see check_named_let called in check_let, normally 1, sometimes 2..4 */
  if (n == 1)
    begin_temp(sc->y, list_1(sc, caaadr(sc->code)));
  else
    {
      begin_temp(sc->y, sc->nil);
      for (s7_pointer vars = cadr(sc->code); is_pair(vars); vars = cdr(vars))
	{
	  sc->y = cons(sc, caar(vars), sc->y); /* this consing is not completely wasted -- it becomes the closure arg list below (why is this needed?)  */
	  vars = cdr(vars);
	  if (!is_pair(vars)) break;
	  sc->y = cons_unchecked(sc, caar(vars), sc->y);
	}
      sc->y = proper_list_reverse_in_place(sc, sc->y); /* needed for closure_pars */
    }
  set_curlet(sc, make_let(sc, sc->curlet));
  begin_temp(sc->v, make_closure_unchecked(sc, sc->y, body, T_CLOSURE, n)); /* n = num pars */
  add_slot(sc, sc->curlet, car(sc->code), sc->v);
  set_curlet(sc, make_let(sc, sc->curlet)); /* inner let */
  for (s7_pointer vars = sc->y; is_not_null(args); vars = cdr(vars), args = cdr(args))
    {
      add_slot_unchecked_with_id(sc, sc->curlet, car(vars), car_unchecked(args));
      vars = cdr(vars); args = cdr(args);
      if (is_null(args)) break;
      add_slot_checked_with_id(sc, sc->curlet, car(vars), car_unchecked(args));
    }
  closure_set_let(sc->v, sc->curlet);
  let_set_slots(sc->curlet, reverse_slots(let_slots(sc->curlet)));
  end_temp(sc->y);
  end_temp(sc->v);
  sc->code = T_Pair(body);
}

static bool op_let_1(s7_scheme *sc)
{ /* op_let form: (let ((i 0) (j 1)) (+ i j)), code: ((i 0) (j 1)), value: (((i 0) (j 1)) (+ i j)), args: ()
   * op_named_let: (let loop ((i 0)) (if (< i 3) (loop (+ i 1)) i)), code: ((i 0)), value: (loop ((i 0)) (if (< i 3) (loop (+ i 1)) i)), args: ()
   * eval->op_let_unchecked: (let ((i (catch #t (lambda () 1) (lambda (t i) 'error))) (j 2)) (+ i j))) (in a function),
   *    code: ((j 2)), value: 1, args: ((((i (catch #t (lambda () 1) (lambda (t i) 'error))) (j 2)) (+ i j)))
   */
  /* true -> BEGIN, false -> EVAL */
  while (true)
    {
      sc->args = cons(sc, sc->value, sc->args); /* sc->value can be a mutable number here */
      if (is_pair(sc->code))
	{
	  const s7_pointer val = cdar(sc->code);
	  if (has_fx(val))
	    sc->value = fx_call(sc, val);
	  else
	    {
	      check_stack_size(sc);
	      push_stack(sc, OP_LET1, sc->args, cdr(sc->code)); /* come back here */
	      sc->code = car(val);
	      return(false); /* goto EVAL */
	    }
	  sc->code = cdr(sc->code);
	}
      else break;
    }
  sc->args = proper_list_reverse_in_place(sc, sc->args);
  sc->code = car(sc->args); /* restore the original form */
  {
    s7_pointer vals = cdr(sc->args); /* car=form */
    s7_int id;
    sc->temp8 = vals;
    set_curlet(sc, make_let(sc, T_Let(sc->curlet)));
    if (is_symbol(car(sc->code)))
      {
	op_named_let_1(sc, vals); /* inner let here */
	sc->temp8 = sc->unused;
	return(true);
      }
    id = let_id(sc->curlet);
    if (is_pair(vals))
      {
	s7_pointer vars = car(sc->code);
	s7_pointer last_slot = add_slot_unchecked_with_id(sc, sc->curlet, caar(vars), car_unchecked(vals));
	for (vars = cdr(vars), vals = cdr(vals); is_not_null(vals); vars = cdr(vars), vals = cdr(vals))
	  last_slot = add_slot_checked_at_end(sc, id, last_slot, caar(vars), car_unchecked(vals)); /* not unchecked -- tlimit.scm */
      }}
  sc->code = T_Pair(cdr(sc->code));
  sc->temp8 = sc->unused;
  return(true); /* goto BEGIN */
}

static bool op_let(s7_scheme *sc) /* from OP_LET */
{
  /* sc->code is everything after the let: (let ((a 1)) a) so sc->code is (((a 1)) a) */
  /*   car can be either a list or a symbol ("named let") */
  bool named_let;

  sc->code = check_let(sc);
  sc->value = sc->code;
  named_let = is_symbol(car(sc->code));
  sc->code = (named_let) ? cadr(sc->code) : car(sc->code);
  if (is_null(sc->code))                    /* (let [name] () ...):  no bindings, so skip that step */
    {
      sc->code = sc->value;
      set_curlet(sc, make_let(sc, sc->curlet));
      if (named_let)  /* see also below -- there are 3 cases */
	{
	  const s7_pointer body = cddr(sc->code);
	  set_opt2_int(cdr(sc->code), 0);
	  begin_temp(sc->y, make_closure_unchecked(sc, sc->nil, body, T_CLOSURE, 0));
	  /* args = () in new closure, see NAMED_LET_NO_VARS above */
	  /* if this is a safe closure, we can build its let in advance and name it (a thunk in this case) */
	  set_funclet(closure_let(sc->y));
	  funclet_set_function(closure_let(sc->y), car(sc->code));
	  add_slot_checked(sc, sc->curlet, car(sc->code), sc->y);
	  set_curlet(sc, make_let(sc, sc->curlet)); /* inner let */
	  sc->code = T_Pair(body);
	  end_temp(sc->y);
	}
      else sc->code = T_Pair(cdr(sc->code));
      return(true); /* goto BEGIN */
    }
  sc->args = sc->nil;
  /* value: (((i 0)) (+ i 1)), code: ((i 0)) */
  return(op_let_1(sc));  /* sc->code == vars, sc->value = original sc->code */
}

static bool op_let_unchecked(s7_scheme *sc)     /* not named, but has vars, called from eval if looping via op_let->op_let_1 + unopt'd args */
{
  const s7_pointer code = cadr(sc->code);
  const s7_pointer val = cdar(code);  /* next arg */
  /* value: 0, code: ((radix (+ 2 (random 15)))) from (do ((i 0 (+ i 1))) ((= i 2)) (let ((j 0) (radix (+ 2 (random 15)))) (+ j radix))) on second iteration (i == 1) */
  sc->args = list_1(sc, cdr(sc->code)); /* as if sc->value were this, then absorbed into sc->args */
  if (has_fx(val))
    sc->value = fx_call(sc, val);
  else
    {
      push_stack(sc, OP_LET1, sc->args, cdr(code));
      sc->code = car(val);
      return(false); /* goto EVAL */
    }
  sc->code = cdr(code);
  return(op_let_1(sc)); /* sc->args preset with code */
}

static bool op_named_let(s7_scheme *sc)
{ /* from eval */
  sc->args = sc->nil;
  sc->value = cdr(sc->code);
  sc->code = cadr(sc->value);
  return(op_let_1(sc));  /* sc->args is ()? */
}

static void op_named_let_no_vars(s7_scheme *sc)
{                                                     /* sc->code is full form (let name () ...) */
  const s7_pointer name = cadr(sc->code);
  sc->code = opt1_pair(sc->code);                     /* cdddr(sc->code) == body */
  set_curlet(sc, inline_make_let(sc, sc->curlet));
  sc->args = make_closure_unchecked(sc, sc->nil, sc->code, T_CLOSURE, 0);
  add_slot_checked(sc, sc->curlet, name, sc->args);   /* sc->args is a temp here */
  set_curlet(sc, make_let(sc, sc->curlet));           /* inner let */
  /* goto BEGIN */
}

static void op_named_let_a(s7_scheme *sc)
{                                                     /* sc->code is the full form (let name vars...), par pointers are preset in opt1|3(cdr(sc->code)) */
  const s7_pointer data = cdr(sc->code);
  const s7_pointer par1 = opt1_pair(data);            /* cdaadr(args) == first par */
  sc->code = cddr(data);                              /* (vars ...) */
  sc->args = fx_call(sc, cdr(par1));
  set_curlet(sc, make_let(sc, sc->curlet));           /* funclet(?) */
  begin_temp(sc->y, list_1_unchecked(sc, car(par1))); /* (list sym1), subsequent calls will need a normal list of pars in closure_pars */
  begin_temp(sc->v, make_closure_unchecked(sc, sc->y, sc->code, T_CLOSURE, 1)); /* picks up curlet (this is the funclet?) */
  add_slot(sc, sc->curlet, car(data), sc->v);         /* car(data) == the function name */
  set_curlet(sc, inline_make_let_with_slot(sc, sc->curlet, car(sc->y), sc->args)); /* inner let */
  closure_set_let(sc->v, sc->curlet);
  end_temp(sc->v);
  end_temp(sc->y);
  /* goto BEGIN */
}

static void op_named_let_aa(s7_scheme *sc)
{                                                       /* sc->code is the full form (let name vars...), par pointers are preset in opt1|3(cdr(sc->code)) */
  const s7_pointer data = cdr(sc->code);
  const s7_pointer par1 = opt1_pair(data);              /* cdaadr(data) == first par */
  const s7_pointer par2 = opt3_pair(data);              /* cdadadr == second */
  sc->code = cddr(data);                                /* (vars ...) */
  sc->args = fx_call(sc, cdr(par1));
  sc->value = fx_call(sc, cdr(par2));
  set_curlet(sc, make_let(sc, sc->curlet));             /* funclet below I think */
  begin_temp(sc->y, list_2_unchecked(sc, car(par1), car(par2)));   /* (list sym1 sym2): subsequent calls will need a normal list of pars in closure_pars */
  begin_temp(sc->v, make_closure_unchecked(sc, sc->y, sc->code, T_CLOSURE, 2)); /* picks up curlet (this is the funclet?) */
  add_slot(sc, sc->curlet, car(data), sc->v);           /* car(data) == the function name */
  set_curlet(sc, inline_make_let_with_two_slots(sc, sc->curlet, car(sc->y), sc->args, cadr(sc->y), sc->value)); /* inner let */
  closure_set_let(sc->v, sc->curlet);
  end_temp(sc->v);
  end_temp(sc->y);
  /* goto BEGIN */
}

static void op_named_let_na(s7_scheme *sc)
{
  sc->code = cdr(sc->code);
  sc->args = sc->nil;
  for (s7_pointer p = cadr(sc->code); is_pair(p); p = cdr(p))
    {
      sc->args = cons(sc, sc->value = fx_call(sc, cdar(p)), sc->args);
      p = cdr(p);
      if (!is_pair(p)) break;
      sc->args = cons_unchecked(sc, sc->value = fx_call(sc, cdar(p)), sc->args);
    }
  sc->args = proper_list_reverse_in_place(sc, sc->args);
  op_named_let_1(sc, sc->args); /* sc->code = (name vars . body), args = vals in decl order, op_named_let_1 handles inner let */
  /* goto BEGIN */
}

static void op_let_no_vars(s7_scheme *sc)
{
  set_curlet(sc, inline_make_let(sc, sc->curlet));
  sc->code = T_Pair(cddr(sc->code));         /* ignore the () */
}

static void op_let_one_new(s7_scheme *sc)
{
  sc->code = cdr(sc->code);
  /* check_stack_size(sc) -- needed if we're in an infinite loop -- maybe let it trigger "stack too big" instead */
  /*   e.g. (let ((set! let*)) (let* set! ((x 1234) (y 1/2)) (let ((<1> (list 1 #f))) (set! (<1> 1) ...)))) */
  push_stack_no_args(sc, OP_LET_ONE_NEW_1, cdr(sc->code));
  sc->code = opt2_pair(sc->code);
}

static void op_let_one_p_new(s7_scheme *sc)
{
  sc->code = cdr(sc->code);
  check_stack_size(sc); /* hit in (lint "s7test.scm") */
  push_stack_no_args(sc, OP_LET_ONE_P_NEW_1, cdr(sc->code));
  sc->code = T_Pair(opt2_pair(sc->code));
}

static void op_let_one_old(s7_scheme *sc)
{
  sc->code = cdr(sc->code);
  push_stack_no_args_direct(sc, OP_LET_ONE_OLD_1);
  sc->code = opt2_pair(sc->code);
}

static void op_let_one_old_1(s7_scheme *sc)
{
  s7_pointer let = update_let_with_slot(sc, opt3_let(sc->code), sc->value);
  let_set_outlet(let, sc->curlet);
  set_curlet(sc, let);
  sc->code = cdr(sc->code);
}

static void op_let_one_p_old(s7_scheme *sc)
{
  sc->code = cdr(sc->code);
  push_stack_no_args_direct(sc, OP_LET_ONE_P_OLD_1);
  sc->code = T_Pair(opt2_pair(sc->code));
}

static void op_let_one_p_old_1(s7_scheme *sc)
{
  s7_pointer let = update_let_with_slot(sc, opt3_let(sc->code), sc->value);
  let_set_outlet(let, sc->curlet);
  set_curlet(sc, let);
  sc->code = cadr(sc->code);
}

static Inline void inline_op_let_a_new(s7_scheme *sc) /* three calls in eval, all get hits */
{
  sc->code = cdr(sc->code);
  set_curlet(sc, inline_make_let_with_slot(sc, sc->curlet, car(opt2_pair(sc->code)), fx_call(sc, cdr(opt2_pair(sc->code)))));
}

static Inline void inline_op_let_a_old(s7_scheme *sc)  /* tset(2) fb(0) cb(4) left(2) */
{
  s7_pointer let;
  sc->code = cdr(sc->code);
  let = update_let_with_slot(sc, opt3_let(sc->code), fx_call(sc, cdr(opt2_pair(sc->code))));
  let_set_outlet(let, sc->curlet);
  set_curlet(sc, let);
}

static inline void op_let_a_old(s7_scheme *sc) {inline_op_let_a_old(sc);}

static void op_let_a_a_new(s7_scheme *sc)
{
  s7_pointer binding, let;
  sc->code = cdr(sc->code);
  binding = opt2_pair(sc->code);
  let = wrap_let_with_slot(sc, sc->curlet, car(binding), fx_call(sc, cdr(binding))); /* wrap maybe unsafe here (see snd-24.3/s7.c */
  set_curlet(sc, let);
  sc->value = fx_call(sc, cdr(sc->code));
  let_set_slots(let, slot_end);
}

static void op_let_a_a_old(s7_scheme *sc) /* these are not called as fx*, and restoring sc->curlet has noticeable cost (e.g. 8 in thash) */
{
  inline_op_let_a_old(sc);
  sc->value = fx_call(sc, cdr(sc->code));
}

static void op_let_a_na_new(s7_scheme *sc)
{
  s7_pointer binding, p;
  sc->code = cdr(sc->code);
  binding = opt2_pair(sc->code);
  set_curlet(sc, wrap_let_with_slot(sc, sc->curlet, car(binding), fx_call(sc, cdr(binding))));
  for (p = cdr(sc->code); is_pair(cdr(p)); p = cdr(p)) fx_call(sc, p);
  sc->value = fx_call(sc, p);
}

/* this and others like it could easily be fx funcs, but check_let is called too late, so it's never seen as fxable */
static void op_let_a_na_old(s7_scheme *sc)
{
  s7_pointer p;
  inline_op_let_a_old(sc);
  for (p = cdr(sc->code); is_pair(cdr(p)); p = cdr(p)) fx_call(sc, p);
  sc->value = fx_call(sc, p);
}

static inline void op_let_opassq(s7_scheme *sc)
{
  s7_pointer in_val, lst;
  sc->code = cdr(sc->code);
  in_val = lookup(sc, opt2_sym(sc->code));                  /* cadadr(caar(sc->code)); */
  lst = lookup(sc, opt3_sym(cdr(sc->code)));
  if (is_pair(lst))
    sc->value = s7_assq(sc, in_val, lst);
  else sc->value = (is_null(lst)) ? sc->F : g_assq(sc, set_plist_2(sc, in_val, lst));
}

static inline void op_let_opassq_old(s7_scheme *sc)
{
  s7_pointer let;
  op_let_opassq(sc);
  let = update_let_with_slot(sc, opt3_let(sc->code), sc->value);
  let_set_outlet(let, sc->curlet);
  set_curlet(sc, let);
  sc->code = T_Pair(cdr(sc->code));
}

static inline void op_let_opassq_new(s7_scheme *sc)
{
  op_let_opassq(sc);
  set_curlet(sc, inline_make_let_with_slot(sc, sc->curlet, opt1_sym(sc->code), sc->value));
  sc->code = T_Pair(cdr(sc->code));
}

static Inline void inline_op_let_na_new(s7_scheme *sc) /* called once in eval, case gsl lg mock */
{
  s7_pointer let;
  new_cell(sc, let, T_LET | T_SAFE_PROCEDURE);
  let_set_id(let, sc->let_number + 1);
  let_set_slots(let, slot_end);
  let_set_outlet(let, T_Let(sc->curlet));
  sc->args = let;
  for (s7_pointer p = cadr(sc->code), last_slot = NULL; is_pair(p); p = cdr(p))
    {
      const s7_pointer arg = cdar(p);
      sc->value = fx_call(sc, arg);
      if (!last_slot)
	{
	  add_slot(sc, let, caar(p), sc->value);
	  last_slot = let_slots(let);
	}
      else last_slot = add_slot_at_end(sc, let_id(let), last_slot, caar(p), sc->value);
    }
  sc->let_number++;
  set_curlet(sc, let);
  sc->code = T_Pair(cddr(sc->code));
}

static void op_let_na_old(s7_scheme *sc)
{
  const s7_pointer let = opt3_let(cdr(sc->code));
  const s7_int id = ++sc->let_number;
  sc->args = let; /* GC protection */
  let_set_id(let, id);
  let_set_outlet(let, sc->curlet);
  for (s7_pointer p = cadr(sc->code), slot = let_slots(let); is_pair(p); p = cdr(p), slot = next_slot(slot))
    {
      slot_set_value(slot, fx_call(sc, cdar(p)));
      symbol_set_local_slot_unincremented(slot_symbol(slot), id, slot);
    }
  set_curlet(sc, let);
  sc->code = T_Pair(cddr(sc->code));
}

static void op_let_2a_new(s7_scheme *sc) /* 2 vars, 1 expr in body */
{
  const s7_pointer code = cdr(sc->code);
  const s7_pointer a1 = opt1_pair(code); /* caar(code) */
  const s7_pointer a2 = opt2_pair(code); /* cadar(code) */
  check_stack_size(sc); /* added 15-Jul-25 for srfi-1 filter of huge list */
  gc_protect_via_stack(sc, fx_call(sc, cdr(a1)));
  set_gc_protected2(sc, fx_call(sc, cdr(a2)));
  set_curlet(sc, inline_make_let_with_two_slots(sc, sc->curlet, car(a1), gc_protected1(sc), car(a2), gc_protected2(sc)));
  unstack_gc_protect(sc);
  sc->code = cadr(code);
}

static inline void op_let_2a_old(s7_scheme *sc) /* 2 vars, 1 expr in body */
{
  s7_pointer code = cdr(sc->code);
  s7_pointer let = update_let_with_two_slots(sc, opt3_let(code), fx_call(sc, cdr(opt1_pair(code))), fx_call(sc, cdr(opt2_pair(code))));
  let_set_outlet(let, sc->curlet);
  set_curlet(sc, let);
  sc->code = cadr(code);
}

static void op_let_3a_new(s7_scheme *sc) /* 3 vars, 1 expr in body */
{
  const s7_pointer code = cdr(sc->code);
  const s7_pointer a1 = caar(code);
  const s7_pointer a2 = opt1_pair(code); /* cadar */
  const s7_pointer a3 = opt2_pair(code); /* caddar */
  gc_protect_via_stack(sc, fx_call(sc, cdr(a1))); /* fx_call might be fx_car_t (etc) so it needs to precede the new let */
  set_gc_protected2(sc, fx_call(sc, cdr(a2)));
  set_curlet(sc, inline_make_let_with_two_slots(sc, sc->curlet, car(a2), gc_protected2(sc), car(a3), fx_call(sc, cdr(a3))));
  add_slot(sc, sc->curlet, car(a1), gc_protected1(sc));
  unstack_gc_protect(sc);
  sc->code = cadr(code);
}

static void op_let_3a_old(s7_scheme *sc) /* 3 vars, 1 expr in body */
{
  const s7_pointer code = cdr(sc->code);
  s7_pointer let = update_let_with_three_slots(sc, opt3_let(code), fx_call(sc, cdr(caar(code))), fx_call(sc, cdr(opt1_pair(code))), fx_call(sc, cdr(opt2_pair(code))));
  let_set_outlet(let, sc->curlet);
  set_curlet(sc, let);
  sc->code = cadr(code);
}


/* -------------------------------- let* -------------------------------- */
static bool check_let_star(s7_scheme *sc)
{
  s7_pointer vars;
  const s7_pointer form = sc->code, code = cdr(sc->code);
  bool named_let, fxable = true, shadowing = false;

  if (!is_pair(code))                           /* (let* . 1) */
    syntax_error_nr(sc, "let* variable list is messed up: ~A", 35, form);
  if (!is_pair(cdr(code)))                      /* (let* ()) */
    syntax_error_nr(sc, "let* has no body: ~A", 20, form);

  named_let = (is_symbol(car(code)));
  if (named_let)
    {
      if (!is_list(cadr(code)))                 /* (let* hi #t) */
	syntax_error_nr(sc, "let* variable list is messed up: ~A", 35, form);
      if (!is_pair(cddr(code)))                 /* (let* hi () . =>) or (let* hi () ) */
	{
	  if (is_null(cddr(code)))
	    syntax_error_nr(sc, "named let* has no body: ~A", 26, form);
	  syntax_error_nr(sc, "named let* stray dot? ~A", 24, form);
	}
      if (is_constant_symbol(sc, car(code)))
	error_nr(sc, sc->wrong_type_arg_symbol, set_elist_3(sc, cant_bind_immutable_string, sc->let_star_symbol, form));
      set_local(car(code));
    }
  else
    if (!is_list(car(code)))                        /* (let* x ... ) */
      syntax_error_nr(sc, "let* variable declaration value is missing: ~A", 46, form);

  begin_small_symbol_set(sc);
  for (vars = ((named_let) ? cadr(code) : car(code)); is_pair(vars); vars = cdr(vars))
    {
      s7_pointer var;
      const s7_pointer var_and_val = car(vars);
      if (!is_pair(var_and_val))                    /* (let* (3) ... */
	{
	  /* does (let* loop ((i 0) :allow-other-keys) i) make sense?
	   *
	   * (let* name ((i 0) :allow-other-keys) i)
	   *   check_let_star[79760]: got :allow-other-keys
	   *   let* variable list, :allow-other-keys, is messed up in (let* name ((i 0) :allow-other-keys) i)
	   *
	   * (let* name ((i 0) . others) i)
	   *   79802(9):  let* variable list is not a proper list: others in (let* name ((i 0) . others) i)
	   *
	   * (let* name others others)
	   *   79738: let* variable list is messed up: (let* name others others)
	   *
	   * (let* name ((i 0) :rest b) b)
	   *   check_let_star[79760]: got :rest
	   *   let* variable list, :rest, is messed up in (let* name ((i 0) :rest b) b)
	   *
	   * what about (let* name ((i 0) :allow-other-keys) ... (name :x 2 3)) -- is i=3? (it is in define*:
	   *   (define* (f (i 0) :allow-other-keys) i) (f :x 2 3): 3) -- so other-keys are completely ignored?
	   *   but (define* (f (a 1) (b 2)) (list a b)), (f :b 12 3): parameter set twice, b in (:b 12 3)
	   * t_allow_other_keys is set on arglists and c_function_star (? clo*?) -- let* makes t_closure_star
	   */
	error_nr(sc, sc->syntax_error_symbol,
		 set_elist_3(sc, wrap_string(sc, "let* variable list, ~A, is messed up in ~A", 42),
			     var_and_val, object_to_string_truncated(sc, form)));
	}
      if (!is_pair(cdr(var_and_val)))               /* (let* ((x . 1))...) */
	{
	  if (is_null(cdr(var_and_val)))
	    error_nr(sc, sc->syntax_error_symbol,
		     set_elist_3(sc, wrap_string(sc, "let* variable declaration, but no value?: ~A in ~A", 50),
				 var_and_val, object_to_string_truncated(sc, form)));
	  error_nr(sc, sc->syntax_error_symbol,
		   set_elist_3(sc, wrap_string(sc, "let* variable declaration is not a proper list: ~A in ~A", 56),
			       var_and_val, object_to_string_truncated(sc, form)));
	}
      if (!is_null(cddr(var_and_val)))              /* (let* ((c 1 2)) ...) */
	error_nr(sc, sc->syntax_error_symbol,
		 set_elist_3(sc, wrap_string(sc, "let* variable declaration has more than one value?: ~A in ~A", 60),
			     var_and_val, object_to_string_truncated(sc, form)));
      var = car(var_and_val);
      if (!is_symbol(var))                          /* (let* ((3 1)) 1) */
	error_nr(sc, sc->syntax_error_symbol,
		 set_elist_4(sc, wrap_string(sc, "bad variable name ~W in let* (it is ~A, not a symbol) in ~A", 59),
			     var, object_type_name(sc, var),
			     object_to_string_truncated(sc, form)));
      if (is_constant_symbol(sc, var))              /* (let* ((pi 3)) ...) */
	error_nr(sc, sc->wrong_type_arg_symbol, set_elist_3(sc, cant_bind_immutable_string, sc->let_star_symbol, var_and_val));

      if (symbol_is_in_small_symbol_set(sc, var))
	{
	  if (named_let) /* (let* loop ((a 1) (a 2)) ...) -- added 2-Dec-19 */
	    error_nr(sc, sc->syntax_error_symbol,
		     set_elist_3(sc, wrap_string(sc, "named let* parameter, ~A, is used twice in the parameter list in ~A", 67),
				 var, object_to_string_truncated(sc, form)));
	  /* currently (let* ((a 1) (a (+ a 1))) a) is 2, not an error */
	  shadowing = true;
	}
      add_symbol_to_small_symbol_set(sc, var);
      set_local(var);
    }
  end_small_symbol_set(sc);
  if (!is_null(vars))
    error_nr(sc, sc->syntax_error_symbol,
	     set_elist_3(sc, wrap_string(sc, "let* variable list is not a proper list: ~A in ~A", 49),
			 vars, object_to_string_truncated(sc, form)));
  if (!s7_is_proper_list(sc, cdr(code)))
    syntax_error_nr(sc, "stray dot in let* body: ~S", 26, cdr(code));

  if (shadowing)
    fxable = false;
  else
    for (vars = (named_let) ? cadr(code) : car(code); is_pair(vars); vars = cdr(vars))
      if (is_fxable(sc, cadar(vars)))
	set_fx_direct(cdar(vars), fx_choose(sc, cdar(vars), sc->curlet, let_star_symbol_is_safe));
      else fxable = false;

  if (named_let)
    {
      if (is_null(cadr(code)))
	{
	  pair_set_syntax_op(form, OP_NAMED_LET_NO_VARS);
	  set_opt1_pair(form, cdddr(form));
	}
      else
	{
	  pair_set_syntax_op(form, OP_NAMED_LET_STAR);
	  set_opt2_con(code, cadr(caadr(code)));
	}
      sc->value = cdr(code);
      if (is_null(car(sc->value)))                   /* (let* name () ... */
	{
	  const s7_pointer let_sym = car(code);
	  set_curlet(sc, make_let(sc, sc->curlet));
	  sc->code = T_Pair(cdr(sc->value));
	  add_slot_checked(sc, sc->curlet, let_sym, make_closure_unchecked(sc, sc->nil, sc->code, T_CLOSURE_STAR, 0));
	  set_curlet(sc, make_let(sc, sc->curlet));  /* inner let */
	  return(false);
	}
      set_curlet(sc, make_let(sc, sc->curlet));
      push_stack(sc, OP_LET_STAR1, code, cadr(code));
      sc->code = cadr(caadr(code));               /* first var val */
      return(true);
    }
  if (is_null(car(code)))
    {
      pair_set_syntax_op(form, OP_LET_NO_VARS);   /* (let* () ...) */
      set_curlet(sc, make_let(sc, sc->curlet));
      sc->code = T_Pair(cdr(code));
      return(false);
    }
  else
    if (is_null(cdar(code)))
      {
	check_let_one_var(sc, form, car(code));   /* (let* ((var...))...) -> (let ((var...))...) */
	if (optimize_op(form) >= OP_LET_NA_OLD)
	  {
	    if ((!in_heap(form)) &&
		(wrapped_body_is_safe(sc, sc->unused, cdr(code), true) >= safe_body))
	      set_opt3_let(code, make_semipermanent_let(sc, car(code)));
	    else
	      {
		set_optimize_op(form, optimize_op(form) + 1); /* *_old -> *_new */
		set_opt3_let(code, sc->rootlet);
	      }}}
    else  /* multiple variables */
      {
	if (fxable)
	  {
	    pair_set_syntax_op(form, OP_LET_STAR_NA);
	    if ((is_null(cddr(code))) &&
		(is_fxable(sc, cadr(code))))
	      {
		fx_annotate_arg(sc, cdr(code), sc->curlet);
		pair_set_syntax_op(form, OP_LET_STAR_NA_A);
	      }}
	else pair_set_syntax_op(form, OP_LET_STAR2);
	set_opt2_con(code, cadaar(code));
      }
  push_stack(sc, ((intptr_t)((shadowing) ? OP_LET_STAR_SHADOWED : OP_LET_STAR1)), code, car(code));
  /* args is the let body, saved for later, code is the list of vars+initial-values */
  sc->code = cadr(caar(code));
  /* caar(code) = first var/val pair, we've checked that all these guys are legit, so cadr of that is the value */
  return(true);
}

static bool op_let_star_shadowed(s7_scheme *sc)
{
  while (true)
    {
      set_curlet(sc, inline_make_let_with_slot(sc, sc->curlet, caar(sc->code), sc->value));
      sc->code = cdr(sc->code);
      if (is_pair(sc->code))
	{
	  const s7_pointer val = cdar(sc->code);
	  if (has_fx(val))
	    sc->value = fx_call(sc, val);
	  else
	    {
	      push_stack_direct(sc, OP_LET_STAR_SHADOWED);
	      sc->code = car(val);
	      return(true);
	    }}
      else break;
    }
  sc->code = cdr(sc->args); /* original sc->code set in push_stack above */
  return(false);
}

static /* inline */ bool op_let_star1(s7_scheme *sc)
{
  s7_uint let_counter = S7_INT64_MAX;
  s7_pointer last_slot = NULL;
  while (true)
    {
      if (let_counter == sc->capture_let_counter)
	{
	  if (last_slot == NULL)
	    {
	      add_slot_checked(sc, sc->curlet, caar(sc->code), sc->value);
	      last_slot = let_slots(sc->curlet);
	    }
	  else last_slot = add_slot_checked_at_end(sc, let_id(sc->curlet), last_slot, caar(sc->code), sc->value); /* was unchecked */
	}
      else
	{
	  set_curlet(sc, inline_make_let_with_slot(sc, sc->curlet, caar(sc->code), sc->value));
	  last_slot = let_slots(sc->curlet);
	  let_counter = sc->capture_let_counter;
	}
      sc->code = cdr(sc->code);
      if (is_pair(sc->code))
	{
	  const s7_pointer val = cdar(sc->code);
	  if (has_fx(val))
	    sc->value = fx_call(sc, val);
	  else
	    {
	      push_stack_direct(sc, OP_LET_STAR1);
	      sc->code = car(val);
	      return(true);
	    }}
      else break;
    }
  sc->code = sc->args; /* original sc->code set in push_stack above */
  if (is_symbol(car(sc->code)))
    {
      const s7_pointer name = car(sc->code), body = cddr(sc->code), args = cadr(sc->code);
      /* now we need to declare the new function (in the outer let) -- must delay this because init might reference same-name outer func */
      /*   but the let name might be shadowed by a variable: (let* x ((x 1))...) so the name's symbol_id can be incorrect */
      begin_temp(sc->x, make_closure_unchecked(sc, args, body, T_CLOSURE_STAR, (is_null(args)) ? 0 : CLOSURE_ARITY_NOT_SET));
      if (symbol_id(name) > let_id(let_outlet(sc->curlet)))
	{
	  const s7_int cur_id = symbol_id(name);
	  const s7_pointer cur_slot = local_slot(name);
	  symbol_set_id_unchecked(name, let_id(let_outlet(sc->curlet)));
	  add_slot_checked(sc, let_outlet(sc->curlet), name, sc->x);
	  symbol_set_id_unchecked(name, cur_id);
	  set_local_slot(name, cur_slot);
	}
      else add_slot_checked(sc, let_outlet(sc->curlet), name, sc->x);
      end_temp(sc->x);
      sc->code = body;
    }
  else sc->code = T_Pair(cdr(sc->code));
  return(false);
}

static void op_let_star_na(s7_scheme *sc)
{
  /* fx safe does not mean we can dispense with the inner lets (curlet is safe for example) */
  s7_uint let_counter = S7_INT64_MAX;
  sc->code = cdr(sc->code);
  for (s7_pointer last_slot = NULL, vars = car(sc->code); is_pair(vars); vars = cdr(vars))
    {
      const s7_pointer binding = car(vars);
      const s7_pointer val = fx_call(sc, cdr(binding)); /* eval in outer let */
      if (let_counter == sc->capture_let_counter)
	{
	  if (!last_slot)
	    {
	      add_slot_checked(sc, sc->curlet, car(binding), val);
	      last_slot = let_slots(sc->curlet);
	    }
	  else last_slot = add_slot_at_end(sc, let_id(sc->curlet), last_slot, car(binding), val);
	}
      else
	{
	  set_curlet(sc, inline_make_let_with_slot(sc, sc->curlet, car(binding), val));
	  last_slot = let_slots(sc->curlet);
	  let_counter = sc->capture_let_counter;
	}}
  sc->code = T_Pair(cdr(sc->code));
}

static void op_let_star_na_a(s7_scheme *sc)
{
  s7_uint let_counter = S7_INT64_MAX;
  sc->code = cdr(sc->code);
  for (s7_pointer last_slot = NULL, vars = car(sc->code); is_pair(vars); vars = cdr(vars))
    {
      const s7_pointer binding = car(vars);
      const s7_pointer val = fx_call(sc, cdr(binding));
      if (let_counter == sc->capture_let_counter)
	{
	  if (!last_slot)
	    {
	      add_slot_checked(sc, sc->curlet, car(binding), val);
	      last_slot = let_slots(sc->curlet);
	    }
	  else last_slot = add_slot_at_end(sc, let_id(sc->curlet), last_slot, car(binding), val);
	}
      else
	{
	  set_curlet(sc, inline_make_let_with_slot(sc, sc->curlet, car(binding), val));
	  last_slot = let_slots(sc->curlet);
	  let_counter = sc->capture_let_counter;
	}}
  sc->value = fx_call(sc, cdr(sc->code));
}

static void op_named_let_star(s7_scheme *sc)
{
  s7_pointer code = cdr(sc->code); /* code: (name vars ...) */
  set_curlet(sc, make_let(sc, sc->curlet));
  push_stack(sc, OP_LET_STAR1, code, cadr(code));
  sc->code = opt2_con(code);
}

static void op_let_star2(s7_scheme *sc)
{
  s7_pointer code = cdr(sc->code);
  /* check_stack_size(sc); */ /* t101-42 but commented out */
  push_stack(sc, OP_LET_STAR1, code, car(code));
  sc->code = opt2_con(code);
}


/* -------------------------------- letrec, letrec* -------------------------------- */
static void check_letrec(s7_scheme *sc, bool letrec)
{
  const s7_pointer code = cdr(sc->code);
  const s7_pointer caller = (letrec) ? sc->letrec_symbol : sc->letrec_star_symbol;

  if ((!is_pair(code)) ||                     /* (letrec . 1) */
      (!is_list(car(code))))                  /* (letrec 1 ...) */
    syntax_error_with_caller_nr(sc, "~A: variable list is messed up: ~A", 34, caller, sc->code);

  if (!is_pair(cdr(code)))                    /* (letrec ()) */
    syntax_error_with_caller_nr(sc, "~A has no body: ~A", 18, caller, sc->code);

  begin_small_symbol_set(sc);
  for (s7_pointer vars = car(code); is_not_null(vars); vars = cdr(vars))
    {
      s7_pointer sym, var;
      if (!is_pair(vars))                     /* (letrec ((a 1) . 2) ...) */
	syntax_error_with_caller_nr(sc, "~A: improper list of variables? ~A", 34, caller, sc->code);

      var = car(vars);
      if (!is_pair(var))                     /* (letrec (1 2) #t) */
	syntax_error_with_caller_nr(sc, "~A: bad variable ~S (should be a pair (name value))", 51, caller, var);

      sym = car(var);
      if (!is_symbol(sym))
	error_nr(sc, sc->syntax_error_symbol,
		 set_elist_5(sc, wrap_string(sc, "bad variable name ~W in ~A (it is ~A, not a symbol) in ~A", 57),
			     sym, caller, object_type_name(sc, sym),
			     object_to_string_truncated(sc, sc->code)));
      if (is_constant_symbol(sc, sym))
	error_nr(sc, sc->wrong_type_arg_symbol, set_elist_3(sc, cant_bind_immutable_string, caller, vars));

      if (!is_pair(cdr(var)))                /* (letrec ((x . 1))...) */
	{
	  if (is_null(cdr(var)))             /* (letrec ((x)) x) */
	    syntax_error_with_caller_nr(sc, "~A: variable declaration has no value?: ~A", 42, caller, var);
	  syntax_error_with_caller_nr(sc, "~A: variable declaration is not a proper list?: ~A", 50, caller, var);
	}
      if (is_not_null(cddr(var)))            /* (letrec ((x 1 2 3)) ...) */
	syntax_error_with_caller_nr(sc, "~A: variable declaration has more than one value?: ~A", 53, caller, var);

      /* check for name collisions -- this is needed in letrec* else which of the two legit values does our "rec" refer to, so to speak */
      if (symbol_is_in_small_symbol_set(sc, sym))
	syntax_error_with_caller_nr(sc, "~A: duplicate identifier: ~A", 28, caller, sym);
      add_symbol_to_small_symbol_set(sc, sym);
      set_local(sym);
    }
  end_small_symbol_set(sc);

  if (!s7_is_proper_list(sc, cdr(code)))
    syntax_error_with_caller_nr(sc, "stray dot in ~A body: ~S", 24, caller, cdr(code));

  for (s7_pointer vars = car(code); is_pair(vars); vars = cdr(vars))
    if (is_fxable(sc, cadar(vars)))
      set_fx_direct(cdar(vars), fx_choose(sc, cdar(vars), sc->curlet, let_symbol_is_safe_or_listed));

  pair_set_syntax_op(sc->code, (letrec) ? OP_LETREC_UNCHECKED : OP_LETREC_STAR_UNCHECKED);
}

static s7_pointer make_funclet(s7_scheme *sc, s7_pointer new_func, s7_pointer func_name, s7_pointer outer_let);

static void letrec_setup_closures(s7_scheme *sc)
{
  for (s7_pointer slot = let_slots(sc->curlet); is_not_slot_end(slot); slot = next_slot(slot))
    if (is_closure(slot_value(slot)))
      {
	const s7_pointer func = slot_value(slot);
	if ((!is_safe_closure(func)) ||
	    (!is_optimized(car(closure_body(func)))))
	  optimize_lambda(sc, true, slot_symbol(slot), closure_pars(func), closure_body(func));
	if (is_safe_closure_body(closure_body(func)))
	  {
	    set_safe_closure(func);
	    if (is_very_safe_closure_body(closure_body(func)))
	      set_very_safe_closure(func);
	  }
	make_funclet(sc, func, slot_symbol(slot), closure_let(func));
      }
}

static void op_letrec2(s7_scheme *sc)
{
  for (s7_pointer slot = let_slots(sc->curlet); is_not_slot_end(slot); slot = next_slot(slot))
    if (is_checked_slot(slot))
      slot_set_value(slot, slot_pending_value(slot));
  letrec_setup_closures(sc);
}

static bool op_letrec_unchecked(s7_scheme *sc)
{
  const s7_pointer code = cdr(sc->code);
  /*   get all local vars and set to #<undefined>
   *   get parallel list of values
   *   eval each member of values list with let still full of #<undefined>'s
   *   assign each value to its variable
   *   eval body
   * which means that (letrec ((x x)) x) is not an error -- it is #<undefined>.
   * but this assumes the environment is not changed by evaluating the exprs?
   * (letrec ((a (define b 1))) b) -- if let, the define takes place in the calling let, not the current let
   * (letrec ((f1 (lambda (x) (f2 (* 2 x))))) (define (f2 y) (- y 1)) (f1 3)) -> 5 (Guile says unbound f2)
   * I think I need to check here that slot_pending_value is set (using the is_checked bit below):
   *   (letrec ((i (begin (define xyz 37) 0))) (curlet)): (inlet 'i 0 'xyz 37)
   */
  set_curlet(sc, make_let(sc, sc->curlet));
  if (is_pair(car(code)))
    {
      s7_pointer slot;
      for (s7_pointer vars = car(code); is_not_null(vars); vars = cdr(vars))
	{
	  slot = add_slot_checked(sc, sc->curlet, caar(vars), sc->undefined);
	  slot_set_pending_value(slot, sc->undefined);
	  slot_set_expression(slot, cdar(vars));
	  set_checked_slot(slot);
	}
      for (slot = let_slots(sc->curlet); is_not_slot_end(slot) && (has_fx(slot_expression(slot))); slot = next_slot(slot))
	slot_set_pending_value(slot, fx_call(sc, slot_expression(slot)));
      if (is_not_slot_end(slot))
	{
	  push_stack(sc, OP_LETREC1, slot, code);
	  sc->code = car(slot_expression(slot));
	  return(true);
	}
      op_letrec2(sc);
    }
  sc->code = T_Pair(cdr(code));
  return(false);
}

static bool op_letrec1(s7_scheme *sc)
{
  s7_pointer slot;
  slot_set_pending_value(sc->args, sc->value);
  for (slot = next_slot(sc->args); is_not_slot_end(slot) && (has_fx(slot_expression(slot))); slot = next_slot(slot))
    slot_set_pending_value(slot, fx_call(sc, slot_expression(slot)));
  if (is_not_slot_end(slot))
    {
      push_stack(sc, OP_LETREC1, slot, sc->code);
      sc->code = car(slot_expression(slot));
      return(true);
    }
  op_letrec2(sc);
  sc->code = T_Pair(cdr(sc->code));
  return(false);
}


static bool op_letrec_star_unchecked(s7_scheme *sc)
{
  const s7_pointer code = cdr(sc->code);
  /* get all local vars and set to #<undefined>
   * eval each member of values list and assign immediately, as in let*
   * eval body
   */
  set_curlet(sc, make_let(sc, sc->curlet));
  if (is_pair(car(code)))
    {
      s7_pointer slot;
      for (s7_pointer vars = car(code); is_not_null(vars); vars = cdr(vars))
	{
	  slot = add_slot_checked(sc, sc->curlet, caar(vars), sc->undefined);
	  slot_set_expression(slot, cdar(vars));
	}
      let_set_slots(sc->curlet, reverse_slots(let_slots(sc->curlet)));

      for (slot = let_slots(sc->curlet); is_not_slot_end(slot) && (has_fx(slot_expression(slot))); slot = next_slot(slot))
	slot_set_value(slot, fx_call(sc, slot_expression(slot)));
      if (is_not_slot_end(slot))
	{
	  push_stack(sc, OP_LETREC_STAR1, slot, code);
	  sc->code = car(slot_expression(slot));
	  return(true);
	}}
  sc->code = T_Pair(cdr(code));
  return(false);
}

static bool op_letrec_star1(s7_scheme *sc)
{
  s7_pointer slot = sc->args;
  slot_set_value(slot, sc->value);

  for (slot = next_slot(slot); is_not_slot_end(slot) && (has_fx(slot_expression(slot))); slot = next_slot(slot))
    slot_set_value(slot, fx_call(sc, slot_expression(slot)));
  if (is_not_slot_end(slot))
    {
      push_stack(sc, OP_LETREC_STAR1, slot, sc->code);
      sc->code = car(slot_expression(slot));
      return(true);
    }
  letrec_setup_closures(sc);
  sc->code = T_Pair(cdr(sc->code));
  return(false);
}


/* -------------------------------- let-temporarily -------------------------------- */
static void check_let_temporarily(s7_scheme *sc)
{
  const s7_pointer form = sc->code, code = cdr(sc->code);
  bool all_fx, all_s7;

  if ((!is_pair(code)) ||                 /* (let-temporarily . 1) */
      (!is_list(car(code))))              /* (let-temporarily 1 ...) */
    syntax_error_nr(sc, "let-temporarily: variable list is messed up: ~A", 47, form);
  /* cdr(code) = body can be nil */

  all_fx = is_pair(car(code));
  all_s7 = all_fx;

  for (s7_pointer vars = car(code); is_not_null(vars); vars = cdr(vars))
    {
      s7_pointer var, sym;
      if (!is_pair(vars))                 /* (let-temporarily ((a 1) . 2) ...) */
	syntax_error_nr(sc, "let-temporarily: improper list of variables? ~A", 47, form);

      var = car(vars);
      if (!is_pair(var))                  /* (let-temporarily (1 2) #t) */
	syntax_error_nr(sc, "let-temporarily: bad variable ~S (it should be a pair (name value))", 67, var);

      sym = car(var);
      if (is_symbol(sym))
	{
	  if (is_constant_symbol(sc, sym)) /* (let-temporarily ((pi 3)) ...) */
	    error_nr(sc, sc->wrong_type_arg_symbol, set_elist_3(sc, cant_bind_immutable_string, sc->let_temporarily_symbol, vars));
	}
      else
	if (!is_pair(sym))               /* (let-temporarily ((1 2)) ...) */
	  syntax_error_nr(sc, "let-temporarily: bad variable ~S (it should be a symbol or a pair)", 66, sym);

      if (!is_pair(cdr(var)))            /* (let-temporarily ((x . 1))...) */
	syntax_error_nr(sc, "let-temporarily: variable declaration value is messed up: ~S", 60, var);

      if (is_not_null(cddr(var)))        /* (let-temporarily ((x 1 2 3)) ...) */
	syntax_error_nr(sc, "let-temporarily: variable declaration has more than one value?: ~A", 66, var);

      if ((all_fx) &&
	  ((!is_symbol(sym)) || (!is_fxable(sc, cadr(var))))) /* if all_fx, each var is (symbol fxable-expr) */
	all_fx = false;
      if ((all_s7) &&
	  ((!is_pair(sym)) || (car(sym) != sc->starlet_symbol) ||
	   (!is_quoted_symbol(sc, cadr(sym))) || (is_keyword(cadr(cadr(sym)))) ||
	   (!is_fxable(sc, cadr(var)))))
	all_s7 = false;
    }
  if (!s7_is_proper_list(sc, cdr(code)))
    syntax_error_nr(sc, "stray dot in let-temporarily body: ~S", 37, cdr(code));

  if ((all_fx) || (all_s7))
    {
      pair_set_syntax_op(form, (all_fx) ? ((is_null(cdar(code))) ? OP_LET_TEMP_A : OP_LET_TEMP_NA) : OP_LET_TEMP_S7);
      for (s7_pointer vars = car(code); is_pair(vars); vars = cdr(vars))
	fx_annotate_arg(sc, cdar(vars), sc->curlet);

      if ((optimize_op(form) == OP_LET_TEMP_A) && (is_pair(cdr(code))) && (is_null(cddr(code))) && (is_fxable(sc, cadr(code))))
	{
	  fx_annotate_arg(sc, cdr(code), sc->curlet);
	  pair_set_syntax_op(form, OP_LET_TEMP_A_A);
	}
      else
	if (all_s7) /* not OP_LET_TEMP_NA */
	  {
	    const s7_pointer var = caar(code);
	    if ((is_fxable(sc, cadr(var))) &&  /* code: ((((*s7* 'openlets) fxable-expr)) ...) */
		(is_null(cdar(code))))
	      {
		if ((is_quoted_symbol(sc, cadar(var))) &&
		    (starlet_symbol_id(cadr(cadar(var))) == sl_openlets)) /* (cadr(cadar(var)) == make_symbol_with_strlen(sc, "openlets"))) */
		  {
		    pair_set_syntax_op(form, OP_LET_TEMP_S7_OPENLETS);
		    set_opt1_pair(form, cdr(var));
		  }}}
      if ((is_fx_treeable(code)) && (curlet_has_slots(sc)))
	{
	  fx_curlet_tree(sc, code);
	  fx_curlet_tree_in(sc, code);
	}}
  else
    {
      pair_set_syntax_op(form, OP_LET_TEMP_UNCHECKED);
      if ((is_pair(car(code))) && (is_null(cdar(code))) && (is_pair(caar(code))))
	{
	  s7_pointer var = caar(code);
	  const s7_pointer val = cadr(var);
	  var = car(var);
	  if ((is_pair(var)) && (car(var) == sc->setter_symbol) && (is_pair(cdr(var))) && (is_pair(cddr(var))) && (val == sc->F))
	    {
	      /* (let-temporarily (((setter (slot-symbol cp) (slot-env cp)) #f)) ...) reactive.scm */
	      optimize_expression(sc, cadr(var), 0, sc->curlet, false);
	      optimize_expression(sc, caddr(var), 0, sc->curlet, false);
	      if ((is_fxable(sc, cadr(var))) && (is_fxable(sc, caddr(var))))
		{
		  fx_annotate_args(sc, cdr(var), sc->curlet);
		  pair_set_syntax_op(form, OP_LET_TEMP_SETTER);
		}}}}
}

static void op_let_temp_unchecked(s7_scheme *sc)
{
  sc->code = cdr(sc->code); /* step past let-temporarily */
  sc->args = list_4(sc, car(sc->code), sc->nil, sc->nil, sc->nil);
  push_stack_direct(sc, OP_GC_PROTECT);
  /* sc->args: varlist, settees, old_values, new_values */
}

static void op_let_temp_init1_1(s7_scheme *sc)
{
  if ((is_symbol(sc->value)) && (is_symbol_from_symbol(sc->value))) /* (let-temporarily (((symbol ...))) ..) */
    {
      clear_symbol_from_symbol(sc->value);
      if (is_immutable_symbol(sc->value))
	error_nr(sc, sc->wrong_type_arg_symbol, set_elist_3(sc, cant_bind_immutable_string, sc->let_temporarily_symbol, sc->value));
      sc->value = s7_symbol_value(sc, sc->value);
    }
  set_caddr(sc->args, cons(sc, sc->value, caddr(sc->args)));
}

static bool op_let_temp_init1(s7_scheme *sc)
{
  while (is_pair(car(sc->args)))
    {
      /* eval car, add result to old-vals list, if any vars undefined, error */
      s7_pointer binding = caar(sc->args);
      const s7_pointer settee = car(binding);
      const s7_pointer new_value = cadr(binding);
      set_cadr(sc->args, cons(sc, settee, cadr(sc->args)));
      binding = cdddr(sc->args);
      set_car(binding, cons_unchecked(sc, new_value, car(binding)));
      set_car(sc->args, cdar(sc->args));
      if (is_symbol(settee))                    /* get initial values */
	set_caddr(sc->args, cons_unchecked(sc, lookup_checked(sc, settee), caddr(sc->args)));
      else
	{
	  if (is_pair(settee))
	    {
	      push_stack_direct(sc, OP_LET_TEMP_INIT1);
	      sc->code = settee;
	      return(true);
	    }
	  set_caddr(sc->args, cons_unchecked(sc, new_value, caddr(sc->args)));
	}}
  set_car(sc->args, cadr(sc->args));
  return(false);
}


static goto_t op_let_temp_init2(s7_scheme *sc)
{
  /* now eval set car new-val, cadr=settees, cadddr=new_values */
  while (is_pair(car(sc->args)))
    {
      const s7_pointer settee = caar(sc->args), p = cdddr(sc->args);
      s7_pointer slot, new_value = caar(p);
      set_car(p, cdar(p));
      set_car(sc->args, cdar(sc->args));
      if ((!is_symbol(settee)) || (is_pair(new_value)))
	{
	  if (is_symbol(settee))
	    {
	      push_stack_direct(sc, OP_LET_TEMP_INIT2);          /* (let-temporarily (((*s7* 'print-length) 32)) ...) */
	      push_stack_no_args(sc, OP_SET_FROM_LET_TEMP, settee);
	      sc->code = new_value;
	      return(goto_eval);
	    }
	  sc->code = set_plist_3(sc, sc->set_symbol, settee, new_value);
	  push_stack_direct(sc, OP_LET_TEMP_INIT2);
	  return(goto_set_unchecked);
	}
      slot = s7_t_slot(sc, settee);
      if (!is_slot(slot))
	unbound_variable_error_nr(sc, settee);
      if (is_immutable_slot(slot))
	immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->let_temporarily_symbol, settee));
      if (is_symbol(new_value))
	new_value = lookup_checked(sc, new_value);
      slot_set_value(slot, (slot_has_setter(slot)) ? call_setter(sc, slot, new_value) : new_value);
    }
  set_car(sc->args, cadr(sc->args));
  /* pop_stack(sc); */ /* this clobbers sc->args! 7-May-22 */
  unstack_gc_protect(sc);         /* pop_stack_no_args(sc) in effect */
  sc->code = cdr(stack_end_code(sc));
  if (is_pair(sc->code))
    {
      push_stack_direct(sc, OP_LET_TEMP_DONE);
      return(goto_begin);
    }
  sc->value = sc->nil; /* so (let-temporarily (<vars)) -> () like begin I guess */
  return(fall_through);
}

bool op_let_temp_done1(s7_scheme *sc)
{
  while (is_pair(car(sc->args)))
    {
      const s7_pointer settee = caar(sc->args), p = cddr(sc->args);
      /* fprintf(stderr, "args: %s\n", display(sc->args)); */
      sc->value = caar(p);
      set_car(p, cdar(p));
      set_car(sc->args, cdar(sc->args));
      /* fprintf(stderr, "  args: %s\n", display(sc->args)); */

      if ((is_pair(settee)) && (car(settee) == sc->starlet_symbol) &&  /* (let-temporarily (((*s7* (symbol "print-length")) 43))...) */
	  ((is_symbol_and_keyword(cadr(settee))) ||
	   (is_quoted_symbol(sc, cadr(settee)))))
	{
	  s7_pointer sym = cadr(settee);
	  if (is_pair(sym)) sym = cadr(sym); else sym = keyword_symbol(sym);
	  starlet_set_1(sc, T_Sym(sym), sc->value);
	  /* fprintf(stderr, "sym: %s, val: %s, args: %s\n", display(sym), display(sc->value), display(sc->args)); */
	}
      else
	{
	  s7_pointer slot;
	  if (!is_symbol(settee))
	    {
	      push_stack_direct(sc, OP_LET_TEMP_DONE1); /* save args and (pending) body value==sc->code */
	      if ((is_pair(sc->value)) || (is_symbol(sc->value)))
		sc->code = set_plist_3(sc, sc->set_symbol, settee, set_plist_2(sc, sc->quote_function, sc->value));
	      else sc->code = set_plist_3(sc, sc->set_symbol, settee, sc->value);
	      return(false); /* goto set_unchecked */
	    }
	  slot = s7_t_slot(sc, settee);
	  if (is_immutable_slot(slot))
	    immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->let_temporarily_symbol, settee));
	  if (slot_has_setter(slot))             /* maybe setter changed in let-temp body? else setter has already checked the init value */
	    slot_set_value(slot, call_setter(sc, slot, sc->value));
	  else slot_set_value(slot, sc->value);
	}}
  pop_stack(sc); /* not unstack */
  sc->value = sc->code;
  if (is_multiple_value(sc->value))
    sc->value = splice_in_values(sc, multiple_value(sc->value));
  return(true);          /* goto start */
}



static bool op_let_temp_s7(s7_scheme *sc) /* all entries are of the form ((*s7* 'field) fx-able-value) */
{
  const s7_pointer code = cdr(sc->code); /* don't use sc->code here -- it can be changed */
  s7_pointer *end = sc->stack_end;
  for (s7_pointer vars = car(code); is_pair(vars); vars = cdr(vars))
    {
      s7_pointer old_value;
      const s7_pointer field = cadadr(caar(vars)); /* p: (((*s7* 'expansions?) #f)) -- no keywords here (see check_let_temporarily) */
      if (is_starlet_field_immutable(starlet_symbol_id(field)))
	immutable_object_error_nr(sc, set_elist_2(sc, wrap_string(sc, "let-temporarily: can't set! (*s7* '~S)", 38), field));
      old_value = starlet(sc, starlet_symbol_id(field));
      /* check_stack_size(sc); */ /* t101-42 but commented out (probably the #symbol stuff) */
      push_stack(sc, OP_LET_TEMP_S7_UNWIND, old_value, field);
    }
  for (s7_pointer vars = car(code); is_pair(vars); vars = cdr(vars), end += 4)
    starlet_set_1(sc, T_Sym(end[0]), fx_call(sc, cdar(vars)));
  sc->code = cdr(code);
  return(is_pair(sc->code)); /* sc->code can be null if no body */
}

static void op_let_temp_s7_unwind(s7_scheme *sc)
{
  starlet_set_1(sc, T_Sym(sc->code), sc->args);
  if (is_multiple_value(sc->value))
    sc->value = splice_in_values(sc, multiple_value(sc->value));
}

static bool op_let_temp_s7_openlets(s7_scheme *sc)
{
  s7_pointer new_val;
  push_stack_no_code(sc, OP_LET_TEMP_S7_OPENLETS_UNWIND, (sc->has_openlets) ? sc->T : sc->F);
  new_val = fx_call(sc, opt1_pair(sc->code));
  sc->has_openlets = (new_val != sc->F);
  sc->code = cddr(sc->code); /* cddr is body of let-temp */
  return(is_pair(sc->code));
}

static void op_let_temp_s7_openlets_unwind(s7_scheme *sc)
{
  sc->has_openlets = (sc->args != sc->F);
  if (is_multiple_value(sc->value))
    sc->value = splice_in_values(sc, multiple_value(sc->value));
}

void let_temp_done(s7_scheme *sc, s7_pointer args, s7_pointer let)
{
  /* called in call/cc, call-with-exit and, catch (unwind to catch) */
  check_stack_size(sc);
  push_stack_direct(sc, OP_GC_PROTECT);
  sc->args = T_Ext(args);
  set_curlet(sc, let);
  op_let_temp_done1(sc);
}

void let_temp_unwind(s7_scheme *sc, s7_pointer slot, s7_pointer new_value)
{
  if (slot_has_setter(slot)) /* setter has to be called because it might affect other vars (*clm-srate* -> mus-srate etc), but it should not change sc->value */
    {
      s7_pointer old_value = sc->value;
      slot_set_value(slot, call_setter(sc, slot, new_value)); /* s7_apply_function(sc, slot_setter(slot), set_plist_2(sc, slot_symbol(slot), new_value))); */
      sc->value = old_value;
    }
  else slot_set_value(slot, new_value);
}

void op_let_temp_unwind(s7_scheme *sc)
{
  let_temp_unwind(sc, sc->code, sc->args);
  if (is_multiple_value(sc->value))
    sc->value = splice_in_values(sc, multiple_value(sc->value));
}

static bool op_let_temp_na(s7_scheme *sc) /* all entries are of the form (symbol fx-able-value) */
{
  s7_pointer *end = sc->stack_end;
  sc->code = cdr(sc->code);

  for (s7_pointer vars = car(sc->code); is_pair(vars); vars = cdr(vars))
    {
      const s7_pointer var = car(vars);
      const s7_pointer settee = car(var);
      const s7_pointer slot = s7_slot(sc, settee);
      if (!is_slot(slot)) unbound_variable_error_nr(sc, settee);
      if (is_immutable_slot(slot))
	immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->let_temporarily_symbol, settee));
      push_stack(sc, OP_LET_TEMP_UNWIND, slot_value(slot), slot);
    }
  for (s7_pointer vars = car(sc->code); is_pair(vars); vars = cdr(vars), end += 4)
    {
      s7_pointer var = car(vars);
      s7_pointer new_val = fx_call(sc, cdr(var));
      const s7_pointer slot = end[0];
      if (slot_has_setter(slot))
	slot_set_value(slot, call_setter(sc, slot, new_val)); /* s7_apply_function(sc, slot_setter(slot), set_plist_2(sc, settee, new_val))); */
      else slot_set_value(slot, new_val);
    }
  sc->code = cdr(sc->code);
  return(is_pair(sc->code)); /* sc->code can be null if no body */
}

static bool op_let_temp_a(s7_scheme *sc) /* one entry */
{
  s7_pointer var, settee, slot;
  sc->code = cdr(sc->code);
  var = caar(sc->code);
  settee = car(var);
  slot = s7_slot(sc, settee);
  if (!is_slot(slot))        /* (define (f) (let-temporarily ((_asdf_ 32)) (+ 1 2))) (catch #t f (lambda args args)) (f) */
    unbound_variable_error_nr(sc, settee);
  if (is_immutable_slot(slot))
    immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->let_temporarily_symbol, settee));
  push_stack(sc, OP_LET_TEMP_UNWIND, slot_value(slot), slot);
  {
    s7_pointer new_val = fx_call(sc, cdr(var));
    if (slot_has_setter(slot))
      slot_set_value(slot, call_setter(sc, slot, new_val)); /* s7_apply_function(sc, slot_setter(slot), set_plist_2(sc, settee, new_val))); */
    else slot_set_value(slot, new_val);
  }
  sc->code = cdr(sc->code);
  return(is_pair(sc->code)); /* sc->code can be null if no body */
}

s7_pointer fx_let_temp_a_a(s7_scheme *sc, s7_pointer code) /* one entry, body is fx'd */
{
  s7_pointer result;
  op_let_temp_a(sc);
  result = fx_call(sc, sc->code);
  pop_stack(sc);
  let_temp_unwind(sc, sc->code, sc->args);
  return(result);
}

static bool op_let_temp_setter(s7_scheme *sc)
{
  s7_pointer var, slot, sym;
  const s7_pointer let = sc->curlet;
  sc->code = cdr(sc->code);
  var = caaar(sc->code);
  sym = fx_call(sc, cdr(var));
  set_curlet(sc, fx_call(sc, cddr(var)));
  slot = s7_t_slot(sc, sym);
  set_curlet(sc, let);
  push_stack(sc, OP_LET_TEMP_SETTER_UNWIND, slot_setter(slot), slot);
  slot_set_setter(slot, sc->F);
  sc->code = cdr(sc->code);
  return(is_pair(sc->code)); /* sc->code can be null if no body */
}

static void op_let_temp_setter_unwind(s7_scheme *sc)
{
  slot_set_setter(sc->code, sc->args);
  if (is_multiple_value(sc->value))
    sc->value = splice_in_values(sc, multiple_value(sc->value));
}


/* -------------------------------- quote -------------------------------- */



/* -------------------------------- and -------------------------------- */


static bool op_and_pair_p(s7_scheme *sc)
{
  if (!is_pair(lookup(sc, opt3_sym(sc->code)))) /* cadadr(sc->code) */
    {
      sc->value = sc->F;
      return(true);
    }
  sc->code = opt2_con(sc->code);                /* caddr(sc->code); */
  return(false);
}

static bool op_and_ap(s7_scheme *sc)
{
  /* we know fx_proc is set on sc->code, and there are only two branches */
  if (is_false(sc, fx_call(sc, cdr(sc->code))))
    {
      sc->value = sc->F;
      return(true);
    }
  sc->code = caddr(sc->code);
  return(false);
}

static void op_and_safe_p1(s7_scheme *sc) /* sc->code: (and (func...) (fx...)...) */
{
  sc->code = cdr(sc->code); /* new value will be pushed below */
  push_stack_no_args_direct(sc, OP_AND_SAFE_P_REST);
  sc->code = car(sc->code);
}

static bool op_and_safe_p2(s7_scheme *sc)
{
  sc->value = fx_call(sc, cdr(sc->code));
  if (is_false(sc, sc->value)) return(true);
  sc->code = cddr(sc->code);
  push_stack_no_args_direct(sc, OP_AND_SAFE_P_REST);
  sc->code = car(sc->code);
  return(false);
}

static bool op_and_safe_p3(s7_scheme *sc)
{
  sc->value = fx_call(sc, cdr(sc->code));
  if (is_false(sc, sc->value)) return(true);
  sc->code = cddr(sc->code);
  sc->value = fx_call(sc, sc->code);
  if (is_false(sc, sc->value)) return(true);
  sc->code = cadr(sc->code);
  return(false);
}


/* -------------------------------- or -------------------------------- */


static bool op_or_ap(s7_scheme *sc)
{
  /* we know fx_proc is set on sc->code, and there are only two branches */
  sc->value = fx_call(sc, cdr(sc->code));
  if (is_true(sc, sc->value))
    return(true);
  sc->code = caddr(sc->code);
  return(false);
}


/* -------------------------------- if -------------------------------- */
static void fb_if_annotate(s7_scheme *sc, s7_pointer code, s7_pointer form)
{
  if (optimize_op(form) == OP_IF_A_P)
    {
      if (is_fxable(sc, cadr(code)))
	{
	  pair_set_syntax_op(form, OP_IF_A_A);
	  fx_annotate_arg(sc, cdr(code), sc->curlet);
	  set_opt1_pair(form, cdr(code));
	  fb_annotate(sc, form, code, OP_IF_B_A);
	}
      else fb_annotate(sc, form, code, OP_IF_B_P);
    }
  if (optimize_op(form) == OP_IF_A_R)
    fb_annotate(sc, form, code, OP_IF_B_R);
  if (optimize_op(form) == OP_IF_A_N_N)
    fb_annotate(sc, form, cdar(code), OP_IF_B_N_N);
  if (optimize_op(form) == OP_IF_A_P_P)
    {
      if (is_fxable(sc, cadr(code)))
	{
	  set_opt1_pair(form, cdr(code));
	  if (is_fxable(sc, caddr(code)))
	    {
	      pair_set_syntax_op(form, OP_IF_A_A_A); /* b_a_a never happens? */
	      set_opt2_pair(form, cddr(code));
	    }
	  else
	    {
	      pair_set_syntax_op(form, OP_IF_A_A_P);
	      fb_annotate(sc, form, code, OP_IF_B_A_P);
	    }
	  fx_annotate_args(sc, cdr(code), sc->curlet);
	}
      else
	if (is_fxable(sc, caddr(code)))
	  {
	    pair_set_syntax_op(form, OP_IF_A_P_A);
	    fx_annotate_args(sc, cdr(code), sc->curlet);
	    set_opt2_pair(form, cddr(code));
	    fb_annotate(sc, form, code, OP_IF_B_P_A);
	  }
	else fb_annotate(sc, form, code, OP_IF_B_P_P);
    }
}

#define choose_if_optc(Opc, One, Reversed, Not) \
          ((One) ? ((Reversed) ? OP_ ## Opc ## _R : \
            ((Not) ? OP_ ## Opc ## _N : OP_ ## Opc ## _P)) : \
            ((Not) ? OP_ ## Opc ## _N_N : OP_ ## Opc ## _P_P))

void set_if_opts(s7_scheme *sc, s7_pointer form, bool one_branch, bool reversed) /* cdr(form) == sc->code */
{
  const s7_pointer code = cdr(form);
  s7_pointer test = car(code);
  bool not_case = false;

  if ((!reversed) &&
      (is_pair(test)) &&
      (car(test) == sc->not_symbol))
    {
      if (!is_proper_list_1(sc, cdr(test))) return; /* (not) or (not a b) */
      not_case = true;
      test = cadr(test);
    }

  set_opt1_any(form, cadr(code));
  if (!one_branch) set_opt2_any(form, caddr(code));

  if (is_pair(test))
    {
      if (is_optimized(test))
	{
	  if (is_h_safe_c_nc(test)) /* replace these with fx_and* */
	    {
	      pair_set_syntax_op(form, choose_if_optc(IF_A, one_branch, reversed, not_case));
	      if (not_case)
		{
		  set_fx(cdar(code), fx_choose(sc, cdar(code), sc->curlet, let_symbol_is_safe));
		  if (!reversed) set_opt3_pair(form, cdadr(form));
		}
	      else set_fx(code, fx_choose(sc, code, sc->curlet, let_symbol_is_safe));
	      if ((is_fx_treeable(code)) && (curlet_has_slots(sc))) fx_curlet_tree(sc, code);
	      fb_if_annotate(sc, code, form);
	      return;
	    }
	  if ((is_h_safe_c_s(test)) &&
	      (is_symbol(car(test))))
	    {
	      uint8_t typ = symbol_type(car(test));
	      if (typ > 0)
		{
		  pair_set_syntax_op(form, choose_if_optc(IF_IS_TYPE_S, one_branch, reversed, not_case));
		  set_opt3_byte(code, typ);
		  if (optimize_op(form) == OP_IF_IS_TYPE_S_P_P)
		    {
		      if (is_fxable(sc, caddr(code)))
			{
			  set_opt2_pair(form, cddr(code));
			  if (is_fxable(sc, cadr(code)))
			    {
			      set_opt1_pair(form, cdr(code));
			      fx_annotate_args(sc, cdr(code), sc->curlet);
			      pair_set_syntax_op(form, OP_IF_IS_TYPE_S_A_A);
			    }
			  else
			    {
			      set_opt1_any(form, cadr(code));
			      pair_set_syntax_op(form, OP_IF_IS_TYPE_S_P_A);
			      fx_annotate_arg(sc, cddr(code), sc->curlet);
			    }
			  if ((is_fx_treeable(code)) && (curlet_has_slots(sc))) fx_curlet_tree(sc, code);
			}
		      else
			if (is_fxable(sc, cadr(code)))
			  {
			    set_opt2_any(form, caddr(code));
			    set_opt1_pair(form, cdr(code));
			    fx_annotate_arg(sc, cdr(code), sc->curlet);
			    pair_set_syntax_op(form, OP_IF_IS_TYPE_S_A_P);
			    if ((is_fx_treeable(code)) && (curlet_has_slots(sc))) fx_curlet_tree(sc, code);
			  }}}
	      else
		{
		  pair_set_syntax_op(form, choose_if_optc(IF_opSq, one_branch, reversed, not_case));
		  if (not_case) set_opt1_pair(code, cadar(code)); /* code is cdr(if...): ((not (f sym)) ...) */
		}
	      clear_has_fx(code);
	      set_opt2_sym(code, cadr(test));
	      return;
	    }
	  if (is_fxable(sc, test))
	    {
	      if ((optimize_op(test) == OP_OR_2A) || (optimize_op(test) == OP_AND_2A))
		{
		  if (optimize_op(test) == OP_OR_2A)
		    pair_set_syntax_op(form, choose_if_optc(IF_OR2, one_branch, reversed, not_case));
		  else pair_set_syntax_op(form, choose_if_optc(IF_AND2, one_branch, reversed, not_case));
		  clear_has_fx(code);
		  set_opt2_pair(code, cdr(test));
		  set_opt3_pair(code, cddr(test));
		  return;
		}
	      if (optimize_op(test) == OP_AND_3A)
		{
		  pair_set_syntax_op(form, choose_if_optc(IF_AND3, one_branch, reversed, not_case));
		  clear_has_fx(code);
		  set_opt2_pair(code, cdr(test));
		  set_opt3_pair(code, cddr(test));
		  set_opt1_pair(code, cdddr(test));
		  return;
		}
	      pair_set_syntax_op(form, choose_if_optc(IF_A, one_branch, reversed, not_case));
	      if (not_case)
		{
		  set_fx_direct(cdar(code), fx_choose(sc, cdar(code), sc->curlet, let_symbol_is_safe));
		  if (!reversed) set_opt3_pair(form, cdadr(form));
		}
	      else set_fx_direct(code, fx_choose(sc, code, sc->curlet, let_symbol_is_safe));
	      fb_if_annotate(sc, code, form);
	    }
	  else
	    {
	      pair_set_syntax_op(form, choose_if_optc(IF_P, one_branch, reversed, not_case));
	      set_opt2_any(code, (one_branch) ? cadr(code) : cdr(code));
	      set_opt3_any(code, (not_case) ? cadar(code) : car(code));
	    }
	  if ((is_fx_treeable(code)) && (curlet_has_slots(sc)))
	    fx_curlet_tree(sc, code);
	}
      else
	{
	  pair_set_syntax_op(form, choose_if_optc(IF_P, one_branch, reversed, not_case));
	  clear_has_fx(code);
	  set_opt2_any(code, (one_branch) ? cadr(code) : cdr(code));
	  set_opt3_any(code, (not_case) ? cadar(code) : car(code));
	  if (is_symbol_and_syntactic(car(test)))
	    {
	      pair_set_syntax_op(test, symbol_syntax_op_checked(test));
	      if ((symbol_syntax_op(car(test)) == OP_AND) ||
		  (symbol_syntax_op(car(test)) == OP_OR))
		{
		  opcode_t new_op;
		  if (symbol_syntax_op(car(test)) == OP_AND)
		    check_and(sc, test);
		  else check_or(sc, test);
		  new_op = symbol_syntax_op_checked(test);
		  if ((new_op == OP_AND_P) || (new_op == OP_AND_AP) || (new_op == OP_AND_PAIR_P) ||
		      (new_op == OP_AND_N) || (new_op == OP_AND_SAFE_P1) || (new_op == OP_AND_SAFE_P2) || (new_op == OP_AND_SAFE_P3))
		    {
		      pair_set_syntax_op(form, choose_if_optc(IF_ANDP, one_branch, reversed, not_case));
		      set_opt2_any(code, (one_branch) ? cadr(code) : cdr(code));
		      set_opt3_pair(code, (not_case) ? cdadar(code) : cdar(code));
		    }
		  else
		    if ((new_op == OP_OR_P) || (new_op == OP_OR_AP))
		      {
			pair_set_syntax_op(form, choose_if_optc(IF_ORP, one_branch, reversed, not_case));
			set_opt2_any(code, (one_branch) ? cadr(code) : cdr(code));
			set_opt3_pair(code, (not_case) ? cdadar(code) : cdar(code));
		      }}}}}
  else /* test is symbol or constant, but constant here is nutty */
    if (is_safe_symbol(sc, test))
      {
	pair_set_syntax_op(form, choose_if_optc(IF_S, one_branch, reversed, not_case));
	if (not_case) set_opt1_sym(code, cadar(code)); /* code is cdr(if...): ((not sym) ...) */
	if (optimize_op(form) == OP_IF_S_P_P)
	  {
	    if (is_fxable(sc, caddr(code)))
	      {
		if ((is_fx_treeable(code)) && (curlet_has_slots(sc))) fx_curlet_tree(sc, code);
		set_opt2_pair(form, cddr(code)); /* opt1_any set above to cadr(code) */
		if (is_fxable(sc, cadr(code)))
		  {
		    pair_set_syntax_op(form, OP_IF_S_A_A);
		    fx_annotate_args(sc, cdr(code), sc->curlet);
		    set_opt1_pair(form, cdr(code));
		  }
		else
		  {
		    pair_set_syntax_op(form, OP_IF_S_P_A);
		    fx_annotate_arg(sc, cddr(code), sc->curlet);
		  }
		if ((is_fx_treeable(code)) && (curlet_has_slots(sc))) fx_curlet_tree(sc, code);
	      }
	    else
	      if (is_fxable(sc, cadr(code)))
		{
		  pair_set_syntax_op(form, OP_IF_S_A_P);
		  fx_annotate_arg(sc, cdr(code), sc->curlet);
		  if ((is_fx_treeable(code)) && (curlet_has_slots(sc))) fx_curlet_tree(sc, code);
		  set_opt1_pair(form, cdr(code));
		  set_opt2_any(form, caddr(code));
		}}}
}

/* (cond <> (else <>)) only happens in old-fashioned code, so set_if_opts covers if/when/unless but not cond */



static void op_if(s7_scheme *sc)
{
  sc->code = check_if(sc, sc->code);
  push_stack_no_args(sc, OP_IF1, cdr(sc->code));
  sc->code = car(sc->code);
}

static void op_if_unchecked(s7_scheme *sc)
{
  push_stack_no_args(sc, OP_IF1, cddr(sc->code));
  sc->code = cadr(sc->code);
}

static bool op_if1(s7_scheme *sc)
{
  sc->code = (is_true(sc, sc->value)) ? T_Pos(car(sc->code)) : T_Pos(car_unchecked(cdr(sc->code)));
  /* even pre-optimization, (if #f #f) ==> #<unspecified> because unique_car(sc->nil) = sc->unspecified */
  if (is_pair(sc->code))
    return(true);
  sc->value = (is_symbol(sc->code)) ? lookup_checked(sc, sc->code) : sc->code;
  return(false);
}


/* -------------------------------- when -------------------------------- */


static bool op_when_s(s7_scheme *sc)
{
  if (is_true(sc, lookup(sc, cadr(sc->code))))
    {
      push_stack_no_args(sc, sc->begin_op, opt3_pair(sc->code)); /* cdddr(sc->code) */
      sc->code = opt2_con(sc->code);                             /* caddr(sc->code) */
      return(false);
    }
  sc->value = sc->unspecified;
  return(true);
}

static bool op_when_a(s7_scheme *sc)
{
  if (is_true(sc, fx_call(sc, cdr(sc->code))))
    {
      push_stack_no_args(sc, sc->begin_op, T_Pair(cdr(opt3_pair(sc->code)))); /* cdddr(sc->code) */
      sc->code = car(opt3_pair(sc->code));                                    /* caddr(sc->code) */
      return(false);
    }
  sc->value = sc->unspecified;
  return(true);
}

static bool op_when_and_2a(s7_scheme *sc)
{
  if ((is_true(sc, fx_call(sc, opt2_pair(sc->code)))) && (is_true(sc, fx_call(sc, cdr(opt2_pair(sc->code))))))
    {
      push_stack_no_args(sc, sc->begin_op, T_Pair(cdr(opt3_pair(sc->code)))); /* cdddr(sc->code) */
      sc->code = car(opt3_pair(sc->code));                                    /* caddr(sc->code) */
      return(false);
    }
  sc->value = sc->unspecified;
  return(true);
}

static bool op_when_and_3a(s7_scheme *sc)
{
  if ((is_true(sc, fx_call(sc, opt2_pair(sc->code)))) &&
      (is_true(sc, fx_call(sc, cdr(opt2_pair(sc->code))))) &&
      (is_true(sc, fx_call(sc, cddr(opt2_pair(sc->code))))))
    {
      push_stack_no_args(sc, sc->begin_op, T_Pair(cdr(opt3_pair(sc->code)))); /* cdddr(sc->code) */
      sc->code = car(opt3_pair(sc->code));                                    /* caddr(sc->code) */
      return(false);
    }
  sc->value = sc->unspecified;
  return(true);
}

static void op_when_p(s7_scheme *sc)
{
  push_stack_no_args(sc, OP_WHEN_PP, cddr(sc->code));
  sc->code = cadr(sc->code);
}

static bool op_when_and_ap(s7_scheme *sc)
{
  s7_pointer andp = cdadr(sc->code);
  if (is_true(sc, fx_call(sc, andp)))
    {
      push_stack_no_args(sc, OP_WHEN_PP, cddr(sc->code));
      sc->code = cadr(andp);
      return(false);
    }
  sc->value = sc->unspecified;
  return(true);
}

static bool op_when_pp(s7_scheme *sc)
{
  if (is_true(sc, sc->value))
    {
      if_pair_set_up_begin_unchecked(sc);
      return(false);
    }
  sc->value = sc->unspecified;
  return(true);
}


/* -------------------------------- unless -------------------------------- */


static bool op_unless_s(s7_scheme *sc)
{
  if (is_false(sc, lookup(sc, cadr(sc->code))))
    {
      push_stack_no_args(sc, sc->begin_op, opt3_pair(sc->code)); /* cdddr(sc->code) */
      sc->code = opt2_con(sc->code);                             /* caddr(sc->code) */
      return(false);
    }
  sc->value = sc->unspecified;
  return(true);
}

static bool op_unless_a(s7_scheme *sc)
{
  if (is_false(sc, fx_call(sc, cdr(sc->code))))
    {
      push_stack_no_args(sc, sc->begin_op, opt3_pair(sc->code)); /* cdddr(sc->code) */
      sc->code = opt2_con(sc->code);                             /* caddr(sc->code) */
      return(false);
    }
  sc->value = sc->unspecified;
  return(true);
}

static void op_unless_p(s7_scheme *sc)
{
  push_stack_no_args(sc, OP_UNLESS_PP, cddr(sc->code));
  sc->code = cadr(sc->code);
}

static bool op_unless_pp(s7_scheme *sc)
{
  if (is_false(sc, sc->value))
    {
      if_pair_set_up_begin_unchecked(sc);
      return(false);
    }
  sc->value = sc->unspecified;
  return(true);
}


/* -------------------------------- begin -------------------------------- */
static bool op_begin(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer form = cdr(code);
  if (!s7_is_proper_list(sc, form))    /* proper list includes () */
    syntax_error_nr(sc, "unexpected dot? ~A", 18, code);
  if (is_null(form))                   /* (begin) -> () */
    {
      sc->value = sc->nil;
      return(true);
    }
  pair_set_syntax_op(sc->code, ((is_pair(cdr(form))) && (is_null(cddr(form)))) ? OP_BEGIN_2_UNCHECKED : OP_BEGIN_UNCHECKED); /* begin_1 doesn't happen much */
  return(false);
}


/* -------------------------------- define -------------------------------- */
static s7_pointer print_truncate(s7_scheme *sc, s7_pointer code)
{
  if (tree_len(sc, code) > sc->print_length)
    {
      s7_pointer obj;
      const s7_int old_len = sc->print_length;
      sc->print_length = old_len * 10;
      obj = object_to_string_truncated(sc, code);
      sc->print_length = old_len;
      return(obj);
    }
  return(code);
}

static void check_define(s7_scheme *sc)
{
  s7_pointer func, caller;
  const s7_pointer code = cdr(sc->code);
  const bool starred = (sc->cur_op == OP_DEFINE_STAR);
  if (starred)
    {
      caller = sc->define_star_symbol;
      sc->cur_op = OP_DEFINE_STAR_UNCHECKED;
    }
  else caller = (sc->cur_op == OP_DEFINE) ? sc->define_symbol : sc->define_constant_symbol;

  if (!is_pair(code))
    syntax_error_with_caller_nr(sc, "~A: nothing to define? ~A", 25, caller, sc->code); /* (define) */

  if (!is_pair(cdr(code)))
    {
      if (is_null(cdr(code)))
	syntax_error_with_caller_nr(sc, "~A: no value? ~A", 16, caller, sc->code);  /* (define var) */
      syntax_error_with_caller_nr(sc, "~A: stray dot? ~A", 17, caller, sc->code);   /* (define var . 1) */
    }
  if (!is_pair(car(code)))
    {
      if (is_not_null(cddr(code)))                                               /* (define var 1 . 2) */
	error_nr(sc, sc->syntax_error_symbol,
		 set_elist_3(sc, wrap_string(sc, "~A: more than one value? ~A", 27), caller, print_truncate(sc, sc->code)));
      if (starred)
	error_nr(sc, sc->syntax_error_symbol,
		 set_elist_4(sc, wrap_string(sc, "~A's first argument, ~A, is ~A but should be a list: (name ...)", 63),
			     caller, car(code), object_type_name(sc, car(code))));
      func = car(code);
      if (!is_symbol(func))                                                      /* (define 3 a) */
	syntax_error_with_caller2_nr(sc, "~A: can't define ~W (~A); it should be a symbol or a non-nil list", 65, caller, func, object_type_name(sc, func));
      if (is_keyword(func))                                                      /* (define :hi 1) */
	syntax_error_with_caller_nr(sc, "~A ~A: keywords are constants", 29, caller, func);
      if (is_syntactic_symbol(func))                                             /* (define and a) */
	{
	  if (sc->safety > no_safety)
	    s7_warn(sc, 256, "%s: syntactic keywords tend to behave badly if redefined: %s\n", display(func), display_truncated(sc->code));
	  set_local(func);
	}

      if ((is_pair(cadr(code))) &&               /* look for (define sym (lambda ...)) and treat it like (define (sym ...)...) */
	  ((caadr(code) == sc->lambda_symbol) ||
	   (caadr(code) == sc->lambda_star_symbol)) &&
	  (is_global(caadr(code))))
	{
	  if ((is_defined_global(func)) && (is_immutable(global_slot(func))) && (initial_value_is_defined(sc, func)))
	    immutable_object_error_nr(sc, set_elist_3(sc, wrap_string(sc, "can't ~A ~S: it is immutable", 28), caller, func));
	  if (!is_pair(cdadr(code)))                                             /* (define x (lambda . 1)) */
	    syntax_error_with_caller_nr(sc, "~A: stray dot? ~A", 17, caller, sc->code);
	  if (!is_pair(cddr(cadr(code))))                                        /* (define f (lambda (arg))) */
	    syntax_error_with_caller_nr(sc, "~A: no body: ~A", 15, caller, sc->code);
	  if (caadr(code) == sc->lambda_star_symbol)
	    check_lambda_star_args(sc, cadadr(code), cddr(cadr(code)), cadr(code));
	  else check_lambda_args(sc, cadadr(code), NULL, cadr(code));
	  optimize_lambda(sc, caadr(code) == sc->lambda_symbol, func, cadadr(code), cddr(cadr(code)));
	}}
  else
    {
      func = caar(code);
      if (!is_symbol(func))                                                      /* (define (3 a) a) */
	syntax_error_with_caller2_nr(sc, "~A: can't define ~S, ~A (should be a symbol or a non-nil list)", 62, caller, func, object_type_name(sc, func));
      if (is_syntactic_symbol(func))                                             /* (define (and a) a) */
	{
	  if (sc->safety > no_safety)
	    s7_warn(sc, 256, "%s: syntactic keywords tend to behave badly if redefined: %s\n", display(func), display_truncated(sc->code));
	  set_local(func);
	}
      if ((is_defined_global(func)) && (is_immutable(global_slot(func))) && (initial_value_is_defined(sc, func)))     /* (define (abs x) 1) after (immutable! abs) */
	immutable_object_error_nr(sc, set_elist_3(sc, wrap_string(sc, "can't ~A ~S: it is immutable", 28), caller, func));
      if (starred)
	set_cdar(code, check_lambda_star_args(sc, cdar(code), cdr(code), sc->code));
      else check_lambda_args(sc, cdar(code), NULL, sc->code);
      optimize_lambda(sc, !starred, func, cdar(code), cdr(code));
    }
  if (sc->cur_op == OP_DEFINE)
    {
      if ((is_pair(car(code))) &&
	  (!is_possibly_constant(func)))
	pair_set_syntax_op(sc->code, OP_DEFINE_FUNCHECKED);
      else pair_set_syntax_op(sc->code, OP_DEFINE_UNCHECKED);
    }
  else pair_set_syntax_op(sc->code, (starred) ? OP_DEFINE_STAR_UNCHECKED : OP_DEFINE_CONSTANT_UNCHECKED);
}

static bool op_define_unchecked(s7_scheme *sc)
{
  const s7_pointer code = cdr(sc->code);
  s7_pointer locp;

  if ((is_pair(car(code))) && (has_location(car(code))))
    locp = car(code);
  else locp = ((is_pair(cadr(code))) && (has_location(cadr(code)))) ? cadr(code) : sc->nil;

  if ((sc->cur_op == OP_DEFINE_STAR_UNCHECKED) && /* sc->cur_op changed above if define* */
      (is_pair(cdar(code))))
    {
      sc->value = make_closure(sc, cdar(code), cdr(code), T_CLOSURE_STAR, CLOSURE_ARITY_NOT_SET);
      /* closure_body might not be cdr(code) after make_closure (add_trace) */
      if ((is_pair(locp)) && (has_location(locp)))
	{
	  pair_set_location(closure_body(sc->value), pair_location(locp));
	  set_has_location(closure_body(sc->value));
	}
      sc->code = caar(code);
      return(false);
    }
  if (!is_pair(car(code)))
    {
      const s7_pointer definee = car(code);
      sc->code = cadr(code);
      if (is_pair(sc->code))
	{
	  push_stack_no_args(sc, OP_DEFINE1, definee);
	  sc->cur_op = optimize_op(sc->code);
	  return(true);
	}
      sc->value = (is_symbol(sc->code)) ? lookup_global(sc, sc->code) : sc->code;
      sc->code = definee;
    }
  else
    {
      const s7_pointer args = cdar(code);
      /* a closure.  If we called this same code earlier (a local define), the only thing
       *   that is new here is the environment -- we can't blithely save the closure object
       *   in opt2 somewhere, and pick it up the next time around (since call/cc might take
       *   us back to the previous case).  We also can't re-use opt2(sc->code) because opt2
       *   is not cleared in the gc.
       */
      const s7_pointer func = make_closure(sc, args, cdr(code), T_CLOSURE | ((!s7_is_proper_list(sc, args)) ? T_COPY_ARGS : 0), (is_null(args)) ? 0 : CLOSURE_ARITY_NOT_SET);
      if ((is_pair(locp)) && (has_location(locp)))
	{
	  pair_set_location(closure_body(func), pair_location(locp));
	  set_has_location(closure_body(func));
	}
      sc->value = T_Ext(func);
      sc->code = caar(code);
    }
  return(false);
}

static s7_pointer make_funclet(s7_scheme *sc, s7_pointer new_func, s7_pointer func_name, s7_pointer outer_let)
{
  s7_pointer new_let, pars;
  new_cell_unchecked(sc, new_let, T_LET | T_FUNCLET);
  let_set_id(new_let, ++sc->let_number);
  let_set_outlet(new_let, outer_let);
  closure_set_let(new_func, new_let);
  funclet_set_function(new_let, func_name); /* *function* returns at least funclet_function */
  let_set_slots(new_let, slot_end);

  pars = closure_pars(new_func);
  if (is_null(pars))
    {
      let_set_slots(new_let, slot_end);
      return(new_let);
    }
  if (is_safe_closure(new_func))
    {
      s7_pointer last_slot = NULL;
      if (is_closure(new_func))
	{
	  if (is_pair(pars))
	    {
	      last_slot = make_slot(sc, car(pars), sc->nil);
	      slot_set_next(last_slot, slot_end);
	      let_set_slots(new_let, last_slot);
	      symbol_set_local_slot(car(pars), let_id(new_let), last_slot);
	      for (pars = cdr(pars); is_pair(pars); pars = cdr(pars))
		last_slot = add_slot_at_end(sc, let_id(new_let), last_slot, car(pars), sc->nil);
	    }
	  if (is_symbol(pars))
	    {
	      if (last_slot)
		last_slot = add_slot_checked_at_end(sc, let_id(new_let), last_slot, pars, sc->nil);
	      else
		{
		  last_slot = make_slot(sc, pars, sc->nil);
		  slot_set_next(last_slot, slot_end);
		  let_set_slots(new_let, last_slot);
		  symbol_set_local_slot(pars, let_id(new_let), last_slot);
		}
	      set_is_rest_slot(last_slot);
	    }}
      else /* closure_star */
	{
	  s7_pointer slot, first_default = sc->nil;
	  let_set_slots(new_let, slot_end);
	  for (; is_pair(pars); pars = cdr(pars))
	    {
	      s7_pointer par = car(pars);
	      if (is_pair(par))
		{
		  const s7_pointer val = cadr(par);
		  slot = add_slot_checked(sc, new_let, car(par), sc->nil);
		  slot_set_expression(slot, val);
		  if ((is_symbol(val)) || (is_pair(val)))
		    {
		      if (is_null(first_default))
			first_default = slot;
		      set_slot_defaults(slot);
		    }}
	      else
		if (is_keyword(par))
		  {
		    if (par == sc->rest_keyword)
		      {
			pars = cdr(pars);
			slot = add_slot_checked(sc, new_let, car(pars), sc->nil);
			slot_set_expression(slot, sc->nil);
		      }}
		else
		  {
		    slot = add_slot_checked(sc, new_let, par, sc->nil);
		    slot_set_expression(slot, sc->F);
		  }}
	  if (is_symbol(pars))
	    {
	      slot = add_slot_checked(sc, new_let, pars, sc->nil);     /* set up rest pars */
	      set_is_rest_slot(slot);
	      slot_set_expression(slot, sc->nil);
	    }
	  if (is_not_slot_end(let_slots(new_let)))
	    {
	      let_set_slots(new_let, reverse_slots(let_slots(new_let)));
	      slot_set_pending_value(let_slots(new_let), first_default);
	    }}
      set_immutable_let(new_let);
    }
  else let_set_slots(new_let, slot_end); /* if unsafe closure, parameter-holding-let will be created on each call */
  return(new_let);
}

static bool op_define_constant(s7_scheme *sc)
{
  const s7_pointer code = cdr(sc->code);
  if ((!is_pair(code)) || (!is_pair(cdr(code)))) /* (define-constant) */
    syntax_error_nr(sc, "define-constant: not enough arguments: ~S", 41, sc->code);

  if (is_symbol_and_keyword(car(code)))        /* (define-constant :rest :allow-other-keys) */
    {
      if (car(code) == cadr(code))             /* (define-constant pi pi) returns pi */
	{
	  sc->value = car(code);
	  return(true);
	}
      syntax_error_with_caller_nr(sc, "~A ~A: keywords are constants", 29, sc->define_constant_symbol, car(code));
    }
  if ((is_symbol(car(code))) &&                /* (define-constant abs abs): "abs will not be touched" */
      (car(code) == cadr(code)) &&
      (is_global(car(code))) &&                /* else (let iter ... (define-constant iter iter) ...) -> segfault on later calls */
      (is_null(cddr(code))))
    {
      const s7_pointer sym = car(code);
      set_immutable_slot(global_slot(sym)); /* id == 0 so its global */
      set_possibly_constant(sym);
      sc->value = lookup_checked(sc, car(code));
      return(true);
    }
  push_stack_no_args(sc, OP_DEFINE_CONSTANT1, car(code));
  return(false);
}

static void op_define_constant1(s7_scheme *sc)
{
  if (is_pair(sc->code))
    sc->code = car(sc->code); /* (define-constant (ex3 a)...) */
  if (is_symbol(sc->code))
    {
      const s7_pointer slot = s7_t_slot(sc, sc->code);
      set_possibly_constant(sc->code);
      set_immutable_slot(slot);
      if (is_any_closure(slot_value(slot)))
	set_immutable(slot_value(slot)); /* for the optimizer mainly */
    }
}

static inline void define_funchecked(s7_scheme *sc)
{
  const s7_pointer code = cdr(sc->code);
  const s7_pointer func_name = caar(code);
  s7_pointer new_func;

  new_cell(sc, new_func, T_CLOSURE | ((!s7_is_proper_list(sc, cdar(code))) ? T_COPY_ARGS : 0));
  closure_set_pars(new_func, cdar(code));
  closure_set_body(new_func, cdr(code));
  if (is_pair(cddr(code))) set_closure_has_multiform(new_func); else set_closure_has_one_form(new_func);
  closure_set_setter(new_func, sc->F);
  closure_set_arity(new_func, CLOSURE_ARITY_NOT_SET);
  sc->capture_let_counter++;

  if (is_safe_closure_body(cdr(code)))
    {
      set_safe_closure(new_func);
      if (is_very_safe_closure_body(cdr(code)))
	set_very_safe_closure(new_func);
      make_funclet(sc, new_func, func_name, sc->curlet);
    }
  else closure_set_let(new_func, sc->curlet);  /* unsafe closures created by other functions do not support *function* */

  if (let_id(sc->curlet) < symbol_id(func_name))
    sc->let_number++; /* dummy let, force symbol lookup */

  /* see if func_name exists in curlet, reset its value if so */
  for (s7_pointer slot = let_slots(sc->curlet); is_not_slot_end(slot); slot = next_slot(slot))
    if (slot_symbol(slot) == func_name)
      {
	if (is_immutable_slot(slot))
	  syntax_error_nr(sc, "define ~S, but it is immutable", 30, func_name);
	slot_set_value(slot, new_func);
	symbol_set_local_slot(func_name, sc->let_number, slot);
	if (sc->curlet == sc->rootlet) set_global_value(func_name, new_func);
	set_local(func_name);
	sc->value = new_func;
	return;
      }
  /* else add a slot for func_name */
  if (sc->curlet == sc->rootlet) /* (let () (define (func) (with-let (rootlet) (define (f x) (+ x 1)))) (func) (func)) */
    s7_define(sc, sc->rootlet, func_name, new_func);
  else add_slot_unchecked(sc, sc->curlet, func_name, new_func, sc->let_number);
  sc->value = new_func;
}

static s7_pointer check_define_macro(s7_scheme *sc, opcode_t op, s7_pointer form)
{
  s7_pointer mac_name, args;
  const s7_pointer caller = cur_op_to_caller(sc, op);

  if (!is_pair(sc->code))                                           /* (define-macro . 1) */
    syntax_error_with_caller_nr(sc, "~A name missing (stray dot?): ~A", 32, caller, sc->code);
  if (!is_pair(car(sc->code)))                                      /* (define-macro a ...) */
    wrong_type_error_nr(sc, caller, 1, car(sc->code), wrap_string(sc, "a list: (name ...)", 18));

  mac_name = caar(sc->code);
  if (!is_symbol(mac_name))
    syntax_error_with_caller_nr(sc, "~A: ~S is not a symbol?", 23, caller, mac_name);
  if (is_syntactic_symbol(mac_name))
    {
      if (sc->safety > no_safety)
	s7_warn(sc, 256, "%s: syntactic keywords tend to behave badly if redefined: %s\n", display(mac_name), display_truncated(sc->code));
      set_local(mac_name);
    }
  if (is_constant_symbol(sc, mac_name))
    syntax_error_with_caller_nr(sc, "~A: ~S is constant", 18, caller, mac_name);

  if (!is_pair(cdr(sc->code)))                                    /* (define-macro (...)) */
    syntax_error_with_caller_nr(sc, "~A ~A, but no body?", 19, caller, mac_name);

  if (s7_list_length(sc, cdr(sc->code)) < 0)                      /* (define-macro (hi) 1 . 2) */
    error_nr(sc, sc->syntax_error_symbol,
	     set_elist_3(sc, wrap_string(sc, "~A: macro body messed up, ~A", 28), caller, sc->code));

  args = cdar(sc->code);
  if ((!is_list(args)) &&
      (!is_symbol(args)))
    error_nr(sc, sc->syntax_error_symbol,                      /* (define-macro (mac . 1) ...) */
	     set_elist_3(sc, wrap_string(sc, "macro ~A argument list is ~S?", 29), mac_name, args));

  if ((op == OP_DEFINE_MACRO) || (op == OP_DEFINE_BACRO) || (op == OP_DEFINE_EXPANSION))
    {
      for (; is_pair(args); args = cdr(args))
	if (!is_symbol(car(args)))
	  error_nr(sc, sc->syntax_error_symbol,                /* (define-macro (mac 1) ...) */
		   set_elist_3(sc, wrap_string(sc, "~A parameter name, ~A, is not a symbol", 38), caller, car(args)));
      check_lambda_args(sc, cdar(sc->code), NULL, form);
    }
  else set_cdar(sc->code, check_lambda_star_args(sc, args, NULL, form));
  return(sc->code);
}

static s7_pointer check_macro(s7_scheme *sc, opcode_t op, s7_pointer form)
{
  s7_pointer args;
  const s7_pointer caller = cur_op_to_caller(sc, op);

  if (!is_pair(sc->code)) /* sc->code = cdr(form) */           /* (macro) or (macro . 1) */
    syntax_error_with_caller_nr(sc, "~S: ~S has no parameters or body?", 33, caller, form);
  if (!is_pair(cdr(sc->code)))                                        /* (macro (a)) */
    syntax_error_with_caller_nr(sc, "~S: ~S has no body?", 19, caller, form);

  args = car(sc->code);
  if ((!is_list(args)) &&
      (!is_symbol(args)))
    error_nr(sc, sc->syntax_error_symbol,                      /* (macro #(0) ...) */
	     set_elist_2(sc, wrap_string(sc, "macro parameter list is ~S?", 27), args));

  if ((op == OP_MACRO) || (op == OP_BACRO))
    {
      for (; is_pair(args); args = cdr(args))
	if (!is_symbol(car(args)))
	  error_nr(sc, sc->syntax_error_symbol,                /* (macro (1) ...) */
		   set_elist_3(sc, wrap_string(sc, "~A parameter name, ~A, is not a symbol", 38), caller, car(args)));
      check_lambda_args(sc, car(sc->code), NULL, form);
    }
  else set_car(sc->code, check_lambda_star_args(sc, args, NULL, form));
  if (s7_list_length(sc, cdr(sc->code)) < 0)                   /* (macro () 1 . 2) */
    error_nr(sc, sc->syntax_error_symbol,
	     set_elist_3(sc, wrap_string(sc, "~A: macro body messed up, ~A", 28), caller, form));

  return(sc->code);
}

static void op_macro(s7_scheme *sc) /* (macro (x) `(+ ,x 1)) */
{
  const s7_pointer form = sc->code;
  sc->code = cdr(sc->code);
  if ((!is_pair(sc->code)) || (!mac_is_ok(sc->code))) /* (macro)? or (macro . #\a)? */
    {
      check_macro(sc, sc->cur_op, form);
      set_mac_is_ok(sc->code);                        /* the !is_pair case raised an error in check_macro */
    }
  sc->value = make_macro(sc, sc->cur_op, false);
}

static void op_define_macro(s7_scheme *sc)
{
  const s7_pointer form = sc->code;
  sc->code = cdr(sc->code);
  check_define_macro(sc, sc->cur_op, form);
  if ((is_immutable(sc->curlet)) &&
      (is_let(sc->curlet)))
    syntax_error_nr(sc, "define-macro ~S: let is immutable", 33, caar(sc->code)); /* need syntax_error_any_with_caller? */
  sc->value = make_macro(sc, sc->cur_op, true);
}

static bool unknown_any(s7_scheme *sc, s7_pointer func, s7_pointer code);

static opcode_t fixup_macro_d(s7_scheme *sc, opcode_t op, s7_pointer mac)
{
  if (closure_arity_unknown(mac))
    closure_set_arity(mac, s7_list_length(sc, closure_pars(mac)));
  return(op);
}

static inline bool op_macro_d(s7_scheme *sc, uint8_t typ)
{
  sc->value = lookup(sc, car(sc->code));
  if (type(sc->value) != typ)                     /* for-each (etc) called a macro before, now it's something else -- a very rare case (ca. 20 cases in s7test.scm) */
    return(unknown_any(sc, sc->value, sc->code)); /*   see m4 in tmac.scm, macro -> macro* could be handled in place: call apply_macro_star_1(sc) */
  sc->args = cdr(sc->code);                       /* used to copy here, but that appears to be unnecessary */
  sc->code = sc->value;                           /* the macro */
  check_stack_size(sc);                           /* (define-macro (f) (f)) (f) */
  push_stack_op_let(sc, OP_EVAL_MACRO);
  set_curlet(sc, inline_make_let(sc, closure_let(sc->code)));
  return(false);                                  /* fall into apply_lambda */
}

static void apply_macro_star_1(s7_scheme *sc);

static bool op_macro_star_d(s7_scheme *sc)
{
  if (op_macro_d(sc, T_MACRO_STAR)) return(true);
  apply_macro_star_1(sc);
  return(false);
}

static void transfer_macro_info(s7_scheme *sc, s7_pointer mac)
{
  const s7_pointer body = closure_body(mac);
  if (has_pair_macro(mac))
    {
      set_maclet(sc->curlet);
      funclet_set_function(sc->curlet, pair_macro(body));
    }
  if (has_location(body))
    {
      let_set_file(sc->curlet, pair_file_number(body));
      let_set_line(sc->curlet, pair_line_number(body));
      set_has_let_file(sc->curlet);
    }
}

void check_c_macro_args(s7_scheme *sc, s7_pointer mac, s7_pointer args)
{
  const s7_int len = proper_list_length(args);
  if (len < c_macro_min_args(sc->code))
    error_nr(sc, sc->wrong_number_of_args_symbol,
	     set_elist_4(sc, wrap_string(sc, "~A: not enough arguments: (~A~{~^ ~S~})", 39), sc->code, sc->code, sc->args));
  if (c_macro_max_args(sc->code) < len)
    error_nr(sc, sc->wrong_number_of_args_symbol,
	     set_elist_4(sc, wrap_string(sc, "~A: too many arguments: (~A~{~^ ~S~})", 37), sc->code, sc->code, sc->args));
}

static goto_t op_expansion(s7_scheme *sc)
{
  const s7_pointer caller = (is_pair(stack_top_args(sc))) ? car(stack_top_args(sc)) : sc->F; /* this can be garbage */
  if ((sc->stack_end > sc->stack_start) &&          /* there is a stack... */
      (stack_top_op(sc) != OP_READ_QUOTE) &&        /* '(expansion ...) */
      (stack_top_op(sc) != OP_READ_VECTOR) &&       /* #(expansion ...) */
      (!is_quote(sc, caller)) &&                        /* (#_quote ...) */
      (caller != sc->macroexpand_symbol) &&         /* (macroexpand (expansion ...)) */
      (caller != sc->define_expansion_symbol) &&    /* (define-expansion ...) being reloaded/redefined */
      (caller != sc->define_expansion_star_symbol)) /* (define-expansion* ...) being reloaded/redefined */
    {
      const s7_pointer symbol = car(sc->value);
      if (!is_let(sc->curlet)) set_curlet(sc, sc->rootlet);

      if (is_symbol(symbol)) /* maybe (#_cond-expand) etc */
	{
	  s7_pointer slot;
	  if ((is_global(symbol)) || (sc->curlet == sc->nil))
	    slot = global_slot(symbol);
	  else slot = s7_t_slot(sc, symbol);
	  sc->code = (is_slot(slot)) ? slot_value(slot) : sc->undefined;
	}
      else sc->code = symbol;

      if ((!is_any_macro(sc->code)) || (!is_expansion(sc->code)))
	clear_expansion(symbol);
      else
	{
	  /* call the reader macro */
	  sc->args = cdr(sc->value);
	  push_stack_no_code(sc, OP_EXPANSION, sc->nil);
	  if (is_c_macro(sc->code))
	    {
	      check_c_macro_args(sc, sc->code, sc->args);
	      sc->value = c_macro_call(sc->code)(sc, sc->args);
	      return(goto_start);
	    }
	  set_curlet(sc, make_let(sc, closure_let(sc->code)));
	  transfer_macro_info(sc, sc->code);
	  if (!is_macro_star(sc->code)) return(goto_apply_lambda);
	  apply_macro_star_1(sc); /* apply_lambda probably handles arg number checks */
	  return(goto_begin);
	  /* bacros don't seem to make sense here -- they are tied to the run-time environment,
	   *   procedures would need to evaluate their arguments in rootlet
	   */
	}}
  return(fall_through);
}

static void macroexpand_c_macro(s7_scheme *sc) /* callgrind shows this when it's actually calling apply_c_function (code is identical) */
{
  check_c_macro_args(sc, sc->code, sc->args);
  sc->value = c_macro_call(sc->code)(sc, sc->args);
}

static goto_t macroexpand(s7_scheme *sc)
{
  switch (type(sc->code))
    {
    case T_MACRO:      set_curlet(sc, make_let(sc, closure_let(sc->code)));                         return(goto_apply_lambda);
    case T_BACRO:      set_curlet(sc, make_let(sc, sc->curlet));                                    return(goto_apply_lambda);
    case T_MACRO_STAR: set_curlet(sc, make_let(sc, closure_let(sc->code))); apply_macro_star_1(sc); return(goto_begin);
    case T_BACRO_STAR: set_curlet(sc, make_let(sc, sc->curlet));            apply_macro_star_1(sc); return(goto_begin);
    case T_C_MACRO:    macroexpand_c_macro(sc);                                                     return(goto_start);
    default:           syntax_error_nr(sc, "macroexpand argument is not a macro call: ~A", 44, sc->args); /* maybe car(sc->args)? */
    }
  if (S7_DEBUGGING) fprintf(stderr, "%s[%d]: we should not be here\n", __func__, __LINE__);
  return(fall_through); /* for the compiler */
}

static goto_t op_macroexpand(s7_scheme *sc)
{
  const s7_pointer form = sc->code;
  sc->code = cdr(sc->code);
  /* mimic APPLY, but don't push OP_EVAL_MACRO or OP_EXPANSION
   *   (define-macro (mac a) `(+ ,a 1)) (macroexpand (mac 3)), sc->code: ((mac 3))
   */
  if ((!is_pair(sc->code)) ||
      (!is_pair(car(sc->code))))
    syntax_error_nr(sc, "macroexpand argument is not a macro call: ~A", 44, form);
  if (!is_null(cdr(sc->code)))
    syntax_error_nr(sc, "macroexpand: too many arguments: ~A", 35, form);

  if (is_pair(caar(sc->code)))                            /* (macroexpand ((symbol->value 'mac) (+ 1 2))) */
    {
      push_stack_no_args_direct(sc, OP_MACROEXPAND_1);
      sc->code = caar(sc->code);
      return(goto_eval);
    }
  sc->args = cdar(sc->code);
  if (!is_list(sc->args))                                  /* (macroexpand (mac . 7)) */
    syntax_error_nr(sc, "can't macroexpand ~S: the macro's argument list is not a list", 61, car(sc->code));

  if (!is_symbol(caar(sc->code)))
    {
      if (!is_any_macro(caar(sc->code)))
	syntax_error_nr(sc, "macroexpand argument is not a macro call: ~A", 44, sc->code);
      sc->code = caar(sc->code);
      return(macroexpand(sc));
    }
  sc->code = lookup_checked(sc, caar(sc->code));
  return(macroexpand(sc));
}

static goto_t op_macroexpand_1(s7_scheme *sc)
{
  sc->args = cdar(sc->code);
  sc->code = sc->value;
  return(macroexpand(sc));
}

static void op_eval_macro(s7_scheme *sc) /* after (scheme-side) macroexpansion, evaluate the resulting expression */
{
  /* (define-macro (hi a) `(+ ,a 1)), (hi 2), here with value: (+ 2 1) */
  if (is_multiple_value(sc->value))
    {
      /* a normal macro's result is evaluated (below) and its value replaces the macro invocation,
       *   so if a macro returns multiple values, evaluate each one, then replace the macro
       *   invocation with (apply values evaluated-results-in-a-list).  We need to save the
       *   new list of results, and where we are in the macro's output list, so code=macro output,
       *   args=new list.  If it returns (values), should we use #<unspecified>?  I think that
       *   happens now without generating a multiple_value object:
       *       (define-macro (hi) (values)) (hi) -> #<unspecified>
       *   (define-macro (ho) (values '(+ 1 2) '(* 3 4))) (+ 1 (ho) 3) -> 19
       *   (define-macro (ha) (values '(define a 1) '(define b 2))) (let () (ha) (+ a b)) -> 3
       */
      push_stack(sc, OP_EVAL_MACRO_MV, sc->nil, cdr(sc->value));
      sc->code = car(sc->value);
    }
  else sc->code = sc->value;
}

static bool op_eval_macro_mv(s7_scheme *sc)
{
  if (is_null(sc->code)) /* end of values list */
    {
      sc->value = splice_in_values(sc, multiple_value(proper_list_reverse_in_place(sc, cons(sc, sc->value, sc->args))));
      return(true);
    }
  push_stack(sc, OP_EVAL_MACRO_MV, cons(sc, sc->value, sc->args), cdr(sc->code));
  sc->code = car(sc->code);
  return(false);
}

static void op_finish_expansion(s7_scheme *sc)
{
  /* after the expander has finished, if a list was returned, we need to add some annotations.
   *   if the expander returned (values), the list-in-progress vanishes! (This mimics map and *#readers*).
   */
  if (SHOW_EVAL_OPS) fprintf(stderr, "  %s[%d]: op: %s, value: %s\n", __func__, __LINE__, op_names[stack_top_op(sc)], display_truncated(sc->value));
  if (sc->value == sc->no_value)
    {
      if (stack_top_op(sc) != OP_LOAD_RETURN_IF_EOF) /* latter op if empty expansion at top-level */
	{
	  if (stack_top_op(sc) != OP_READ_LIST)      /* OP_EVAL_STRING: (eval-string "(reader-cond...)") where reader-cond returns (values) */
	    sc->value = sc->F;                       /* (eval-string "") -> #f, was nil_string for awhile */
	  else set_stack_top_op(sc, OP_READ_NEXT);
	  /* OP_READ_DONE: (eval-string (object->string (with-input-from-string "(reader-cond ((provided? 'surreals) 123))" read))) */
	}}
  else
    if (is_pair(sc->value))
      sc->value = copy_body(sc, sc->value);
}


/* -------------------------------- with-let -------------------------------- */
s7_pointer fx_with_let_s(s7_scheme *sc, s7_pointer arg)
{
  const s7_pointer code = cdr(arg);
  s7_pointer let = lookup_checked(sc, car(code));
  const s7_pointer sym = cadr(code);
  s7_pointer val;
  if (!is_let(let))
    {
      let = find_let(sc, let);
      if (!is_let(let))
	{
	  s7_pointer new_let = find_let(sc, let);
	  if ((!is_let(new_let)) || (new_let == sc->rootlet))
	    find_let_error_nr(sc, sc->with_let_symbol, let, new_let, 1, set_mlist_1(sc, let));
	  let = new_let;
	}}
  /* let here if mock-hash can be (for example) (inlet 'value (hash-table 'b 2) 'mock-type mock-hash-table?)
   *   mock-hash has let-ref-fallback which calls (#_hash-table-ref (env 'value) sym) -> (env 'value) is a hash-table, so returns #f (missing-key-value?) if not in table
   *   we go directly to this function in check_with_let to avoid this ambiguity
   */
  val = let_ref(sc, let, sym); /* (with-let env s) -> (let-ref env s), "s" unevalled */
  if (val == sc->undefined)    /*   but sym can have the value #<undefined>: (with-let (inlet 'x #<undefined>) x) */
    {
      if (is_slot(global_slot(sym)))                    /* (let () (define (func) (with-let *s7* letrec*)) (func) (func)), .5 tlet */
	return(global_value(sym));                      /* used to check also that e=*s7* */
      if (is_slot(lookup_slot_with_let(sc, sym, let)))  /* check for explicit #<undefined> value! */
	return(sc->undefined);
      unbound_variable_error_nr(sc, sym);
    }
  return(val);
}

static bool check_with_let(s7_scheme *sc)
{
  const s7_pointer form = cdr(sc->code);
  if (SHOW_EVAL_OPS) fprintf(stderr, "  %s[%d]: op: %s, form: %s\n", __func__, __LINE__, op_names[stack_top_op(sc)], display_truncated(form));
  if (!is_pair(form))                            /* (with-let . "hi") */
    syntax_error_nr(sc, "with-let takes a let (an environment) argument: ~A", 50, sc->code);
  if (is_null(cdr(form)))                        /* (with-let e) */
    syntax_error_nr(sc, "with-let has no body: ~A", 24, sc->code);
  if (!s7_is_proper_list(sc, cdr(form)))         /* (with-let e . 3) */
    syntax_error_nr(sc, "stray dot in with-let body: ~S", 30, sc->code);
  if ((sc->safety > 1) && (is_symbol(car(form))) && (is_c_function(initial_value(car(form)))))
    s7_warn(sc, 256, "%s is a strange first argument to with-let\n", display(car(form)));  /* (with-let curlet ...) where they probably meant (with-let (curlet) ...) */
  set_current_code(sc, sc->code);
  if ((is_normal_symbol(car(form))) &&
      (is_normal_symbol(cadr(form))) && /* (with-let lt a) is not the same as (with-let lt :a) */
      (is_null(cddr(form))))
    {
      pair_set_syntax_op(sc->code, OP_WITH_LET_S);
      sc->value = fx_with_let_s(sc, sc->code);
      return(false);
    }
  else pair_set_syntax_op(sc->code, OP_WITH_LET_UNCHECKED);
  return(true);
}

static bool op_with_let_unchecked(s7_scheme *sc)
{
  sc->code = cdr(sc->code);
  sc->value = car(sc->code);
  if (!is_pair(sc->value))
    {
      if (is_symbol(sc->value))
	sc->value = lookup_checked(sc, sc->value);
      sc->code = cdr(sc->code);
      return(false);
    }
  push_stack_no_args(sc, OP_WITH_LET1, cdr(sc->code));
  sc->code = sc->value;   /* eval let arg */
  return(true);
}

static void activate_starlet(s7_scheme *sc)
{
  const s7_pointer new_let = let_copy(sc, sc->starlet); /* get fallback methods */
  const s7_pointer iter = s7_make_iterator(sc, sc->starlet);
  gc_protect_2_via_stack(sc, new_let, iter);
  iterator_carrier(iter) = cons_unchecked(sc, sc->F, sc->F);
  set_has_carrier(iter);
  while (true)
    {
      const s7_pointer field = s7_iterate(sc, iter); /* next *s7* field as '(symbol . value) */
      if (iterator_is_at_end(iter)) break;
      if (lookup_unexamined(sc, car(field)))
	add_slot_checked_with_id(sc, new_let, car(field), cdr(field));
    }
  set_curlet(sc, new_let);
  set_immutable_let(new_let);
  unstack_gc_protect(sc);
}

static void activate_with_let(s7_scheme *sc, s7_pointer let)
{
  if (!is_let(let)) /* (with-let . "hi") */
    {
      const s7_pointer new_let = find_let(sc, let); /* sc->nil/rootlet here means no let found */
      if (!is_let(new_let))
	error_nr(sc, sc->wrong_type_arg_symbol, set_elist_2(sc, wrap_string(sc, "with-let takes a let (an environment) argument: ~A", 50), let));
      let = new_let;
    }
  if (let == sc->rootlet)
    set_curlet(sc, let);         /* (with-let (rootlet) ...) */
  else
    if (let == sc->starlet)
      activate_starlet(sc);
    else
      {
	set_with_let_let(let);
	let_set_id(let, ++sc->let_number);
	set_curlet(sc, let);
	update_symbol_ids(sc, let);
      }
}


/* -------------------------------- cond -------------------------------- */


static bool op_cond_unchecked(s7_scheme *sc)
{
  sc->code = cdr(sc->code);
  if (has_fx(car(sc->code)))
    {
      sc->value = fx_call(sc, car(sc->code)); /* false -> fall through into cond1 */
      return(false);
    }
  push_stack_no_args_direct(sc, OP_COND1);    /* true -> push cond1, goto eval */
  sc->code = opt3_any(sc->code);              /* caar */
  return(true);
}

static bool op_cond_simple(s7_scheme *sc)     /* no => */
{
  sc->code = cdr(sc->code);
  if (has_fx(car(sc->code)))
    {
      sc->value = fx_call(sc, car(sc->code));
      return(false);
    }
  push_stack_no_args_direct(sc, OP_COND1_SIMPLE);
  sc->code = opt3_any(sc->code);  /* caar */
  return(true);
}

static bool op_cond_simple_o(s7_scheme *sc)  /* no =>, no null or multiform consequent */
{
  sc->code = cdr(sc->code);
  if (has_fx(car(sc->code)))
    {
      sc->value = fx_call(sc, car(sc->code));
      return(false);
    }
  push_stack_no_args_direct(sc, OP_COND1_SIMPLE_O);
  sc->code = opt3_any(sc->code);  /* caar */
  return(true);
}

static bool op_cond1(s7_scheme *sc)
{
  while (true)
    {
      if (is_true(sc, sc->value)) /* test is true, so evaluate result */
	{
	  sc->code = cdar(sc->code);
	  if (is_pair(sc->code))
	    {
	      if (is_null(cdr(sc->code)))
		{
		  if (has_fx(sc->code))
		    {
		      sc->value = fx_call(sc, sc->code);
		      pop_stack(sc);
		      return(true); /* goto top_no_pop */
		    }
		  sc->code = car(sc->code);
		  sc->cur_op = optimize_op(sc->code);
		  return(true);
		}
	      /* check_cond catches stray dots */
	      if (is_undefined_feed_to(sc, car(sc->code)))
		return(false);
	      if (has_fx(sc->code))
		{
		  /* 同 op_cond1_simple：fx 内可再进 eval 改写 sc->code，
		   * 保存/恢复后再遍历剩余表达式（issue #1741） */
		  const s7_pointer saved_code = sc->code;
		  sc->value = fx_call(sc, sc->code);
		  if (sc->code != saved_code)
		    sc->code = saved_code;
		  sc->code = cdr(sc->code);
		  if (is_pair(cdr(sc->code)))
		    push_stack_no_args(sc, sc->begin_op, cdr(sc->code));
		}
	      else push_stack_no_args(sc, sc->begin_op, T_Pair(cdr(sc->code)));
	      sc->code = car(sc->code);
	      sc->cur_op = optimize_op(sc->code);
	      return(true);
	    }
	  if ((S7_DEBUGGING) && (is_multiple_value(sc->value))) fprintf(stderr, "cond1 mv case %s\n", display(sc->value));
	  pop_stack(sc);
	  return(true);
	}
      sc->code = cdr(sc->code); /* go to next clause */
      if (is_null(sc->code))
	{
	  sc->value = sc->unspecified;
	  pop_stack(sc);
	  return(true);
	}
      if (has_fx(car(sc->code)))
	sc->value = fx_call(sc, car(sc->code));
      else
	{
	  push_stack_no_args_direct(sc, OP_COND1);
	  sc->code = caar(sc->code);
	  sc->cur_op = optimize_op(sc->code);
	  return(true);
	}}
  if (S7_DEBUGGING) fprintf(stderr, "%s[%d]: we should not be here\n", __func__, __LINE__);
  return(true); /* make the compiler happy */
}

static bool op_cond1_simple(s7_scheme *sc)
{
  while (true)
    {
      if (is_true(sc, sc->value))
	{
	  sc->code = T_Lst(cdar(sc->code));
	  if (is_null(sc->code))
	    {
	      if ((S7_DEBUGGING) && (is_multiple_value(sc->value))) fprintf(stderr, "cond1_simple mv case %s\n", display(sc->value));
	      pop_stack(sc);
	      return(true);
	    }
 	  if (!has_fx(sc->code))
	    return(false);
	  {
	    /* fx 契约上要求 fx 函数不改 sc->code，但 fx_c_nc 等包装的
	     * semisafe C 函数内部可能再进 eval（如 g_fold 回调里的
	     * g_subprocess-run-values），期间 sc->code 会被 eval 循环改写。
	     * 此处 fx_call 后还要继续遍历同一子句，必须保存/恢复 code，
	     * 否则在被改写的指针上 cdr/is_pair 会读到垃圾
	     * （UBSan: misaligned member access；特定布局下 SIGSEGV，
	     * 见 issue #1741）。 */
	    const s7_pointer saved_code = sc->code;
	    sc->value = fx_call(sc, sc->code);
	    if (sc->code != saved_code)
	      sc->code = saved_code;
	  }
	  sc->code = cdr(sc->code);
	  if (is_pair(sc->code)) return(false); /* goto begin */
	  pop_stack(sc);
	  return(true); /* goto top_no_pop */
	}
      sc->code = cdr(sc->code);
      if (is_null(sc->code))
	{
	  sc->value = sc->unspecified;
	  pop_stack(sc);
	  return(true);
	}
      if (has_fx(car(sc->code)))
	sc->value = fx_call(sc, car(sc->code));
      else
	{
	  push_stack_no_args_direct(sc, OP_COND1_SIMPLE);
	  sc->code = caar(sc->code);
	  sc->cur_op = optimize_op(sc->code);
	  return(true);
	}}
}

static bool op_cond1_simple_o(s7_scheme *sc)
{
  while (true)
    {
      if (is_true(sc, sc->value))
	{
 	  sc->code = cdar(sc->code);
 	  if (has_fx(sc->code))
 	    {
 	      sc->value = fx_call(sc, sc->code);
 	      return(true); /* goto start */
 	    }
 	  sc->code = car(sc->code);
	  return(false);
	}
      sc->code = cdr(sc->code);
      if (is_null(sc->code))
	{
	  sc->value = sc->unspecified;
	  return(true);
	}
      if (has_fx(car(sc->code)))
	sc->value = fx_call(sc, car(sc->code));
      else
	{
	  check_stack_size(sc); /* 4-May-21 snd-test */
	  push_stack_no_args_direct(sc, OP_COND1_SIMPLE_O);
	  sc->code = caar(sc->code);
	  return(false);
	}}
}

static bool op_cond_na_np(s7_scheme *sc)  /* all tests are fxable, results may be a mixture, no =>, no missing results */
{
  for (s7_pointer p = cdr(sc->code); is_pair(p); p = cdr(p))
    if (is_true(sc, fx_call(sc, car(p))))
      {
	for (s7_pointer p1 = T_Lst(cdar(p)); is_pair(p1); p1 = cdr(p1))
	  if (has_fx(T_Pair(p1)))
	    sc->value = fx_call(sc, p1);
	  else
	    {
	      if (is_pair(cdr(p1)))
		push_stack_no_args(sc, OP_COND_NA_NP_1, cdr(p1));
	      sc->code = car(p1);
	      return(false);
	    }
	return(true);
      }
  sc->value = sc->unspecified;
  return(true);
}

static bool op_cond_na_np_1(s7_scheme *sc)  /* continuing to handle a multi-statement result from cond_na_np */
{
  for (s7_pointer p = sc->code; is_pair(p); p = cdr(p))
    if (has_fx(T_Pair(p)))
      sc->value = fx_call(sc, p);
    else
      {
	if (is_pair(cdr(p)))
	  push_stack_no_args(sc, OP_COND_NA_NP_1, cdr(p));
	sc->code = car(p);
	return(false);
      }
  return(true);
}

static Inline bool inline_op_cond_na_np_o(s7_scheme *sc)  /* all tests are fxable, results may be a mixture, no =>, no missing results, all result one expr */
{ /* called once in eval, b case cb lg rclo str */
  for (s7_pointer args = cdr(sc->code); is_pair(args); args = cdr(args))
    if (is_true(sc, fx_call(sc, car(args))))
      {
	s7_pointer p1 = cdar(args);
	if (has_fx(T_Pair(p1)))
	  {
	    sc->value = fx_call(sc, p1);
	    return(true);
	  }
	sc->code = car(p1);
	return(false);
      }
  sc->value = sc->unspecified;
  return(true);
}

static inline bool fx_cond_value(s7_scheme *sc, s7_pointer args)
{
  if (has_fx(args))
    {
      sc->value = fx_call(sc, args);
      return(true);
    }
  sc->code = car(args);
  return(false);
}

static bool op_cond_na_2e(s7_scheme *sc)
{
  s7_pointer args = cdr(sc->code);
  return(fx_cond_value(sc, (is_true(sc, fx_call(sc, car(args)))) ? cdar(args) : cdadr(args)));
}

static bool op_cond_na_3e(s7_scheme *sc)
{
  s7_pointer args = cdr(sc->code);
  if (is_true(sc, fx_call(sc, car(args))))
    return(fx_cond_value(sc, cdar(args)));
  args = cdr(args);
  return(fx_cond_value(sc, (is_true(sc, fx_call(sc, car(args)))) ? cdar(args) : cdadr(args)));
}

static bool op_cond_feed(s7_scheme *sc)
{
  /* (cond (expr => p)) where p is (lambda (s) ...) -- see check_cond */
  sc->code = cdr(sc->code);
  if (has_fx(car(sc->code)))
    sc->value = fx_call(sc, car(sc->code));
  else
    {
      push_stack_no_args_direct(sc, OP_COND_FEED_1);
      sc->code = caar(sc->code);
      return(true);
    }
  return(false);
}

static void op_cond_feed_1(s7_scheme *sc)
{
  if ((S7_DEBUGGING) && (is_multiple_value(sc->value))) fprintf(stderr, "%s %s unexpected mv\n", __func__, display(sc->value));
  set_curlet(sc, inline_make_let_with_slot(sc, sc->curlet, caadr(opt2_lambda(sc->code)), sc->value));
  sc->code = caddr(opt2_lambda(sc->code));
}

static bool feed_to(s7_scheme *sc)
{
  if (is_multiple_value(sc->value))  /* (... ((values 1 2) => +)) more or less s7test.scm 29539 */
    {
      sc->args = multiple_value(sc->value);
      clear_multiple_value(sc->args);
      if (is_symbol(cadr(sc->code)))
	{
	  sc->code = lookup_global(sc, cadr(sc->code));  /* car is => */
	  return(true); /* goto APPLY */
	}}
  else
    {
      if (is_symbol(cadr(sc->code)))
	{
	  sc->code = lookup_global(sc, cadr(sc->code));  /* car is => */
	  sc->args = (needs_copied_args(sc->code)) ? list_1(sc, sc->value) : set_plist_1(sc, sc->value);
	  /* it would be nice to see T_C_FUNCTION here and call apply_c_function_unopt, but that requires either a switch (to continue) or putting this in the eval function */
	  return(true); /* goto APPLY */
	}
      sc->args = list_1(sc, sc->value);                 /* not plist here */
    }
  push_stack_direct(sc, OP_FEED_TO_1);
  sc->code = cadr(sc->code);                            /* need to evaluate the target function */
  return(false); /* goto EVAL */
}


/* -------------------------------- set! -------------------------------- */


static void op_set_s_c(s7_scheme *sc)
{
  s7_pointer slot = T_Slt(s7_t_slot(sc, cadr(sc->code)));
  if (is_immutable(slot))
    immutable_object_error_nr(sc, set_elist_3(sc, wrap_string(sc, "~S, but ~S is immutable", 23), sc->code, cadr(sc->code)));
  slot_set_value(slot, sc->value = opt1_con(cdr(sc->code)));
}

static inline void op_set_s_s(s7_scheme *sc)
{
  s7_pointer slot = T_Slt(s7_t_slot(sc, cadr(sc->code)));
  if (is_immutable(slot))
    immutable_object_error_nr(sc, set_elist_3(sc, wrap_string(sc, "~S, but ~S is immutable", 23), sc->code, cadr(sc->code)));
  slot_set_value(slot, sc->value = lookup(sc, opt2_sym(cdr(sc->code))));
}

static Inline void op_set_s_a(s7_scheme *sc)
{
  s7_pointer slot = T_Slt(s7_t_slot(sc, cadr(sc->code)));
  if (is_immutable(slot))
    immutable_object_error_nr(sc, set_elist_3(sc, wrap_string(sc, "~S, but ~S is immutable", 23), sc->code, cadr(sc->code)));
  slot_set_value(slot, sc->value = fx_call(sc, cddr(sc->code)));
}

static void op_set_s_p(s7_scheme *sc)
{
  check_stack_size(sc);
  push_stack_no_args(sc, OP_SET_SAFE, cadr(sc->code)); /* only path to op_set_safe, but we're not safe! cadr(sc->code) might be immutable */
  sc->code = caddr(sc->code);
}

static void op_set_safe(s7_scheme *sc) /* name is misleading -- we need to check for immutable slot, but no setter */
{
  s7_pointer slot = s7_t_slot(sc, sc->code);
  if (is_slot(slot))
    {
      if (is_immutable_slot(slot))
	immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->set_symbol, sc->code));
      slot_set_value(slot, sc->value);
    }
  else
    if ((is_let(sc->curlet)) && (has_let_set_fallback(sc->curlet)))
      sc->value = call_let_set_fallback(sc, sc->curlet, sc->code, sc->value);
    else unbound_variable_error_nr(sc, sc->code);
}

static void op_set_from_let_temp(s7_scheme *sc)
{
  s7_pointer settee = sc->code;
  s7_pointer slot = s7_t_slot(sc, settee);
  if (!is_slot(slot)) unbound_variable_error_nr(sc, settee);
  if (is_immutable_slot(slot))
    immutable_object_error_nr(sc, set_elist_2(sc, wrap_string(sc, "let-temporarily can't reset ~S: it is immutable!", 48), settee));
  slot_set_value(slot, (slot_has_setter(slot)) ? call_setter(sc, slot, sc->value) : sc->value);
}

static inline void op_set_cons(s7_scheme *sc)
{
  s7_pointer slot = s7_t_slot(sc, cadr(sc->code));
  slot_set_value(slot, sc->value = cons(sc, lookup(sc, opt2_sym(cdr(sc->code))), slot_value(slot)));  /* ([set!] bindings (cons v bindings)) */
}

static void op_increment_saa(s7_scheme *sc)
{
  s7_pointer slot, arg, val;
  sc->code = cdr(sc->code);
  slot = s7_t_slot(sc, car(sc->code));
  arg = opt2_pair(sc->code);               /* cddr(value) */
  val = fx_call(sc, cdr(arg));
  set_car(sc->t3_2, fx_call(sc, arg));
  set_car(sc->t3_3, val);
  set_car(sc->t3_1, slot_value(slot));
  slot_set_value(slot, sc->value = fn_proc(cadr(sc->code))(sc, sc->t3_1));
}

static void op_increment_sa(s7_scheme *sc)
{
  s7_pointer slot, arg;
  sc->code = cdr(sc->code);
  slot = s7_t_slot(sc, car(sc->code));
  arg = opt2_pair(sc->code);               /* cddr(value) */
  set_car(sc->t2_2, fx_call(sc, arg));
  set_car(sc->t2_1, slot_value(slot));
  slot_set_value(slot, sc->value = fn_proc(cadr(sc->code))(sc, sc->t2_1));
}

static void op_increment_ss(s7_scheme *sc)
{
  s7_pointer slot, arg;
  sc->code = cdr(sc->code);
  slot = s7_t_slot(sc, car(sc->code));
  arg = opt2_pair(sc->code);               /* cddr(value) */
  set_car(sc->t2_2, lookup(sc, car(arg)));
  set_car(sc->t2_1, slot_value(slot));
  slot_set_value(slot, sc->value = fn_proc(cadr(sc->code))(sc, sc->t2_1));
}

static no_return void no_setter_error_nr(s7_scheme *sc, s7_pointer obj)
{
  /* sc->code here is form without set!: ((abs 1) 2) from (set! (abs 1) 2)
   *   but in implicit case, (let ((L (list 0))) (set! (L 0 0) 2)), code is ((0 0) 2)
   *   at entry to s7_error: ((0 0 2)??  but we print something from define-hook-function if in the repl
   *   add indices and new-value args, is unevaluated code always available?
   */
  const int32_t typ = type(obj);
  if (!is_pair(car(sc->code))) sc->code = cdr(sc->code);

  if (is_any_c_function(caar(sc->code)))
    error_nr(sc, sc->no_setter_symbol,
	     set_elist_6(sc, wrap_string(sc, "~W (~A) does not have a setter: (set! (~W~{~^ ~S~}) ~S)", 55),
			 caar(sc->code), sc->type_names[typ], caar(sc->code), cdar(sc->code), cadr(sc->code)));
  error_nr(sc, sc->no_setter_symbol,
	   set_elist_5(sc, wrap_string(sc, "~A (~A) does not have a setter: (set! ~S ~S)", 44),
		       caar(sc->code), sc->type_names[typ],
		       (is_pair(car(sc->code))) ? copy_any_list(sc, car(sc->code)) : car(sc->code),
		       (is_pair(cadr(sc->code))) ? sc->z = copy_any_list(sc, cadr(sc->code)) : cadr(sc->code)));
  /* copy is necessary due to the way quoted lists|symbols are handled in op_set_with_let_1|2 and copy_tree
   *   copy_proper_list can fail: (let ((x #f)) (map set! `((set! x (+ x 1)) (* x 2)) (hash-table 'a 1)))
   */
}

static bool pair3_cfunc(s7_scheme *sc, s7_pointer obj, s7_pointer setf, s7_pointer arg, s7_pointer value)
{
  if (!c_function_is_aritable(setf, 2))
    error_nr(sc, sc->wrong_number_of_args_symbol,
	     set_elist_6(sc, wrap_string(sc, "set!: two arguments? (~A ~S ~S), ~A is (setter ~A)", 50), setf, arg, value, setf, obj));
  if (!is_safe_procedure(setf))
    sc->args = list_2(sc, arg, value);
  else sc->args = with_list_t2(sc, arg, value);
  sc->value = c_function_call(setf)(sc, sc->args);
  return(false);
}

static bool set_pair3(s7_scheme *sc, s7_pointer obj, s7_pointer arg, s7_pointer value)
{
  switch (type(obj))
    {
    case T_C_OBJECT:
      sc->value = (*(c_object_set(sc, obj)))(sc, with_list_t3(sc, obj, arg, value));
      break;

    case T_FLOAT_VECTOR:
      sc->value = g_fv_set_3(sc, with_list_t3(sc, obj, arg, value));
      break;
    case T_COMPLEX_VECTOR: /* cfft in tcomplex hits this */
      sc->value = complex_vector_set_p_ppp(sc, obj, arg, value);
      break;
    case T_INT_VECTOR:
      sc->value = g_iv_set_3(sc, with_list_t3(sc, obj, arg, value));
      break;
    case T_BYTE_VECTOR:
      sc->value = g_bv_set_3(sc, with_list_t3(sc, obj, arg, value));
      break;
    case T_VECTOR:
      if (vector_rank(obj) > 1)
	sc->value = g_vector_set(sc, with_list_t3(sc, obj, arg, value));
      else
	{
	  s7_int index;
	  if (!is_t_integer(arg))
	    error_nr(sc, sc->type_error_symbol, set_elist_2(sc, wrap_string(sc, "vector-set!: index must be an integer: ~S", 41), sc->code));
	  index = integer(arg);
	  if (index < 0)
	    error_nr(sc, sc->out_of_range_symbol, set_elist_2(sc, wrap_string(sc, "vector-set!: index must not be negative: ~S", 43), sc->code));
	  if (index >= vector_length(obj))
	    error_nr(sc, sc->out_of_range_symbol, set_elist_2(sc, wrap_string(sc, "vector-set!: index must be less than vector length: ~S", 54), sc->code));
	  if (is_immutable_vector(obj))
	    immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->vector_set_symbol, obj));
	  if (is_typed_vector(obj))
	    value = typed_vector_setter(sc, obj, index, value);
	  else vector_element(obj, index) = value;
	  sc->value = T_Ext(value);
	}
      break;

    case T_STRING:
      {
	s7_int index;
	if (!is_t_integer(arg))
	  error_nr(sc, sc->wrong_type_arg_symbol, set_elist_2(sc, wrap_string(sc, "index must be an integer: ~S", 28), sc->code));
	index = integer(arg);
	if (index < 0)
	  error_nr(sc, sc->out_of_range_symbol, set_elist_2(sc, wrap_string(sc, "index must not be negative: ~S", 30), sc->code));
	if (index >= string_length(obj))
	  error_nr(sc, sc->out_of_range_symbol, set_elist_2(sc, wrap_string(sc, "index must be less than sequence length: ~S", 43), sc->code));
	if (is_immutable_string(obj))
	  immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->string_set_symbol, obj));
	if (!is_character(value))
	  error_nr(sc, sc->wrong_type_arg_symbol, set_elist_2(sc, wrap_string(sc, "string-set!: value must be a character: ~S", 42), sc->code));
	string_value(obj)[index] = (char)s7_character(value);
	sc->value = value;
      }
      break;

    case T_PAIR:
      sc->value = g_list_set(sc, with_list_t3(sc, obj, arg, value));
      break;

    case T_HASH_TABLE:
      if (is_immutable_hash_table(obj))  /* not checked in s7_hash_table_set */
	immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->hash_table_set_symbol, obj));
      sc->value = s7_hash_table_set(sc, obj, arg, value);
      break;

    case T_LET:
      sc->value = let_set_2(sc, obj, arg, value); /* this checks immutable */
      break;

    case T_C_RST_NO_REQ_FUNCTION: case T_C_FUNCTION:
    case T_C_FUNCTION_STAR:      /* obj here is a c_function, but its setter could be a closure and vice versa below */
      if (is_c_function(c_function_setter(obj)))
	return(pair3_cfunc(sc, obj, c_function_setter(obj), arg, value));
      sc->code = c_function_setter(obj); /* closure/macro */
      sc->args = (needs_copied_args(sc->code)) ? list_2(sc, arg, value) : set_plist_2(sc, arg, value);
      return(true); /* goto APPLY; not redundant -- setter type might not match getter type */

    case T_C_MACRO: /* (set! (setter quasiquote) (lambda args args)) (define (f) (set! (quasiquote 1) (setter 'i))) (f) (f) */
      if (is_c_function(c_macro_setter(obj)))
	return(pair3_cfunc(sc, obj, c_macro_setter(obj), arg, value));
      sc->code = c_macro_setter(obj);
      sc->args = (needs_copied_args(sc->code)) ? list_2(sc, arg, value) : set_plist_2(sc, arg, value);
      return(true); /* goto APPLY; */

    case T_MACRO:   case T_MACRO_STAR:
    case T_BACRO:   case T_BACRO_STAR:
    case T_CLOSURE: case T_CLOSURE_STAR:
      if (is_c_function(closure_setter_or_map_list(obj)))
	return(pair3_cfunc(sc, obj, closure_setter(obj), arg, value));
      sc->code = closure_setter_or_map_list(obj);
      sc->args = (needs_copied_args(sc->code)) ? list_2(sc, arg, value) : set_plist_2(sc, arg, value);
      return(true); /* goto APPLY; */

    default:
      no_setter_error_nr(sc, obj); /* possibly a continuation/goto? */
    }
  return(false);
}

static bool op_set_opsq_a(s7_scheme *sc)        /* (set! (symbol) fxable) */
{
  s7_pointer setf, value;
  const s7_pointer code = cdr(sc->code), obj = lookup_checked(sc, caar(code));

  if ((is_sequence(obj)) && (!is_c_object(obj)))
    error_nr(sc, sc->wrong_number_of_args_symbol,
	     set_elist_3(sc, wrap_string(sc, "set!: not enough arguments for ~S: ~S", 37), caar(code), sc->code));

  setf = setter_p_pp(sc, obj, sc->curlet);
  if (is_any_macro(setf))
    {
      sc->code = setf;
      sc->args = cdr(code);
      return(true);
    }
  value = fx_call(sc, cdr(code));
  if (is_c_function(setf))
    {
      if (c_function_min_args(setf) > 1)
	error_nr(sc, sc->wrong_number_of_args_symbol,
		 set_elist_3(sc, wrap_string(sc, "set!: not enough arguments: (~A ~S)", 35), setf, value));
      sc->value = c_function_call(setf)(sc, with_list_t1(sc, value));
      return(false);
    }
  sc->code = setf;
  sc->args = list_1(sc, value);
  return(true);
}

static bool op_set_opsaq_a(s7_scheme *sc)        /* (set! (symbol fxable) fxable) */
{
  s7_pointer index, value;
  const s7_pointer code = cdr(sc->code), obj = lookup_checked(sc, caar(code));
  if (could_be_macro_setter(obj))
    {
      const s7_pointer setf = setter_p_pp(sc, obj, sc->curlet);
      if (is_any_macro(setf))
	{
	  sc->code = setf;
	  sc->args = pair_append(sc, cdar(code), cdr(code));
	  return(true); /* goto APPLY (if false, continue) */
	}}
  value = fx_call(sc, cdr(code));
  gc_protect_via_stack(sc, value);
  if (dont_eval_args(obj)) /* this check is expensive, 8 in tstar, similar lg, but it's faster than is_any_macro */
    index = cadar(code);   /* if obj is a c_macro, surely we don't want to evaluate cdar(code)? */
  else index = fx_call(sc, cdar(code));
  set_gc_protected2(sc, index);
  return(set_pair3(sc, obj, index, value));
  /* set_pair3 can assume goto apply as above, and can push the setter on the stack preparing to goto apply, but that means
   *   we can't blithely unstack_gc_protect.
   *   (set! (setter for-each) map) (define (func) (set! (for-each (make-vector '(2 3 4) 1)) (vector-append))) (func) (func)
   *   set_pair3 -> pair3_cfunc which returns false even if it invokes map so we have no way to tell whether we can unstack.
   */
}

static inline bool op_set_opsaq_p(s7_scheme *sc)
{
  const s7_pointer code = cdr(sc->code);
  /* ([set!] (car a) (cadr a)) */
  /* here the pair can't generate multiple values, or if it does, it's an error (caught below)
   *  splice_in_values will notice the OP_SET_opSAq_P_1 and complain.
   * (let () (define (hi) (let ((str "123")) (set! (str 0) (values #\a)) str)) (hi) (hi)) is "a23"
   * (let ((v (make-vector '(2 3) 0))) (set! (v (values 0 1)) 23) v) -> #2D((0 23 0) (0 0 0))
   */
  const s7_pointer obj = lookup_checked(sc, caar(code));
  if (could_be_macro_setter(obj))
    {
      s7_pointer setf = setter_p_pp(sc, obj, sc->curlet);
      if (is_any_macro(setf))
	{
	  sc->code = setf;
	  sc->args = pair_append(sc, cdar(code), cdr(code));
	  return(true); /* goto APPLY */
	}}
  push_stack(sc, OP_SET_opSAq_P_1, obj, code);
  sc->code = cadr(code);
  return(false);        /* goto EVAL */
}

static inline bool op_set_opsaq_p_1(s7_scheme *sc)
{
  s7_pointer value = sc->value;
  s7_pointer index;
  if (dont_eval_args(sc->args)) /* see above */
    index = cadar(sc->code);
  else index = fx_call(sc, cdar(sc->code));
  return(set_pair3(sc, sc->args, index, value)); /* not lookup, (set! (_!asdf!_ 3) 'a) -> unbound_variable */
}

static bool pair4_cfunc(s7_scheme *sc, s7_pointer obj, s7_pointer setf, s7_pointer index1, s7_pointer index2, s7_pointer value)
{
  if (!c_function_is_aritable(setf, 3))
    error_nr(sc, sc->wrong_number_of_args_symbol,
	     set_elist_7(sc, wrap_string(sc, "set!: three arguments? (~A ~S ~S ~S), ~A is (setter ~A)", 55), setf, index1, index2, value, setf, obj));
  if (!is_safe_procedure(setf))
    {
      sc->code = setf;
      sc->args = list_3(sc, index1, index2, value);
      return(true);
    }
  sc->value = c_function_call(setf)(sc, with_list_t3(sc, index1, index2, value));
  return(false);
}

static bool set_pair4(s7_scheme *sc, s7_pointer obj, s7_pointer index1, s7_pointer index2, s7_pointer value)
{
  switch (type(obj))
    {
    case T_C_OBJECT:
      sc->value = (*(c_object_ref(sc, obj)))(sc, with_list_t2(sc, obj, index1));
      return(set_pair3(sc, sc->value, index2, value));

    case T_FLOAT_VECTOR:
      sc->value = g_float_vector_set(sc, set_plist_4(sc, obj, index1, index2, value));
      break;
    case T_COMPLEX_VECTOR:
      sc->value = g_complex_vector_set(sc, set_plist_4(sc, obj, index1, index2, value));
      break;
    case T_INT_VECTOR:
      sc->value = g_int_vector_set(sc, set_plist_4(sc, obj, index1, index2, value));
      break;
    case T_BYTE_VECTOR:
      sc->value = g_byte_vector_set(sc, set_plist_4(sc, obj, index1, index2, value));
      break;
    case T_VECTOR:
      if (vector_rank(obj) == 2)
	sc->value = g_vector_set_4(sc, set_plist_4(sc, obj, index1, index2, value));
      else
	{
	  sc->value = g_vector_ref(sc, with_list_t2(sc, obj, index1));
	  return(set_pair3(sc, sc->value, index2, value));
	}
      break;

    case T_PAIR:
      sc->value = g_list_ref(sc, with_list_t2(sc, obj, index1));
      return(set_pair3(sc, sc->value, index2, value));

    case T_HASH_TABLE:
      sc->value = s7_hash_table_ref(sc, obj, index1);
      return(set_pair3(sc, sc->value, index2, value));

    case T_LET:
      sc->value = let_ref(sc, obj, index1);
      return(set_pair3(sc, sc->value, index2, value));

    case T_C_RST_NO_REQ_FUNCTION: case T_C_FUNCTION:
    case T_C_FUNCTION_STAR:      /* obj here is any_c_function, but its setter could be a closure and vice versa below */
      if (is_c_function(c_function_setter(obj)))
	return(pair4_cfunc(sc, obj, c_function_setter(obj), index1, index2, value));
      sc->code = c_function_setter(obj); /* closure|macro */
      sc->args = (needs_copied_args(sc->code)) ? list_3(sc, index1, index2, value) : set_plist_3(sc, index1, index2, value);
      return(true); /* goto APPLY; not redundant -- setter type might not match getter type */

    case T_C_MACRO: /* (set! (setter quasiquote) (lambda (a . b) a)) (let () (define (func) (set! (quasiquote 'a 0) 3)) (func) (func)) */
      if (is_c_function(c_macro_setter(obj)))
	return(pair4_cfunc(sc, obj, c_macro_setter(obj), index1, index2, value));
      sc->code = c_macro_setter(obj);
      sc->args = (needs_copied_args(sc->code)) ? list_3(sc, index1, index2, value) : set_plist_3(sc, index1, index2, value);
      return(true); /* goto APPLY; */

    case T_MACRO:   case T_MACRO_STAR:
    case T_BACRO:   case T_BACRO_STAR:
    case T_CLOSURE: case T_CLOSURE_STAR:
      if (is_c_function(closure_setter_or_map_list(obj)))
	return(pair4_cfunc(sc, obj, closure_setter(obj), index1, index2, value));
      sc->code = closure_setter_or_map_list(obj);
      sc->args = (needs_copied_args(sc->code)) ? list_3(sc, index1, index2, value) : set_plist_3(sc, index1, index2, value);
      return(true); /* goto APPLY; */

    default:
      no_setter_error_nr(sc, obj); /* possibly a continuation/goto or string */
    }
  return(false); /* goto start */
}

static bool op_set_opsaaq_a(s7_scheme *sc)        /* (set! (symbol fxable fxable) fxable) */
{
  s7_pointer index1, value;
  const s7_pointer code = cdr(sc->code), obj = lookup_checked(sc, caar(code));
  if (could_be_macro_setter(obj))
    {
      const s7_pointer setf = setter_p_pp(sc, obj, sc->curlet);
      if (is_any_macro(setf))
	{
	  sc->code = setf;
	  sc->args = pair_append(sc, cdar(code), cdr(code));
	  return(true);
	}}
  value = fx_call(sc, cdr(code));
  gc_protect_via_stack(sc, value);
  index1 = fx_call(sc, cdar(code));
  set_gc_protected2(sc, index1);
  {
    bool result = set_pair4(sc, obj, index1, fx_call(sc, cddar(code)), value);
    if (!result) unstack_gc_protect(sc); /* see comment under op_set_opsaq_a above */
    return(result);
  }
}

static bool op_set_opsaaq_p(s7_scheme *sc)
{
  const s7_pointer code = cdr(sc->code), obj = lookup_checked(sc, caar(code));
  if (could_be_macro_setter(obj))
    {
      const s7_pointer setf = setter_p_pp(sc, obj, sc->curlet);
      if (is_any_macro(setf))
	{
	  sc->code = setf;
	  sc->args = pair_append(sc, cdar(code), cdr(code));
	  return(true);
	}}
  push_stack(sc, OP_SET_opSAAq_P_1, obj, code);
  sc->code = cadr(code);
  return(false);
}

static bool op_set_opsaaq_p_1(s7_scheme *sc)
{
  const s7_pointer value = sc->value;
  bool result;
  s7_pointer index1 = fx_call(sc, cdar(sc->code));
  gc_protect_via_stack(sc, index1);
  result = set_pair4(sc, sc->args, index1, fx_call(sc, cddar(sc->code)), value);
  if (!result) unstack_gc_protect(sc);
  return(result);
}

static bool op_set1(s7_scheme *sc)
{
  const s7_pointer sym = T_Sym(sc->code);    /* protect from sc->code possible change in call_c_function_setter below */
  const s7_pointer slot = s7_slot(sc, sym);  /* if unbound variable hook here, we need the binding, not the current value */
  if (is_slot(slot))
    {
      if (is_immutable_slot(slot))
	{
	  if (s7_is_eqv(sc, slot_value(slot), sc->value)) return(true); /* (set! pi pi) -- this can be confusing! */
	  /* eqv? needed here because 0 != 0 if one is int_zero and the other a mutable_integer from a loop, etc */
	  immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->set_symbol, sym));
	}
      if (slot_has_setter(slot))
	{
	  const s7_pointer setter = slot_setter(slot);
	  if (is_c_function(setter))
	    sc->value = call_c_function_setter(sc, setter, sym, sc->value); /* perhaps better: apply_c_function -- has argnum error checks */
	  else
	    if (is_any_procedure(setter))
	      {
		/* don't push OP_EVAL_DONE here and call eval(sc, OP_APPLY) below -- setter might hit an error */
		/* 41297 (set! (v) val) where v=vector gets the setter, but calls vector-set! with no args */
		push_stack_no_args(sc, OP_SET_FROM_SETTER, slot);
		if (has_let_arg(setter))
		  sc->args = list_3(sc, sym, sc->value, sc->curlet);
		else sc->args = list_2(sc, sym, sc->value);   /* these lists are reused as the closure_let slots in apply_lambda via apply_closure */
		sc->code = setter;
		return(false); /* goto APPLY */
	      }}
      slot_set_value(slot, sc->value);
      symbol_increment_ctr(sym);            /* see define setfib example in s7test.scm -- I'm having second thoughts about this... */
      return(true); /* continue */
    }
  if ((!is_let(sc->curlet)) ||              /* (with-let (rootlet) (set! undef 3)) */
      (!has_let_set_fallback(sc->curlet)))  /* (with-let (mock-hash-table 'b 2) (set! b 3)) */
    {
      if (starlet_symbol_id(sym) != sl_no_field)
	error_nr(sc, sc->unbound_variable_symbol,
		 set_elist_5(sc, wrap_string(sc, "unbound variable ~S in (set! ~S ~S), perhaps you meant (*s7* '~S)?", 66), sym, sym, sc->value, sym));
      error_nr(sc, sc->unbound_variable_symbol, set_elist_4(sc, wrap_string(sc, "~S is unbound in (set! ~S ~S)", 29), sym, sym, sc->value));
    }
  sc->value = call_let_set_fallback(sc, sc->curlet, sym, sc->value);
  return(true);
}

static bool op_set_with_let_1(s7_scheme *sc)
{
  s7_pointer arg1, settee;
  const s7_pointer val = sc->value;
  /* from the T_SYNTAX branch of op_set_pair: (set! (with-let arg1 settee) val) as in let-temporarily
   *   here sc->value is the new value for the settee = val, args has the (as yet unevaluated) let and settee-expression.
   *   'settee above can be a pair = generalized set in the 'arg1 environment.
   */
  if (!is_pair(sc->args))                /* (set! (with-let) ...) */
    syntax_error_nr(sc, "with-let needs a let and a symbol: (set! (with-let) ~$)", 55, sc->value);
  if (!is_pair(cdr(sc->args)))           /* (set! (with-let e) ...) */
    error_nr(sc, sc->syntax_error_symbol,
	     set_elist_3(sc, wrap_string(sc, "with-let in (set! (with-let ~S) ~$) has no symbol to set?", 57), car(sc->args), sc->value));

  arg1 = car(sc->args);
  settee = cadr(sc->args);
  if (is_multiple_value(val))            /* (set! (with-let lt) (values 1 2)) */
    error_nr(sc, sc->syntax_error_symbol,
	     set_elist_4(sc, wrap_string(sc, "can't (set! (with-let ~S ~S) (values ~{~S~^ ~})): too many values", 65), arg1, settee, val));
  if (is_symbol(arg1))
    {
      if (is_symbol(settee))
	{
	  s7_pointer let = lookup_checked(sc, arg1);
	  if (!is_let(let))
	    wrong_type_error_nr(sc, sc->let_set_symbol, 1, let, a_let_string);
	  sc->value = let_set_1(sc, let, settee, val);
	  pop_stack(sc);
	  return(true);
	}
      sc->value = lookup_checked(sc, arg1);
      sc->code = set_plist_3(sc, sc->set_symbol, settee, ((is_symbol(val)) || (is_pair(val))) ? set_plist_2(sc, sc->quote_function, val) : val);
      /* (let* ((x (vector 1 2)) (lt (curlet))) (set! (with-let lt (x 0)) 32) x) here: (set! (x 0) 32) */
      return(false); /* goto SET_WITH_LET */
    }
  sc->code = arg1;                              /* 'arg1 above, an expression we need to evaluate */
  sc->args = set_plist_2(sc, settee, val);      /* can't reuse sc->args here via set-car! etc */
  push_stack_direct(sc, OP_SET_WITH_LET_2);
  sc->cur_op = optimize_op(sc->code);
  return(true); /* goto top_no_pop */
}

static bool op_set_with_let_2(s7_scheme *sc)
{
  s7_pointer settee, val;
  /* here sc->value = let, args = '(settee val) where 'settee might be a pair */
  if (!is_let(sc->value))
    wrong_type_error_nr(sc, sc->let_set_symbol, 1, sc->value, a_let_string);
  settee = car(sc->args);
  if ((!is_symbol(settee)) && (!is_pair(settee)))
    error_nr(sc, sc->syntax_error_symbol,
	     set_elist_3(sc, wrap_string(sc, "can't set ~S in ~$", 18), settee, set_ulist_1(sc, global_value(sc->set_symbol), sc->args)));
  val = cadr(sc->args);
  if (is_symbol(settee))   /* settee is a symbol -- everything else is ready so call let-set! */
    {
      sc->value = let_set_1(sc, sc->value, settee, val);
      return(true); /* continue */
    }
  if ((is_symbol(val)) || (is_pair(val)))                  /* (set! (with-let (inlet :v (vector 1 2)) (v 0)) 'a) */
    sc->code = list_3(sc, sc->set_symbol, settee,
		      ((is_symbol(val)) || (is_pair(val))) ? list_2(sc, sc->quote_function, val) : val);
  else sc->code = cons(sc, sc->set_symbol, sc->args);      /* (set! (with-let (curlet) (*s7* 'print-length)) 16), val=16 b=(*s7* 'print-length) */
  return(false); /* fall into SET_WITH_LET */
}

static bool op_set_normal(s7_scheme *sc)
{
  s7_pointer val;
  sc->code = cdr(sc->code);
  val = cadr(sc->code);
  if (is_pair(val))
    {
      push_stack_no_args(sc, OP_SET1, car(sc->code));
      sc->code = val;
      return(true);
    }
  sc->value = (is_symbol(val)) ? lookup_checked(sc, val) : T_Ext(val);
  sc->code = car(sc->code);
  return(false);
}

static Inline void inline_op_increment_by_1(s7_scheme *sc)  /* ([set!] ctr (+ ctr 1)) -- why is this always inlined? saves 22 in concordance */
{
  const s7_pointer slot = T_Slt(s7_t_slot(sc, cadr(sc->code)));
  const s7_pointer val = slot_value(slot);
  if (is_t_integer(val))
    sc->value = make_integer(sc, integer(val) + 1);
  else
    switch (type(val))
      {
      case T_RATIO:
	new_cell(sc, sc->value, T_RATIO);
	set_numerator(sc->value, numerator(val) + denominator(val));
	set_denominator(sc->value, denominator(val));
	break;
      case T_REAL:
	sc->value = make_real(sc, real(val) + 1.0);
	break;
      case T_COMPLEX:
	new_cell(sc, sc->value, T_COMPLEX);
	set_real_part(sc->value, real_part(val) + 1.0);
	set_imag_part(sc->value, imag_part(val));
	break;
      default:
	sc->value = add_p_pp(sc, val, int_one);
	break;
      }
  slot_set_value(slot, sc->value);
}

static void op_decrement_by_1(s7_scheme *sc)  /* ([set!] ctr (- ctr 1)) */
{
  const s7_pointer slot = T_Slt(s7_t_slot(sc, cadr(sc->code)));
  const s7_pointer val = slot_value(slot);
  if (is_t_integer(val))
    sc->value = make_integer(sc, integer(val) - 1); /* increment (set!) returns the new value in sc->value */
  else
    switch (type(val))
      {
      case T_RATIO:
	new_cell(sc, sc->value, T_RATIO);
	set_numerator(sc->value, numerator(val) - denominator(val));
	set_denominator(sc->value, denominator(val));
	break;
      case T_REAL:
	sc->value = make_real(sc, real(val) - 1.0);
	break;
      case T_COMPLEX:
	new_cell(sc, sc->value, T_COMPLEX);
	set_real_part(sc->value, real_part(val) - 1.0);
	set_imag_part(sc->value, imag_part(val));
	break;
      default:
	sc->value = g_subtract_2(sc, set_plist_2(sc, val, int_one));
	break;
      }
  slot_set_value(slot, sc->value);
}


/* ---------------- implicit ref/set ---------------- */
static Inline bool inline_op_implicit_vector_ref_a(s7_scheme *sc) /* called once in eval, Inline because tnum/tmat get ridiculous call overhead (70!) */
{
  s7_pointer ind;
  const s7_pointer vec = lookup_checked(sc, car(sc->code));
  if (!is_any_vector(vec)) {sc->last_function = vec; return(false);}
  ind = fx_call(sc, cdr(sc->code));
  if ((s7_is_integer(ind)) && (vector_rank(vec) == 1))
    {
      s7_int index = s7_integer_clamped_if_gmp(sc, ind);
      if ((index < vector_length(vec)) && (index >= 0))
	{
	  sc->value = (is_float_vector(vec)) ? make_real(sc, float_vector(vec, index)) : vector_getter(vec)(sc, vec, index);
	  return(true);
	}}
  sc->value = s7i_vector_ref_1(sc, vec, set_plist_1(sc, ind));
  return(true);
}

s7_pointer fx_implicit_vector_ref_a(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer ind;
  const s7_pointer vec = lookup_checked(sc, car(arg));
  if (!is_any_vector(vec))
    return(s7_apply_function(sc, vec, list_1(sc, fx_call(sc, cdr(arg)))));
  ind = fx_call(sc, cdr(arg));
  if ((s7_is_integer(ind)) && (vector_rank(vec) == 1))
    {
      s7_int index = s7_integer_clamped_if_gmp(sc, ind);
      if ((index < vector_length(vec)) && (index >= 0))
	return(vector_getter(vec)(sc, vec, index));
    }
  return(s7i_vector_ref_1(sc, vec, set_plist_1(sc, ind)));
}

static bool op_implicit_vector_ref_aa(s7_scheme *sc) /* tnum/tmat, neither uses fx case if available (see tmp) */
{
  s7_pointer ind1, ind2, code;
  const s7_pointer vec = lookup_checked(sc, car(sc->code));
  if (!is_any_vector(vec)) {sc->last_function = vec; return(false);}
  code = cdr(sc->code);
  ind1 = fx_call(sc, code);
  gc_protect_via_stack(sc, ind1);
  ind2 = fx_call(sc, cdr(code));
  set_gc_protected2(sc, ind2);
  if ((s7_is_integer(ind1)) && (s7_is_integer(ind2)) && (vector_rank(vec) == 2))
    {
      s7_int i1 = s7_integer_clamped_if_gmp(sc, ind1);
      s7_int i2 = s7_integer_clamped_if_gmp(sc, ind2);
      if ((i1 >= 0) && (i2 >= 0) &&
	  (i1 < vector_dimension(vec, 0)) && (i2 < vector_dimension(vec, 1)))
	{
	  s7_int index = (i1 * vector_offset(vec, 0)) + i2;
	  sc->value = (is_float_vector(vec)) ? make_real(sc, float_vector(vec, index)) : vector_getter(vec)(sc, vec, index); /* check for normal vector saves in some cases, costs in others */
	  unstack_gc_protect(sc);
	  return(true);
	}}
  sc->value = s7i_vector_ref_1(sc, vec, set_plist_2(sc, ind1, ind2));
  unstack_gc_protect(sc);
  return(true);
}

static goto_t call_set_implicit(s7_scheme *sc, s7_pointer obj, s7_pointer inds, s7_pointer val, s7_pointer form);

static void setup_eval_args_pair(s7_scheme *sc, s7_pointer obj, s7_pointer inds, s7_pointer val)
{
  push_stack(sc, OP_SET2, cdr(inds), val);
  sc->code = list_2(sc, obj, car(inds));
  set_optimize_op(sc->code, OP_PAIR_ANY);        /* usually an error: (#\a) etc, might be (#(0) 0) */
  sc->value = obj;
  sc->code = cdr(sc->code);
  push_op_stack(sc, sc->value);
  if (sc->op_stack_now >= sc->op_stack_end)
    resize_op_stack(sc);
  sc->args = sc->nil;
}

static goto_t set_implicit_vector(s7_scheme *sc, s7_pointer vect, s7_pointer inds, s7_pointer val, s7_pointer form)
{
  /* vect is the vector, sc->code is expr without the set!, form is the full expr, args have not been evaluated! */
  s7_pointer index;
  s7_int argnum;

  if (!is_pair(inds))
    wrong_number_of_arguments_error_nr(sc, "no index for implicit vector-set!: ~S", 37, form);
  if (is_immutable_vector(vect))
    immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->vector_set_symbol, vect));

  argnum = proper_list_length(inds);
  if ((argnum > 1) &&
      (is_t_vector(vect)) &&
      (argnum != vector_rank(vect)))
    {
      /* this block needs to be first to handle (eg):
       *   (let ((v (vector (inlet 'a 0)))) (set! (v 0 'a) 32) v): #((inlet 'a 32))
       *   sc->code here: ((v 0 'a) 32)
       */
      if (vector_rank(vect) == 1)
	{
	  s7_pointer ind = car(inds);
	  if (is_symbol(ind)) ind = lookup_checked(sc, ind);
	  if (is_t_integer(ind))
	    {
	      s7_pointer obj;
	      const s7_int index1 = integer(ind);
	      if ((index1 < 0) || (index1 >= vector_length(vect)))
		out_of_range_error_nr(sc, sc->vector_ref_symbol, int_two, car(inds), (index1 < 0) ? it_is_negative_string : it_is_too_large_string);
	      obj = vector_element(vect, index1);
	      if (!is_applicable(obj))
		error_nr(sc, sc->no_setter_symbol,
			 set_elist_5(sc, wrap_string(sc, "in ~S, (~S ~S) is ~S which can't take arguments", 47), form, vect, car(inds), obj));
	      return(call_set_implicit(sc, obj, cdr(inds), val, form));
	    }}
	  /* PERHAPS: do the loop here to collect the evaluated args, then call apply_vector */
      setup_eval_args_pair(sc, vect, inds, val);
      return(goto_eval_args_pair);
    }
  if ((argnum > 1) || (vector_rank(vect) > 1))
    {
      if ((argnum == vector_rank(vect)) &&
	  (!is_pair(car(val))))
	{
	  s7_pointer p;
	  for (p = inds; is_pair(p); p = cdr(p))
	    if (is_pair(car(p))) break;
	  if (is_null(p))
	    {
	      s7_pointer pa;
	      const s7_pointer args = safe_list_if_possible(sc, argnum + 2);
	      if (in_heap(args)) gc_protect_via_stack(sc, args);
	      set_car(args, vect);
	      for (p = inds, pa = cdr(args); is_pair(p); p = cdr(p), pa = cdr(pa))
		{
		  index = car(p);
		  if (is_symbol(index))
		    index = lookup_checked(sc, index);
		  if (!s7_is_integer(index))
		    {
		      if (in_heap(args)) unstack_gc_protect(sc);
		      error_nr(sc, sc->type_error_symbol, set_elist_2(sc, wrap_string(sc, "vector-set!: index must be an integer: ~S", 41), form));
		    }
		  set_car(pa, index);
		}
	      set_car(pa, car(val));
	      if (is_symbol(car(pa)))
		set_car(pa, lookup_checked(sc, car(pa)));
	      sc->value = g_vector_set(sc, args);
	      if (in_heap(args)) unstack_gc_protect(sc);
	      else clear_safe_list_in_use(sc, args);
	      return(goto_start);
	    }}
      push_op_stack(sc, sc->vector_set_function); /* vector_setter(vect) has wrong args */
      sc->code = (is_null(cdr(inds))) ? val : ((is_null(cddr(inds))) ? cons(sc, cadr(inds), val) : pair_append(sc, cdr(inds), T_Lst(val))); /* i.e. rest(args) + val */
      push_stack(sc, OP_EVAL_ARGS4, list_1(sc, vect), sc->code);
      sc->code = car(inds);
      sc->cur_op = optimize_op(sc->code);
      return(goto_top_no_pop);
    }
  /* one index, rank == 1 */
  index = car(inds);
  if (!is_pair(index))
    {
      s7_int ind;
      s7_pointer value;
      if (is_symbol(index))
	index = lookup_checked(sc, index);
      if (!s7_is_integer(index))
	error_nr(sc, sc->type_error_symbol, set_elist_2(sc, wrap_string(sc, "vector-set!: index must be an integer: ~S", 41), sc->code));
      ind = s7_integer_clamped_if_gmp(sc, index);
      if ((ind < 0) || (ind >= vector_length(vect)))
	out_of_range_error_nr(sc, sc->vector_set_symbol, int_two, index, (ind < 0) ? it_is_negative_string : it_is_too_large_string);
      value = car(val);
      if (!is_pair(value))
	{
	  if (is_symbol(value))
	    value = lookup_checked(sc, value);
	  if (is_typed_t_vector(vect))
	    typed_vector_setter(sc, vect, ind, value);
	  else vector_setter(vect)(sc, vect, ind, value);
	  sc->value = T_Ext(value);
	  return(goto_start);
	}
      push_op_stack(sc, sc->vector_set_function);
      sc->args = list_2(sc, index, vect);
      sc->code = val;
      return(goto_eval_args);
    }
  /* here the index calc might be trivial -- (+ i 1) or (- j 1) but this branch hardly ever happens */
  push_stack(sc, OP_EVAL_ARGS4, list_1(sc, vect), val);
  push_op_stack(sc, sc->vector_set_function);
  sc->code = car(inds);
  sc->cur_op = optimize_op(sc->code);
  return(goto_top_no_pop);
}

static goto_t set_implicit_c_object(s7_scheme *sc, s7_pointer c_obj, s7_pointer inds, s7_pointer val, s7_pointer form)
{
  s7_pointer index;
  /* c_obj's set! method needs to provide error checks */

  if ((!is_pair(inds)) || (!is_null(cdr(inds))))
    {
      push_op_stack(sc, sc->c_object_set_function);
      if (is_null(inds))
	{
	  push_stack_no_code(sc, OP_EVAL_ARGS1, list_1(sc, c_obj));
	  sc->code = car(val);
	}
      else
	{
	  sc->code = (is_null(cdr(inds))) ? cons(sc, car(inds), val) : pair_append(sc, cdr(inds), T_Lst(val));
	  push_stack(sc, OP_EVAL_ARGS4, list_1(sc, c_obj), sc->code);
	  sc->code = car(inds);
	}
      sc->cur_op = optimize_op(sc->code);
      return(goto_top_no_pop);
    }
  index = car(inds);
  if (!is_pair(index))
    {
      s7_pointer value = car(val);
      if (is_symbol(index))
	index = lookup_checked(sc, index);
      if (!is_pair(value))
	{
	  if (is_symbol(value))
	    value = lookup_checked(sc, value);
	  sc->value = (*(c_object_set(sc, c_obj)))(sc, with_list_t3(sc, c_obj, index, value));
	  return(goto_start);
	}
      push_op_stack(sc, sc->c_object_set_function);
      sc->args = list_2(sc, index, c_obj);
      sc->code = val;
      return(goto_eval_args);
    }
  push_stack(sc, OP_EVAL_ARGS4, list_1(sc, c_obj), val);
  push_op_stack(sc, sc->c_object_set_function);
  sc->code = car(inds);
  sc->cur_op = optimize_op(sc->code);
  return(goto_top_no_pop);
}

static bool op_implicit_string_ref_a(s7_scheme *sc)
{
  s7_int index;
  const s7_pointer str = lookup_checked(sc, car(sc->code));
  const s7_pointer val = fx_call(sc, cdr(sc->code));
  if (!is_string(str))
    {
      sc->last_function = str;
      return(false);
    }
  if (!s7_is_integer(val))
    {
      sc->value = string_ref_1(sc, str, set_plist_1(sc, val));
      return(true);
    }
  index = s7_integer_clamped_if_gmp(sc, val);
  if ((index < string_length(str)) && (index >= 0))
    {
      sc->value = chars[((uint8_t *)string_value(str))[index]];
      return(true);
    }
  sc->value = string_ref_1(sc, str, val);
  return(true);
}

static goto_t set_implicit_string(s7_scheme *sc, s7_pointer str, s7_pointer inds, s7_pointer val, s7_pointer form)
{
  /* here only one index makes sense and it is required, so (set! ("str") #\a), (set! ("str" . 1) #\a) and (set! ("str" 1 2) #\a) are all errors (but see below!) */
  s7_pointer index;

  if (!is_pair(inds))
    wrong_number_of_arguments_error_nr(sc, "no index for string set!: ~S", 28, form);
  if (!is_null(cdr(inds)))
    wrong_number_of_arguments_error_nr(sc, "too many indices for string set!: ~S", 36, form);

  index = car(inds);
  if (!is_pair(index))
    {
      s7_int ind;
      if (is_symbol(index))
	index = lookup_checked(sc, index);
      if (!s7_is_integer(index))
	error_nr(sc, sc->wrong_type_arg_symbol, set_elist_2(sc, wrap_string(sc, "index must be an integer: ~S", 28), form));
      ind = s7_integer_clamped_if_gmp(sc, index);
      if ((ind < 0) || (ind >= string_length(str)))
	out_of_range_error_nr(sc, sc->string_set_symbol, int_two, index, (ind < 0) ? it_is_negative_string : it_is_too_large_string);
      if (is_immutable_string(str))
	immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->string_set_symbol, str));

      val = car(val);
      if (!is_pair(val))
	{
	  if (is_symbol(val))
	    val = lookup_checked(sc, val);
	  if (is_character(val))
	    {
	      string_value(str)[ind] = character(val);
	      sc->value = val;
	      return(goto_start);
	    }
	  error_nr(sc, sc->wrong_type_arg_symbol, set_elist_2(sc, wrap_string(sc, "value must be a character: ~S", 29), form));
	}
      /* maybe op_implicit_string_set_a as in vector someday, but this code isn't (currently) called much */
      push_op_stack(sc, sc->string_set_function);
      sc->args = list_2(sc, index, str);
      sc->code = cdr(sc->code);
      return(goto_eval_args);
    }
  push_stack(sc, OP_EVAL_ARGS4, list_1(sc, str), val); /* args4 not 1 because we know cdr(sc->code) is a pair */
  push_op_stack(sc, sc->string_set_function);
  sc->code = car(inds);
  sc->cur_op = optimize_op(sc->code);
  return(goto_top_no_pop);
}

static goto_t set_implicit_pair(s7_scheme *sc, s7_pointer lst, s7_pointer inds, s7_pointer val, s7_pointer form)
{
  s7_pointer index, index_val = NULL;
  const s7_pointer value = car(val);

  if (!is_pair(inds)) /* (!is_pair(val)) and (!is_null(cdr(val))) are apparently caught somewhere else */
    wrong_number_of_arguments_error_nr(sc, "no index for list-set!: ~S", 26, form);

  index = car(inds);
  if (!is_pair(index))
    index_val = (is_normal_symbol(index)) ? lookup_checked(sc, index) : index;

  if (!is_null(cdr(inds)))
    {
      /* split (set! (a b c...) v) into (set! ((a b) c ...) v), eval (a b), return (let ((L (list (list 1 2)))) (set! (L 0 0) 3) L) */
      if (index_val)
	{
	  s7_pointer obj = list_ref_1(sc, lst, index_val);
	  if (!is_applicable(obj))
	    error_nr(sc, sc->no_setter_symbol,
		     set_elist_5(sc, wrap_string(sc, "in ~S, (~S ~$) is ~S which can't take arguments", 47), form, lst, index_val, obj));
	  return(call_set_implicit(sc, obj, cdr(inds), val, form));
	}
      setup_eval_args_pair(sc, lst, inds, val);            /* (let ((L (list (list 1 2 3)))) (set! (L (- (length L) 1) 2) 0) L) */
      return(goto_eval_args_pair);
    }
  if (index_val)
    {
      if (!is_pair(value))
	{
	  set_car(sc->t2_1, index_val);
	  set_car(sc->t2_2, (is_symbol(value)) ? lookup_checked(sc, value) : value);
	  sc->value = g_list_set_1(sc, lst, sc->t2_1, 2);
	  return(goto_start);
	}
      push_op_stack(sc, sc->list_set_function); /* because cdr(inds) is nil, we're definitely calling list_set */
      sc->args = list_2(sc, index_val, lst);                     /* plist unsafe here */
      sc->code = val;
      return(goto_eval_args);
    }
  push_stack(sc, OP_EVAL_ARGS4, list_1(sc, lst), val); /* plist unsafe here */
  push_op_stack(sc, sc->list_set_function);
  sc->code = car(inds);
  sc->cur_op = optimize_op(sc->code);
  return(goto_top_no_pop);
}

static goto_t set_implicit_hash_table(s7_scheme *sc, s7_pointer table, s7_pointer inds, s7_pointer val, s7_pointer form)
{
  s7_pointer key, keyval = NULL;

  if (!is_pair(inds)) /* (!is_pair(val)) and (!is_null(cdr(val))) are apparently caught elsewhere */
    wrong_number_of_arguments_error_nr(sc, "no key for hash-table-set!: ~S", 30, form);
  if (is_immutable_hash_table(table))
    immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->hash_table_set_symbol, table));

  key = car(inds);
  if (is_pair(key))
    {
      if (is_quote(sc, car(key)))
	keyval = cadr(key);
    }
  else keyval = (is_normal_symbol(key)) ? lookup_checked(sc, key) : key;
  if (!is_null(cdr(inds)))
    {
      if (keyval)
	{
	  const s7_pointer obj = s7_hash_table_ref(sc, table, keyval);
	  if (obj == missing_key_value(sc)) /* (let ((h (hash-table 'b 1))) (set! (h 'a 'asdf) 32)) */
	    error_nr(sc, sc->syntax_error_symbol,
		     set_elist_4(sc, wrap_string(sc, "in ~S, ~$ does not exist in ~S", 30), form, keyval, table));
	  else
	    if (!is_applicable(obj))                   /* (let ((h (hash-table 'b 1))) (set! (h 'b 'asdf) 32)) */
	      error_nr(sc, sc->no_setter_symbol,
		       set_elist_5(sc, wrap_string(sc, "in ~S, (~S ~$) is ~S which can't take arguments", 47), form, table, keyval, obj));
	  /* (let ((v (hash-table 'a (hash-table 'b 1)))) (set! (v 'a 'b 'b) 32) v) ->
	   *    error: in (set! (v 'a 'b 'b) 32), ((hash-table 'b 1) 'b) is 1 which can't take arguments
	   * (let ((v (hash-table 'a (list 1 2)))) (set! (v 'a 1) 5)) -> code: (set! ((1 2) 1) 5) -> 5 (v: (hash-table 'a (1 5)))
	   */
	  return(call_set_implicit(sc, obj, cdr(inds), val, form));
	}
      setup_eval_args_pair(sc, table, inds, val);  /* key = car(inds) */
      return(goto_eval_args_pair);
    }
  if (keyval)
    {
      const s7_pointer value = car(val);
      if (is_pair(value))
	{
	  if (is_quote(sc, car(value)))
	    {
	      sc->value = s7_hash_table_set(sc, table, keyval, cadr(value));
	      return(goto_start);
	    }}
      else
	{
	  sc->value = s7_hash_table_set(sc, table, keyval, (is_normal_symbol(value)) ? lookup_checked(sc, value) : value);
	  return(goto_start);
	}
      push_op_stack(sc, sc->hash_table_set_function); /* because cdr(inds) is nil, we're definitely calling hash_table_set */
      sc->args = list_2(sc, keyval, table);                        /* plist unsafe here */
      sc->code = val;
      return(goto_eval_args);
    }
  push_stack(sc, OP_EVAL_ARGS4, list_1(sc, table), val); /* plist unsafe here */
  push_op_stack(sc, sc->hash_table_set_function);
  sc->code = car(inds);
  sc->cur_op = optimize_op(sc->code);
  return(goto_top_no_pop);
}

static goto_t set_implicit_let(s7_scheme *sc, s7_pointer let, s7_pointer inds, s7_pointer val, s7_pointer form)
{
  s7_pointer sym, symval = NULL;

  if (!is_pair(inds)) /* as above, bad val caught elsewhere */
    wrong_number_of_arguments_error_nr(sc, "no symbol (variable name) for let-set!: ~S", 42, form);

  sym = car(inds);
  if (is_pair(sym))
    {
      if (is_quote(sc, car(sym)))
	symval = cadr(sym);
    }
  else symval = (is_normal_symbol(sym)) ? lookup_checked(sc, sym) : sym;
  if (!is_null(cdr(inds)))
    {
      if (symval)
	{
	  const s7_pointer obj = let_ref(sc, let, symval);
	  if (!is_applicable(obj))              /* (let ((h (hash-table 'b 1))) (set! (h 'b 'asdf) 32)) */
	    error_nr(sc, sc->no_setter_symbol,
		     set_elist_5(sc, wrap_string(sc, "in ~S, (~S ~$) is ~S which can't take arguments", 47), form, let, symval, obj));
	  return(call_set_implicit(sc, obj, cdr(inds), val, form));
	}
      setup_eval_args_pair(sc, let, inds, val);
      return(goto_eval_args_pair);
      /* this is unnecessary: continue at eval_last_arg+ goto apply -> apply_let -> pop_stack + goto top_no_pop */
    }
  if (symval)
    {
      s7_pointer value = car(val);
      if (!is_pair(value))
	{
	  if (is_symbol(value))
	    value = lookup_checked(sc, value);
	  sc->value = let_set_2(sc, let, symval, value);
	  return(goto_start);
	}
      push_op_stack(sc, sc->let_set_function);
      sc->args = list_2(sc, symval, let);
      sc->code = val;
      return(goto_eval_args);
    }
  push_stack(sc, OP_EVAL_ARGS4, list_1(sc, let), val);
  push_op_stack(sc, sc->let_set_function);
  sc->code = car(inds);
  sc->cur_op = optimize_op(sc->code);
  return(goto_top_no_pop);
}

static goto_t set_implicit_c_function(s7_scheme *sc, s7_pointer fnc)  /* (let ((lst (list 1 2))) (set! (list-ref lst 0) 2) lst) */
{
  if (!is_t_procedure(c_function_setter(fnc)))
    {
      if (!is_any_macro(c_function_setter(fnc)))
	no_setter_error_nr(sc, fnc);
      sc->args = (is_null(cdar(sc->code))) ? cdr(sc->code) :
                  ((is_null(cddar(sc->code))) ? cons(sc, cadar(sc->code), cdr(sc->code)) : pair_append(sc, cdar(sc->code), cdr(sc->code)));
      sc->code = c_function_setter(fnc);
      /* here multiple-values can't happen because we don't eval the new-value argument */
      return(goto_apply);
    }
  /* here the setter can be anything, so we need to check the needs_copied_args bit. (set! ((dilambda / (let ((x 3)) (lambda (y) (+ x y))))) 3)! */
  if (is_null(cdar(sc->code)))
    {
      push_stack(sc, OP_EVAL_SET1_NO_MV, sc->nil, c_function_setter(fnc));
      sc->code = cadr(sc->code); /* new value */
    }
  else
    {
      if (is_null(cddar(sc->code)))                          /* (set! (fnc ind) val) */
	push_stack(sc, OP_EVAL_SET2, cadr(sc->code), c_function_setter(fnc));
      else
	{
	  push_op_stack(sc, c_function_setter(fnc));
	  sc->value = pair_append(sc, cddar(sc->code), cdr(sc->code));
	  push_stack(sc, OP_EVAL_SET3, sc->nil, sc->value); /* args=evalled, code=unevalled */
	}
      sc->code = cadar(sc->code);
    }
  sc->cur_op = optimize_op(sc->code);
  return(goto_top_no_pop);
}

static goto_t set_implicit_closure(s7_scheme *sc, s7_pointer fnc)
{
  s7_pointer setter = closure_setter_or_map_list(fnc); /* (set! (fnc ind...) val), sc->code = ((fnc ind...) val) */
  if ((setter == sc->F) && (!closure_no_setter(fnc)))        /* maybe closure_setter hasn't been set yet: see fset3 in s7test.scm */
    setter = setter_p_pp(sc, fnc, sc->curlet);
  if (!is_t_procedure(setter))
    {
      if (!is_any_macro(setter))
	no_setter_error_nr(sc, fnc);
      sc->args = (is_null(cdar(sc->code))) ? cdr(sc->code) :
                  ((is_null(cddar(sc->code))) ? cons(sc, cadar(sc->code), cdr(sc->code)) : pair_append(sc, cdar(sc->code), cdr(sc->code)));
      sc->code = setter;
      return(goto_apply);
    }
  if (is_null(cdar(sc->code)))                             /* (set! (fnc) val) */
    {
      push_stack(sc, OP_EVAL_SET1_NO_MV, sc->nil, setter); /* args=(), code=setter */
      sc->code = cadr(sc->code);                           /* the value */
    }
  else
    {
      if (is_null(cddar(sc->code)))                        /* (set! (fnc ind) val) */
	push_stack(sc, OP_EVAL_SET2, cadr(sc->code), setter);
      else                                                 /* (set! (fnc inds ...) val) */
	{
	  push_op_stack(sc, setter);
	  sc->value = pair_append(sc, cddar(sc->code), cdr(sc->code));
	  push_stack(sc, OP_EVAL_SET3, sc->nil, sc->value); /* args=evalled, code=unevalled */
	}
      sc->code = cadar(sc->code); /* "ind" above */
    }
  sc->cur_op = optimize_op(sc->code);
  return(goto_top_no_pop);
}

static goto_t set_implicit_iterator(s7_scheme *sc, s7_pointer iter)
{
  s7_pointer setter = iterator_sequence(iter);

  if ((is_any_closure(setter)) || (is_any_macro(setter)))
    setter = closure_setter(iterator_sequence(iter));
  else no_setter_error_nr(sc, iter);

  if (!is_null(cdar(sc->code))) /* (set! (iter ...) val) but iter is a thunk */
    error_nr(sc, sc->wrong_number_of_args_symbol,
	     set_elist_3(sc, wrap_string(sc, "~S (an iterator): too many arguments: ~S", 40), iter, sc->code));

  if (is_procedure(setter))
    {
      push_op_stack(sc, setter);
      push_stack_no_code(sc, OP_EVAL_ARGS1, sc->nil);
      sc->code = cadr(sc->code);    /* the (as yet unevaluated) value, incoming code was ((obj) val) */
      sc->cur_op = optimize_op(sc->code);
      return(goto_top_no_pop);
    }
  sc->args = cdr(sc->code);
  sc->code = setter;
  return(goto_apply);
}

static goto_t set_implicit_syntax(s7_scheme *sc, s7_pointer wlet)
{
  if (wlet != global_value(sc->with_let_symbol))
    no_setter_error_nr(sc, wlet);

  /* (set! (with-let a b) x), wlet = with-let, sc->code = ((with-let a b) x)
   *   a and x are in the current let, b is in a, we need to evaluate a and x, then
   *   call (with-let a-value (set! b x-value))
   */
  sc->args = cdar(sc->code);
  sc->code = cadr(sc->code);
  push_stack_direct(sc, OP_SET_WITH_LET_1);
  sc->cur_op = optimize_op(sc->code);
  return(goto_top_no_pop);
}

static goto_t call_set_implicit(s7_scheme *sc, s7_pointer obj, s7_pointer inds, s7_pointer val, s7_pointer form)
{
  /* these depend on sc->code making sense given obj as the sequence being set (and 99% of these cases are handled elsewhere -- this is the eval fallback code) */
  switch (type(obj))
    {
    case T_STRING:     return(set_implicit_string(sc, obj, inds, val, form));
    case T_PAIR:       return(set_implicit_pair(sc, obj, inds, val, form));
    case T_HASH_TABLE: return(set_implicit_hash_table(sc, obj, inds, val, form));
    case T_LET:        return(set_implicit_let(sc, obj, inds, val, form));
    case T_C_OBJECT:   return(set_implicit_c_object(sc, obj, inds, val, form));
    case T_ITERATOR:   return(set_implicit_iterator(sc, obj));    /* not sure this makes sense */
    case T_SYNTAX:     return(set_implicit_syntax(sc, obj));

    case T_INT_VECTOR: case T_FLOAT_VECTOR: case T_VECTOR: case T_BYTE_VECTOR: case T_COMPLEX_VECTOR:
      return(set_implicit_vector(sc, obj, inds, val, form));

    case T_C_MACRO: case T_C_FUNCTION_STAR:
    case T_C_RST_NO_REQ_FUNCTION: case T_C_FUNCTION:
      return(set_implicit_c_function(sc, obj)); /* (set! (setter...) ...) also comes here */

    case T_MACRO: case T_MACRO_STAR: case T_BACRO: case T_BACRO_STAR:
    case T_CLOSURE: case T_CLOSURE_STAR:
      return(set_implicit_closure(sc, obj));

    default:                    /* (set! (1 2) 3) */
      if (is_applicable(obj))
	no_setter_error_nr(sc, obj); /* this is reachable if obj is a goto or continuation: (set! (go 1) 2) in s7test.scm */
      error_nr(sc, sc->no_setter_symbol,
	       set_elist_3(sc, wrap_string(sc, "in ~S, ~S has no setter", 23),
			   cons_unchecked(sc, sc->set_symbol,       /* copy_tree(sc, form) also works but copies too much: we want to copy the ulists */
					  cons(sc, copy_proper_list(sc, cadr(form)), cddr(form))),
			   obj));
    }
  return(goto_top_no_pop);
}

static goto_t set_implicit(s7_scheme *sc) /* sc->code incoming is (set! (...) ...) */
{
  s7_pointer caar_code, obj;
  const s7_pointer form = sc->code;
  sc->code = cdr(sc->code);
  caar_code = caar(sc->code);
  if (is_symbol(caar_code))
    {
      obj = s7_slot(sc, caar_code);
      obj = (is_slot(obj)) ? slot_value(obj) : unbound_variable(sc, caar_code);
    }
  else
    if (!is_pair(caar_code))
      obj = caar_code;
    else
      {
	push_stack(sc, OP_SET2, cdar(sc->code), T_Pair(cdr(sc->code)));
	sc->code = caar_code;
	sc->cur_op = optimize_op(sc->code);
	return(goto_top_no_pop);
      }
  /* code here is the setter and the value without the "set!": ((window-width) 800), (set! (hi 0) (* 2 3)) -> ((hi 0) (* 2 3)) */
  /* for gmp case, indices need to be decoded via s7_integer, not just integer */
  return(call_set_implicit(sc, obj, cdar(sc->code), cdr(sc->code), form));
}

static no_return void set_with_let_error_nr(s7_scheme *sc)
{
  s7_pointer target = cadr(sc->code), value = caddr(sc->code);
  error_nr(sc, sc->no_setter_symbol,
	   set_elist_3(sc, wrap_string(sc, "can't set ~A in ~S", 18), target,
		       list_3(sc, sc->set_symbol,
			      (is_pair(target)) ? copy_proper_list(sc, target) : target,
			      (is_pair(value)) ? copy_proper_list(sc, value) : value)));
}

static goto_t op_set2(s7_scheme *sc)
{
  if (is_pair(sc->value))
    {
      /* (let ((L '((1 2 3)))) (set! ((L 0) 1) 32) L), (let ((L '(((1 2 3))))) (set! ((L 0) 0 1) 32) L)
       * any deeper nesting was handled already by the first eval
       *   set! looks at its first argument, if it's a symbol, it sets the associated value,
       *   if it's a list, it looks at the car of that list to decide which setter to call,
       *   if it's a list of lists, it passes the embedded lists to eval, then looks at the
       *   car of the result.  This means that we can do crazy things like:
       *   (let ((x '(1)) (y '(2))) (set! ((if #t x y) 0) 32) x)
       * the other args need to be evaluated (but not the list as if it were code):
       *   (let ((L '((1 2 3))) (index 1)) (set! ((L 0) index) 32) L)
       */
      if (!s7_is_proper_list(sc, sc->args))        /* (set! ('(1 2) 1 . 2) 1) */
	syntax_error_nr(sc, "set! target arguments are an improper list: ~A", 46, sc->args);
      if (is_multiple_value(sc->value))            /* (set! ((values fnc 0)) 32) etc */
	{
	  if (is_null(sc->args))
	    { /* can't assume we're in list-set! here -- first value is target */
	      sc->code = list_3(sc, sc->set_symbol, multiple_value(sc->value), car(sc->code));
	      return(goto_eval);
	    }
	  else   /* this has to be at least 2 args, sc->args and sc->code make 2 more, so... */
	    syntax_error_nr(sc, "set!: too many arguments: ~S", 28,
			    set_ulist_1(sc, sc->set_symbol, pair_append(sc, multiple_value(sc->value), pair_append(sc, sc->args, T_Lst(sc->code)))));
	}
      if (is_null(sc->args))
	syntax_error_nr(sc, "list set!: not enough arguments: ~S", 35, sc->code);
      push_op_stack(sc, sc->list_set_function);
      if (!is_null(cdr(sc->args))) sc->code = pair_append(sc, cdr(sc->args), T_Lst(sc->code));
      push_stack(sc, OP_EVAL_ARGS4, list_1(sc, sc->value), T_Pair(sc->code));
      sc->code = car(sc->args);
      return(goto_eval);
    }
  if ((is_any_vector(sc->value)) &&
      (vector_rank(sc->value) == proper_list_length(sc->args))) /* sc->code == new value? */
    {
      /* (let ((L #(#(1 2 3) #(4 5 6)))) (set! ((L 1) 0) 32) L)
       * bad case when args is nil: (let ((L #(#(1 2 3) #(4 5 6)))) (set! ((L 1)) 32) L)
       */
      if (sc->args == sc->nil)
	syntax_error_nr(sc, "vector set!: not enough arguments: ~S", 37, sc->code);
      push_op_stack(sc, sc->vector_set_function);
      if (!is_null(cdr(sc->args))) sc->code = pair_append(sc, cdr(sc->args), T_Lst(sc->code));
      push_stack(sc, OP_EVAL_ARGS4, list_1(sc, sc->value), T_Pair(sc->code));
      sc->code = car(sc->args);
      return(goto_eval);
    }
  sc->code = cons_unchecked(sc, sc->set_symbol, cons(sc, set_ulist_1(sc, sc->value, sc->args), sc->code)); /* (let ((x 32)) (set! ((curlet) 'x) 3) x) */
  return(set_implicit(sc));
}


/* -------------------------------- do -------------------------------- */
static bool safe_stepper_expr(s7_scheme *sc, s7_pointer expr, const s7_pointer var)
{
  /* for now, just look for stepper as last element of any list
   *    any embedded set is handled by do_is_safe, so we don't need to descend into the depths
   */
  s7_pointer p;
  if (cadr(expr) == var) return(false);
  for (p = cdr(expr); is_pair(cdr(p)); p = cdr(p));
  if (is_pair(p))
    {
      if ((is_optimized(p)) &&
	  (op_has_hop(p)) &&
	  (is_safe_c_op(optimize_op(p))))
	return(true);
      if ((car(p) == var) && ((car(expr) != sc->set_symbol) || (!is_symbol(cadr(expr))))) return(false);
    }
  else
    if (p == var) return(false);
  return(true);
}



#if DO_PRINT
#define all_ints_here(Sc, Settee, Expr, Step_vars) all_ints_here_1(Sc, Settee, Expr, Step_vars, __func__, __LINE__)
#define do_return_false(body) do {if (DO_PRINT) fprintf(stderr, "  %s[%d] from %s[%d]: %s\n", __func__, __LINE__, funcly, linely, display(body)); return(false);} while (0)
static bool all_ints_here_1(s7_scheme *sc, s7_pointer settee, s7_pointer expr, s7_pointer step_vars, const char *funcly, int linely) /* see also all_integers above */
#else
#define do_return_false(body) return(false)
static bool all_ints_here(s7_scheme *sc, s7_pointer settee, s7_pointer expr, s7_pointer step_vars) /* see also all_integers above */
#endif
{
  /* since any type change causes false return, we can accept inits across step-vars */
  s7_pointer func, sig;
  if (is_number(expr))
    return(is_t_integer(expr));
  if (is_symbol(expr))
    {
      if (expr == settee) return(true);
      for (s7_pointer step = step_vars; is_pair(step); step = cdr(step))
	if (caar(step) == expr)
	  {
	    if (!all_ints_here(sc, caar(step), cadar(step), step_vars))
	      do_return_false(expr);
	    if (is_pair(cddar(step)))
	      return(all_ints_here(sc, caar(step), caddar(step), step_vars));
	    return(true);
	  }
      {
	s7_pointer val = lookup_unexamined(sc, expr);
	return((val) && (is_t_integer(val)));
      }}
  if (!is_pair(expr)) return(false);
  if (!is_symbol(car(expr)))
    do_return_false(expr);
  func = lookup_unexamined(sc, car(expr));
  if (!func) do_return_false(expr);
  if ((is_int_vector(func)) || (is_byte_vector(func))) return(true);

  if (is_either_macro(func))
    {
      if (tree_memq_1(sc, car(step_vars), expr))
	do_return_false(expr);
      if (tree_including_quote_memq(sc, car(step_vars), closure_body(func)))
	do_return_false(expr);
      return(true);
    }
  if (!is_any_c_function(func))
    do_return_false(expr);

  if ((car(expr) == sc->vector_ref_symbol) && (is_pair(cdr(expr))) && (is_symbol(cadr(expr))))
    {
      s7_pointer vec = lookup_unexamined(sc, cadr(expr));
      if ((vec) && ((is_int_vector(vec)) || (is_byte_vector(vec)))) return(true);
    }
  sig = c_function_signature(func);
#if 0
  if ((is_pair(sig)) &&
      ((car(sig) == sc->is_integer_symbol) || (car(sig) == sc->is_byte_symbol)))
#else
    /* tvect tshoot tbig */
  if ((is_pair(sig)) &&
      ((car(sig) == sc->is_integer_symbol) || (car(sig) == sc->is_byte_symbol) ||
       ((is_pair(car(sig))) &&
	((direct_memq(sc->is_integer_symbol, car(sig))) || (direct_memq(sc->is_byte_symbol, car(sig)))))))
    /* maybe make int|byte_vector_ref|set explicit, or check indices=rank?
     *   or just use (func == sc->int_vector_ref) etc
     */
#endif
    return(true);
  if (!is_all_integer(car(expr)))
    do_return_false(expr);
  for (s7_pointer p = cdr(expr); is_pair(p); p = cdr(p))
    if (!all_ints_here(sc, settee, car(p), step_vars))
      do_return_false(expr);
  return(true);
}

#if DO_PRINT
#define do_is_safe(Sc, Body, Stepper, Var_list, Step_vars, Has_set) do_is_safe_1(Sc, Body, Stepper, Var_list, Step_vars, Has_set, __func__, __LINE__)
static bool do_is_safe_1(s7_scheme *sc, s7_pointer body, s7_pointer stepper, s7_pointer var_list, s7_pointer step_vars, bool *has_set, const char *funcly, int linely)
#else
bool do_is_safe(s7_scheme *sc, s7_pointer body, s7_pointer stepper, s7_pointer var_list, s7_pointer step_vars, bool *has_set)
#endif
{
  /* here any (unsafe?) closure or jumping-op (call/cc) or shadowed variable is trouble
   *   we can free var_list if return(false) not after (!do_is_safe...), but it seems to make no difference, or be slightly slower
   */
  const s7_pointer code = sc->code; /* only used once, but I worry about sc->code changing */
  for (s7_pointer exprs = body; is_pair(exprs); exprs = cdr(exprs))
    {
      const s7_pointer expr = car(exprs);
      if (is_pair(expr))
	{
	  const s7_pointer head = car(expr);
	  /* this used to be if (is_pair(head)) continue; */
	  if ((!is_symbol(head)) && (!is_safe_c_function(head)) && (head != sc->quote_function) && (!is_pair(head)))
	    do_return_false(expr);
	  /* car(expr) ("head") is not a symbol: ((mus-data loc) chan) for example, but that's actually safe since it's
	   * just in effect vector-ref, there are several examples in dlocsig: ((group-speakers group) i) etc
	   */
	  if (is_symbol_and_syntactic(head))
	    {
	      const opcode_t op = syntax_opcode(global_value(head));
	      switch (op)
		{
		case OP_MACROEXPAND:
		  do_return_false(expr);

		case OP_QUOTE:
		  if ((!is_pair(cdr(expr))) || (!is_null(cddr(expr))))  /* (quote . 1) or (quote 1 2) etc */
		    do_return_false(expr);
		  break;

		case OP_LET:    case OP_LET_STAR:
		case OP_LETREC: case OP_LETREC_STAR:
		  {
		    s7_pointer cp;
		    if ((!is_pair(cdr(expr))) || (!is_list(cadr(expr))) || (!is_pair(cddr(expr))))
		      do_return_false(expr);
		    cp = var_list;
		    begin_temp(sc->y, sc->nil);
		    for (s7_pointer vars = cadr(expr); is_pair(vars); vars = cdr(vars))
		      {
			s7_pointer var;
			if (!is_pair(car(vars))) {end_temp(sc->y); do_return_false(expr);}
			var = caar(vars);
			if (direct_memq(var, ((op == OP_LET) || (op == OP_LETREC)) ? cp : var_list)) {end_temp(sc->y); do_return_false(expr);}
			if ((!is_symbol(var)) || (is_keyword(var))) {end_temp(sc->y); do_return_false(expr);}
			cp = cons(sc, var, cp);
			sc->y = cp;
		      }
		    end_temp(sc->y);
		    if (!do_is_safe(sc, cddr(expr), stepper, cp, step_vars, has_set))
		      do_return_false(expr);
		  }
		  break;

		case OP_DO:
		  {
		    s7_pointer combined_vars, cp;
		    if ((!is_pair(cdr(expr))) || (!is_pair(cddr(expr))))  /* (do) or (do (...)) */
		      do_return_false(expr);
		    cp = var_list;
		    sc->temp5 = cp; /* this can be stepped on -- t101-12..16 */
		    combined_vars = (is_pair(cadr(expr))) ? pair_append(sc, cadr(expr), step_vars) : step_vars;
		    sc->w = combined_vars;
		    for (s7_pointer vars = cadr(expr); is_pair(vars); vars = cdr(vars))
		      {
			s7_pointer var;
			if (!is_pair(car(vars))) {end_temp(sc->w); end_temp(sc->temp5); do_return_false(expr);}
			var = caar(vars);
			if ((direct_memq(var, cp)) || (var == stepper)) {end_temp(sc->w); end_temp(sc->temp5); do_return_false(expr);}
			cp = cons(sc, var, cp);
			sc->temp5 = cp;
			if ((is_pair(cdar(vars))) &&
			    (!do_is_safe(sc, cdar(vars), stepper, cp, combined_vars, has_set)))
			  {end_temp(sc->temp5); end_temp(sc->w); do_return_false(expr);}
		      }
		    end_temp(sc->temp5);
		    end_temp(sc->w);
#if 0
		    if (!do_is_safe(sc, cddr(expr), stepper, cp, combined_vars, has_set))
		      do_return_false(expr);
#endif
		    if ((is_pair(cdddr(expr))) &&
			(!do_is_safe(sc, cdddr(expr), stepper, cp, combined_vars, has_set)))
		      do_return_false(expr);
		  }
		  break;

		case OP_SET:
		  {
		    s7_pointer settee;
		    if ((!is_pair(cdr(expr))) || (!is_pair(cddr(expr))))  /* (set!) or (set! x) */
		      do_return_false(expr);
		    settee = cadr(expr);
		    if (!is_symbol(settee))             /* (set! (...) ...) which is tricky due to setter functions/macros */
		      {
			if ((!is_pair(settee)) || (!is_symbol(car(settee))))
			  do_return_false(expr);
			if (!direct_memq(car(settee), var_list)) /* is it a local var */
			  {
			    const s7_pointer setv = lookup_unexamined(sc, car(settee));
			    if (!((setv) &&
				  ((is_sequence(setv)) ||
				   ((is_c_function(setv)) && (is_safe_procedure(c_function_setter(setv)))))))
			      do_return_false(expr);
			    /* if ((has_set) && (!is_sequence(setv))) (*has_set) = true; */
			    /*    ^ trouble in tmock.scm (opt2_fn not set) -- apparently op_simple_do assumes has_fn which set! lacks */
			  }
			if (has_set) (*has_set) = true;
		      }
		    else
		      {
			const s7_pointer end_and_result = caddr(code); /* sc->code */
			/* I think this is trying to catch (set! end i) [do-test-20 s7test] etc and needs the end-and-result form to check that */
#if 1
			if ((is_pair(end_and_result)) &&
			    (is_pair(car(end_and_result))) &&
			    (!is_syntax(caar(end_and_result))))  /* 10-Jan-24 but why? */
			  {
			    bool result;
			    set_match_symbol(settee);
			    result = tree_match(car(end_and_result));  /* (set! end ...) in some fashion */
			    clear_match_symbol(settee);
			    if (result)
			      {
				if (DO_PRINT)
				  fprintf(stderr, "%s[%d]: %s in %s\n", __func__, __LINE__, display(settee), display_truncated(end_and_result));
				do_return_false(expr);
			      }}
#endif
			if (!direct_memq(settee, var_list)) /* is some local variable being set? */
			  {
			    const s7_pointer val = lookup_unexamined(sc, settee);
			    if (has_set) (*has_set) = true;
			    if ((val) && (is_t_integer(val)) && (!all_ints_here(sc, settee, caddr(expr), step_vars)))
			      {
				if (DO_PRINT)
				  fprintf(stderr, "%s[%d]: %s (%s) not all_ints_here in %s with %s\n", __func__, __LINE__,
					  display(settee), display(val), display_truncated(caddr(expr)), display(step_vars));
				do_return_false(expr);
			      }}}
		    if (!do_is_safe(sc, cddr(expr), stepper, var_list, step_vars, has_set))
		      {
			if (DO_PRINT)
			  fprintf(stderr, "%s[%d]: !do_is_safe %s %s %s %s\n", __func__, __LINE__,
				  display(expr), display(stepper), display(var_list), display(step_vars));
			do_return_false(expr);
		      }
		    if (!safe_stepper_expr(sc, expr, stepper))     /* is step var's value used as the stored value by set!? */
		      { /* but this is safe if (set! loc i) where i is int because it checks and copies */
			if (DO_PRINT)
			  fprintf(stderr, "  %s%s[%d]: !safe_stepper_expr %s with %s%s\n",
				  bold_text, __func__, __LINE__, display(expr), display(stepper), unbold_text);
			do_return_false(expr);
		      }}
		  break;

		case OP_LET_TEMPORARILY:
		  if ((!is_pair(cdr(expr))) ||
		      (!is_pair(cadr(expr))) ||
		      (!is_pair(cddr(expr))))
		    do_return_false(expr);
		  for (s7_pointer cp = cadr(expr); is_pair(cp); cp = cdr(cp))
		    if ((!is_pair(car(cp))) ||
			(!is_pair(cdar(cp))) ||
			(!do_is_safe(sc, cdar(cp), stepper, var_list, step_vars, has_set)))
		      do_return_false(expr);
		  if (!do_is_safe(sc, cddr(expr), stepper, var_list, step_vars, has_set))
		    do_return_false(expr);
		  break;

		case OP_COND:
		  for (s7_pointer cp = cdr(expr); is_pair(cp); cp = cdr(cp))
		    if (!do_is_safe(sc, car(cp), stepper, var_list, step_vars, has_set))
		      do_return_false(expr);
		  break;

		case OP_CASE:
		  if ((!is_pair(cdr(expr))) ||
		      (!do_is_safe(sc, cadr(expr), stepper, var_list, step_vars, has_set)))
		    do_return_false(expr);
		  for (s7_pointer cp = cddr(expr); is_pair(cp); cp = cdr(cp))
		    if ((!is_pair(car(cp))) ||      /* (case x #(123)...) */
			(!do_is_safe(sc, cdar(cp), stepper, var_list, step_vars, has_set)))
		      do_return_false(expr);
		  break;

		case OP_IF: case OP_WHEN: case OP_UNLESS:
		case OP_AND: case OP_OR: case OP_BEGIN:
		case OP_WITH_BAFFLE:
		  if (!do_is_safe(sc, cdr(expr), stepper, var_list, step_vars, has_set))
		    do_return_false(expr);
		  break;

		case OP_WITH_LET:
		  do_return_false(expr); /* 11-Jan-24, this was true!? */

		default:
		  do_return_false(expr);
		}} /* is_syntax(head=car(expr)) */
	  else
	    if (head == sc->quote_function)
	      {
		if ((!is_pair(cdr(expr))) || (!is_null(cddr(expr))))  /* (#_quote . 1) or (#_quote 1 2) etc */
		  do_return_false(expr);
	      }
	    else
	      {
		if ((is_pair(expr)) && (is_pair(cdr(expr))))
		  {
		    if ((is_saver(head)) && (direct_translucent_member(stepper, cdr(expr))))
		      do_return_false(expr);
		    if (is_setter(head)) /* tree_inspect_stepper in tmp? */
		      {
			s7_pointer arg;
			for (arg = cdr(expr); is_pair(cdr(arg)); arg = cdr(arg));
			if ((car(arg) == stepper) ||
			    ((is_pair(car(arg))) &&
			     (((is_saver(caar(arg))) && (direct_memq(stepper, cdar(arg)))) ||
			      ((is_translucent(caar(arg))) && (is_pair(cdar(arg))) && (cadar(arg) == stepper))))) /* is_pair for (write) etc */
			  do_return_false(expr);
		      }}

		if ((is_pair(expr)) && (is_pair(cdr(expr))) &&
		    (is_symbol(head)) &&
		    (!initial_value_is_defined(sc, head)) &&
		    (direct_memq(stepper, cdr(expr))))
		  {
		    const s7_pointer slot = s7_slot(sc, head);
		    if ((!is_slot(slot)) || (!is_applicable(slot_value(slot)))) /* expr: '(=> () ...) */
		      do_return_false(expr);
		    if ((is_saver(slot_value(slot))) && /* || (is_translucent(slot_value(slot)))) && */
			(direct_translucent_member(stepper, cdr(expr))))
		      do_return_false(expr);
		  }

		{ /* if a macro check both expr and the macro body for the stepper */
		  const s7_pointer val = (is_symbol(head)) ? lookup_unexamined(sc, head) : head; /* head is car(expr) 200 lines back (!) */
		  if ((val) && (is_either_macro(val)) && (!is_setter(val)))
		    {
		      if (tree_memq_1(sc, stepper, expr))
			do_return_false(expr);
		      if (tree_including_quote_memq(sc, stepper, closure_body(val)))
			do_return_false(expr);
		      return(true);
		    }}

		if (!is_optimized(expr))
		  do_return_false(expr);
		if (optimize_op(expr) == OP_UNKNOWN_NP) /* tmac, (mx 1 (3 4 5)) */
		  do_return_false(expr);
		if (!do_is_safe(sc, cdr(expr), stepper, var_list, step_vars, has_set))
		  do_return_false(expr);

		if (is_setter(head))
		  {
		    /* (hash-table-set! ht i 0): caddr is being saved, so this is not safe; similarly (vector-set! v 0 i) etc */
		    if ((has_set) &&
			(!direct_memq(cadr(expr), var_list)) &&   /* non-local is being changed */
			((cadr(expr) == stepper) ||               /* stepper is being set? */
			 (!is_pair(cddr(expr))) ||
			 (!is_pair(cdddr(expr))) ||
			 (is_pair(cddddr(expr))) ||
			 ((head == sc->hash_table_set_symbol) && (caddr(expr) == stepper)) ||
			 (cadddr(expr) == stepper) ||             /* used to check is_symbol here and above but that's unnecessary */
			 ((is_pair(cadddr(expr))) && (s7_tree_memq(sc, stepper, cadddr(expr))))))
		      (*has_set) = true;
		    /* and also set stepper unsafe? and also any other steppers */
		    /* need a way to lock unsafe_stepper -- maybe set safe, clear here, do not set elsewhere */

		    if (!do_is_safe(sc, cddr(expr), stepper, var_list, step_vars, has_set))
		      do_return_false(expr);
		    if (!safe_stepper_expr(sc, expr, stepper))
		      do_return_false(expr);
		  }}}}
  return(true);
}











#if CYCLE_DEBUGGING
  static char *base = NULL, *min_char = NULL;
#endif









bool has_safe_steppers(s7_scheme *sc, s7_pointer let)
{
  for (s7_pointer slot = let_slots(let); is_not_slot_end(slot); slot = next_slot(slot))
    {
      const s7_pointer val = slot_value(slot);
      if (slot_has_expression(slot))
	{
	  const s7_pointer step_expr = T_Pair(slot_expression(slot));
	  if (is_safe_stepper_expr(step_expr))
	    {
	      if (is_t_integer(val))
		{
		  if (is_int_optable(step_expr))
		    set_safe_stepper(slot);
		  else
		    if (no_int_opt(step_expr))
		      clear_safe_stepper(slot);
		    else
		      {
			sc->pc = 0;
			if (int_optimize(sc, step_expr))
			  {
			    set_safe_stepper(slot);
			    set_is_int_optable(step_expr);
			  }
			else
			  {
			    clear_safe_stepper(slot);
			    set_no_int_opt(step_expr);
			  }}}
	      else
		if (is_small_real(val))
		  {
		    if (is_float_optable(step_expr))
		      set_safe_stepper(slot);
		    else
		      if (no_float_opt(step_expr))
			clear_safe_stepper(slot);
		      else
			{
			  sc->pc = 0;
			  if (float_optimize(sc, step_expr))
			    {
			      set_safe_stepper(slot);
			      set_is_float_optable(step_expr);
			    }
			  else
			    {
			      clear_safe_stepper(slot);
			      set_no_float_opt(step_expr);
			    }}}
		else set_safe_stepper(slot);  /* ?? shouldn't this check types ?? */
	    }}
      else
	{
	  if (is_t_real(val))
	    slot_set_value(slot, make_real(sc, real(val)));         /* 2-Mar-25 was mutable?  this is not a stepper, just a do local with no step expr */
	  else
	    if (is_t_integer(val))
	      slot_set_value(slot, make_integer(sc, integer(val))); /* same as above */
	  set_safe_stepper(slot);
	}
      if (!is_safe_stepper(slot))
	return(false);
    }
  return(true);
}

static bool copy_if_end_ok(s7_scheme *sc, s7_pointer dest, s7_pointer source, s7_int i, s7_pointer endp, s7_pointer stepper)
{
  if ((fn_proc(endp) == g_num_eq_2) && (is_symbol(cadr(endp))) && (is_symbol(caddr(endp))))
    {
      s7_pointer end_slot = s7_t_slot(sc, (cadr(endp) == slot_symbol(stepper)) ? caddr(endp) : cadr(endp));
      if ((is_slot(end_slot)) && (is_t_integer(slot_value(end_slot))))
	{
	  copy_to_same_type(sc, dest, source, i, integer(slot_value(end_slot)), i);
	  return(true);
	}}
  return(false);
}

static bool op_dox_init(s7_scheme *sc)
{
  s7_pointer test;
  const s7_pointer code = cdr(sc->code);
  const s7_pointer let = inline_make_let(sc, sc->curlet);
  sc->temp1 = let;
  for (s7_pointer vars = car(code); is_pair(vars); vars = cdr(vars))
    {
      add_slot(sc, let, caar(vars), fx_call(sc, cdar(vars)));
      if (is_pair(cddar(vars)))
	slot_set_expression(let_slots(let), cddar(vars));
      else slot_just_set_expression(let_slots(let), sc->nil);
    }
  set_curlet(sc, let);
  sc->temp1 = sc->unused;
  test = cadr(code);
  if (is_true(sc, sc->value = fx_call(sc, test)))
    {
      sc->code = cdr(test);
      return(true); /* goto DO_END_CLAUSES */
    }
  sc->code = T_Pair(cddr(code));
  push_stack_no_args(sc, (intptr_t)((is_null(cdr(sc->code))) ? OP_DOX_STEP_O : OP_DOX_STEP), code);
  return(false); /* goto BEGIN */
}

static goto_t op_dox_no_body_1(s7_scheme *sc, s7_pointer slots, s7_pointer end, int32_t steppers, s7_pointer stepper)
{
  s7_function endf = fx_proc(end);
  s7_pointer endp = car(end);
  if ((endf == fx_c_nc) || (endf == fx_c_0c))
    {
      endf = fn_proc(endp);
      endp = cdr(endp);
    }
  if (steppers == 1)
    {
      s7_function func = fx_proc(slot_expression(stepper)); /* e.g. fx_add_s1 */
      s7_pointer args = car(slot_expression(stepper));
      if ((func == fx_c_nc) || (func == fx_c_0c))
	{
	  func = fn_proc(args);
	  args = cdr(args);
	}
      if (((func == fx_cdr_s) || (func == fx_cdr_t)) &&
	  (cadr(args) == slot_symbol(stepper)))
	{
	  do {slot_set_value(stepper, cdr(slot_value(stepper)));} while (endf(sc, endp) == sc->F);
	  sc->value = sc->T;
	}
      else /* (- n 1) tpeak dup */
	if (((func == fx_add_t1) || (func == fx_add_u1)) && (is_t_integer(slot_value(stepper))))
	  {
	    const s7_pointer num = make_mutable_integer(sc, integer(slot_value(stepper)));
	    slot_set_value(stepper, num);
	    if (!no_bool_opt(end))
	      {
		sc->pc = 0;
		if (bool_optimize(sc, end))  /* in dup.scm this costs more than the fb(o) below saves (search is short) */
		  {                          /*    but tc is much slower (and bool|int_optimize dominates) */
		    opt_info *o = sc->opts[0];
		    bool (*fb)(opt_info *o) = q_call(o).fb;
		    do {integer(num)++;} while (!fb(o)); /* do {integer(num)++;} while ((sc->value = optf(sc, endp)) == sc->F); */
		    clear_mutable_integer(num);
		    sc->value = sc->T;
		    sc->code = cdr(end);
		    return(goto_do_end_clauses);
		  }
		set_no_bool_opt(end);
	      }
	    do {integer(num)++;} while ((sc->value = endf(sc, endp)) == sc->F);
	    clear_mutable_integer(num);
	  }
	else do {slot_set_value(stepper, func(sc, args));} while ((sc->value = endf(sc, endp)) == sc->F);
      sc->code = cdr(end);
      return(goto_do_end_clauses);
    }
  if ((steppers == 2) &&
      (!is_not_slot_end(next_slot(next_slot(slots)))))
    {
      s7_pointer step1 = slots;
      const s7_pointer expr1 = slot_expression(step1);
      const s7_pointer step2 = next_slot(step1);
      const s7_pointer expr2 = slot_expression(step2); /* presetting fx_proc/car(expr) is not faster */
      if ((fx_proc(expr2) == fx_subtract_u1) &&
	  (is_t_integer(slot_value(step2))) &&
	  (endf == fx_num_eq_ui))
	{
	  s7_int lim = integer(caddr(endp));
	  for (s7_int i = integer(slot_value(step2)) - 1; i >= lim; i--)
	    slot_set_value(step1, fx_call(sc, expr1));
	}
      else
	do {
	  slot_set_value(step1, fx_call(sc, expr1));
	  slot_set_value(step2, fx_call(sc, expr2));
	} while ((sc->value = endf(sc, endp)) == sc->F);
      sc->code = cdr(end);
      if (!is_pair(sc->code)) return(goto_start);                  /* no result: (define (f) (do ((x 0 (+ x 1)) (i 0 (+ i 1))) ((= i 1)))) (f) (f) */
      if ((!is_symbol(car(sc->code))) || (is_pair(cdr(sc->code)))) /* more than one result: (define (f) (do ((x 0 (+ x 1)) (i 0 (+ i 1))) ((= i 1) x 3 4))) (f) */
	return(goto_do_end_clauses);
      step1 = s7_slot(sc, car(sc->code));
      if (step1 == sc->undefined)                                  /* (let () (define (f) (do ((x 0 (+ x 1)) (i 0 (+ i 1))) ((= i 1) y))) (f)) */
	unbound_variable_error_nr(sc, car(sc->code));
      sc->value = slot_value(step1);
      if (is_t_real(sc->value))
	clear_mutable_number(sc->value);
      return(goto_start);
    }
  do {
    s7_pointer slot = slots;
    do {
      if (slot_has_expression(slot))
	slot_set_value(slot, fx_call(sc, slot_expression(slot)));
      slot = next_slot(slot);
    } while (is_not_slot_end(slot));
  } while ((sc->value = endf(sc, endp)) == sc->F);
  sc->code = cdr(end);
  return(goto_do_end_clauses);
}

static goto_t op_dox(s7_scheme *sc)
{
  /* any number of steppers using dox exprs, end also dox, body and end result arbitrary.
   *    since all these exprs are local, we don't need to jump until the body
   */
  s7_int id;
  int32_t steppers = 0;
  s7_pointer code, end, endp, stepper = NULL, slots;
  const s7_pointer form = sc->code;
  s7_function endf;
  const s7_pointer let = inline_make_let(sc, sc->curlet);   /* new let is not tied into the symbol lookup process yet */
  if (SHOW_EVAL_OPS) fprintf(stderr, "%s[%d]: %s\n", __func__, __LINE__, display(form));
  sc->temp1 = let;
  sc->code = cdr(sc->code);
  for (s7_pointer vars = car(sc->code); is_pair(vars); vars = cdr(vars))
    {
      const s7_pointer expr = cdar(vars);
      s7_pointer slot;
      const s7_pointer val = fx_call(sc, expr);
      const s7_pointer stp = cdr(expr); /* cddar(vars) */
      new_cell_unchecked(sc, slot, T_SLOT);
      slot_set_symbol_and_value(slot, caar(vars), val);
      if (is_pair(stp))
	{
	  steppers++;
	  stepper = slot;
	  slot_set_expression(slot, stp);
	}
      else slot_just_set_expression(slot, sc->nil);
      slot_set_next(slot, let_slots(let));
      let_set_slots(let, slot);
    }
  set_curlet(sc, let);
  slots = let_slots(sc->curlet);
  sc->temp1 = sc->unused;
  id = let_id(let);

  /* the fn_calls above could have redefined a previous stepper, so that its symbol_id is > let let_id when we get here,
   *   so we use symbol_set_local_slot_unchecked below to sidestep the debugger (see zauto.scm: i is a stepper, but then mock-vector-ref uses i as its index)
   */
  for (s7_pointer slot = slots; is_not_slot_end(slot); slot = next_slot(slot))
    symbol_set_local_slot_unchecked_and_unincremented(slot_symbol(slot), id, slot);

  end = cadr(sc->code);
  endp = car(end);
  endf = fx_proc(end);

  if ((loop_end_possible(end)) && (steppers == 1) &&
      (is_t_integer(slot_value(stepper))))
    {
      const s7_pointer stop_slot = (is_symbol(caddr(endp))) ? opt_integer_symbol(sc, caddr(endp)) : sc->nil;
      if (stop_slot) /* sc->nil -> it's an integer */
	{
	  set_has_loop_end(stepper);
	  set_loop_end(stepper, (is_slot(stop_slot)) ? integer(slot_value(stop_slot)) : integer(caddr(endp)));
	}}

  if (is_true(sc, sc->value = endf(sc, endp)))
    {
      sc->code = cdr(end);
      return(goto_do_end_clauses);
    }
  code = cddr(sc->code);
  if (is_null(code)) /* no body -- how does this happen? from eval call of op_dox 96130 possibly from check_do */
    {
      if (DO_PRINT) fprintf(stderr, "dox %d, no body\n", __LINE__);
      return(op_dox_no_body_1(sc, slots, end, steppers, stepper));
    }

  if ((is_null(cdr(code))) && /* 1 expr, code is cdddr(form) here */
      (is_pair(car(code))))
    {
      const s7_pointer body = car(code);
      s7_pfunc bodyf = NULL;

      sc->do_body_p = body;
      if ((!no_cell_opt(code)) &&
	  (has_safe_steppers(sc, sc->curlet)))
	bodyf = s7_optimize_nv(sc, code);

      if ((!bodyf) &&
	  (is_fxable(sc, body)) &&     /* happens very rarely, #_* as car etc */
	  (is_c_function(car(body))))
	{
	  if ((S7_DEBUGGING) && (lookup(sc, c_function_symbol(car(body))) != car(body)))
	    fprintf(stderr, "%s[%d]: replacing %s with %s -> %s in %s\n", __func__, __LINE__,
		    display(car(body)),
		    display(c_function_symbol(car(body))),
		    display(lookup(sc, c_function_symbol(car(body)))),
		    display(body));
	  bodyf = s7_optimize_nv(sc, set_dlist_1(sc, set_ulist_1(sc, c_function_symbol(car(body)), cdr(body)))); /* trouble! #_xyzzy need not match xyzzy */
	}
      if (bodyf)
	{
	  if (steppers == 1)                                /* one expr body, 1 stepper */
	    {
	      const s7_pointer stepa = car(slot_expression(stepper));
	      const s7_function stepf = fx_proc(slot_expression(stepper));
	      if (((stepf == fx_add_t1) || (stepf == fx_add_u1)) && (is_t_integer(slot_value(stepper))))
		{
		  s7_int i = integer(slot_value(stepper));
		  opt_info *o = sc->opts[0];
		  if (bodyf == opt_cell_any_nv)
		    {
		      s7_pointer (*fp)(opt_info *o) = q_call(o).fp;
		      if (!((fp == opt_p_pip_sso) && (q_arg2(o).p == q_arg4(o).p) &&
			    (((q_func(o).p_pip_f == string_set_p_pip_unchecked) && (q_func3(o).p_pi_f == string_ref_p_pi_unchecked)) ||
			     ((q_func(o).p_pip_f == string_set_p_pip_direct) && (q_func3(o).p_pi_f == string_ref_p_pi_direct)) ||
			     ((q_func(o).p_pip_f == vector_set_p_pip_unchecked) && (q_func3(o).p_pi_f == t_vector_ref_p_pi_unchecked)) ||
			     ((q_func(o).p_pip_f == t_vector_set_p_pip_direct) && (q_func3(o).p_pi_f == t_vector_ref_p_pi_direct)) ||
			     ((q_func(o).p_pip_f == list_set_p_pip_unchecked) && (q_func3(o).p_pi_f == list_ref_p_pi_unchecked))) &&
			    (copy_if_end_ok(sc, slot_value(q_arg1(o).p), slot_value(q_arg3(o).p), i, endp, stepper))))
			{
			  if (has_loop_end(stepper))
			    {                /* (do ((val 0) (i 0 (+ i 1))) ((= i 1) val) (set! val (real-part (v b1 b2)))) */
			      s7_int lim = loop_end(stepper);
			      if ((i >= 0) && (lim < NUM_SMALL_INTS))
				do {fp(o); slot_set_value(stepper, small_int(++i));} while (i < lim);
			      else do {fp(o); slot_set_value(stepper, make_integer(sc, ++i));} while (i < lim);
			      sc->value = sc->T;
			    }
			  else
			    do {             /* (do ((i start (+ i 1))) ((= end i)) (display i)) */
			      fp(o);
			      slot_set_value(stepper, make_integer(sc, ++i));
			    } while ((sc->value = endf(sc, endp)) == sc->F);
			}}
		  else
		    if (!(((bodyf == opt_float_any_nv) && (q_call(o).fd == opt_d_7pid_ss_ss) &&
			   (q_arg2(o).p == q_arg4(o).p) &&
			   ((q_func(o).d_7pid_f == float_vector_set_d_7pid) || (q_func(o).d_7pid_f == float_vector_set_d_7pid_direct)) &&
			   ((q_func1(o).d_7pi_f == float_vector_ref_d_7pi) || (q_func1(o).d_7pi_f == float_vector_ref_d_7pi_direct)) &&
			   (copy_if_end_ok(sc, slot_value(q_arg1(o).p), slot_value(q_arg3(o).p), i, endp, stepper))) ||

			  ((bodyf == opt_int_any_nv) && ((q_call(o).fi == opt_i_7pii_ssf) || (q_call(o).fi == opt_i_7pii_ssf_vset)) &&
			   (q_arg2(o).p == q_func1_arg(o).q_arg2(o1).p) &&
			   (((q_func(o).i_7pii_f == int_vector_set_i_7pii) && (q_func1_arg(o).q_func(o1).i_7pi_f == int_vector_ref_i_7pi)) ||
			    ((q_func(o).i_7pii_f == int_vector_set_i_7pii_direct) && (q_func1_arg(o).q_func(o1).i_7pi_f == int_vector_ref_i_pi_direct))) &&
			   (copy_if_end_ok(sc, slot_value(q_arg1(o).p), slot_value(q_func1_arg(o).q_arg1(o1).p), i, endp, stepper)))))
		      /* here the has_loop_end business doesn't happen much */
		      do {                 /* (do ((count 0) (i 7 (+ i 1))) ((= i 10) count) (set! count (quotient i 3))) */
			bodyf(sc);
			slot_set_value(stepper, make_integer(sc, ++i));
		      } while ((sc->value = endf(sc, endp)) == sc->F);
		  sc->code = cdr(end);
		  sc->do_body_p = NULL;
		  return(goto_do_end_clauses);
		}
	      do {              /* (do ((count 0.0) (i 7.0 (+ i 1.0))) ((>= i 10.0) count) (set! count (modulo i 3.0))) */
		bodyf(sc);
		slot_set_value(stepper, stepf(sc, stepa));
	      } while ((sc->value = endf(sc, endp)) == sc->F);
	      sc->code = cdr(end);
	      sc->do_body_p = NULL;
	      return(goto_do_end_clauses);
	    }

	  if ((steppers == 2) &&
	      (!is_not_slot_end(next_slot(next_slot(slots)))))
	    {
	      const s7_pointer slot1 = slots, slot2 = next_slot(slots);
	      const s7_function f1 = fx_proc(slot_expression(slot1));
	      const s7_function f2 = fx_proc(slot_expression(slot2));
	      const s7_pointer p1 = car(slot_expression(slot1));
	      const s7_pointer p2 = car(slot_expression(slot2));
	      /* split out opt_float_any_nv gained nothing (see tmp), same for opt_cell_any_nv, constant end value was never hit */
	      if (bodyf == opt_cell_any_nv)
		{
		  opt_info *o = sc->opts[0];
		  s7_pointer (*fp)(opt_info *o) = q_call(o).fp;
		  s7_pointer slot3 = NULL;
		  /* thash case -- this is dumb */
		  if ((f2 == fx_add_u1) && (is_t_integer(slot_value(slot2))) && (cadr(endp) == slot_symbol(slot2)) && (!s7_tree_memq(sc, cadr(endp), body)) &&
		      (((endf == fx_num_eq_ui) && (is_t_integer(caddr(endp)))) ||
		       ((endf == fx_num_eq_us) && (slot3 = opt_integer_symbol(sc, caddr(endp))) && (!s7_tree_memq(sc, caddr(endp), body)))))
		    { /* (do ((i 0 (+ i 1)) (z (random 100) (random 100))) ((= i 5000000) counts) (hash-table-set! counts z (+ (or (hash-table-ref counts z) 0) 1))) */
		      s7_int i = integer(slot_value(slot2));
		      s7_int endi = (is_t_integer(caddr(endp))) ? integer(caddr(endp)) : integer(slot_value(slot3));
		      do {
			fp(o);
			slot_set_value(slot1, f1(sc, p1));
			i++;
		      } while (i < endi);
		      slot_set_value(slot2, make_integer(sc, endi));
		    }
		  else
		    do {          /* (do ((i 0 (+ i 1)) (lst lis (cdr lst))) ((= i (- len 1)) (reverse result)) (set! result (cons (car lst) result))) */
		      fp(o);
		      slot_set_value(slot1, f1(sc, p1));
		      slot_set_value(slot2, f2(sc, p2));
		    } while ((sc->value = endf(sc, endp)) == sc->F);
		}
	      else
		do {              /* (do ((i 0 (+ i 1)) (j 0 (+ j 1))) ((= i 3) x) (set! x (max x (* i j)))) */
		  bodyf(sc);
		  slot_set_value(slot1, f1(sc, p1));
		  slot_set_value(slot2, f2(sc, p2));
		} while ((sc->value = endf(sc, endp)) == sc->F);
	      sc->code = cdr(end);
	      sc->do_body_p = NULL;
	      return(goto_do_end_clauses);
	    }
	  if (bodyf == opt_cell_any_nv)
	    {                     /* (do ((i npats (- i 1)) (ipats ipats (cdr ipats)) (a '())) ((zero? i) a) (set! a (cons (car ipats) a))) */
	      opt_info *o = sc->opts[0];
	      s7_pointer (*fp)(opt_info *o) = q_call(o).fp;
	      do {
		s7_pointer slot1 = slots;
		fp(o);
		do {
		  if (slot_has_expression(slot1))
		    slot_set_value(slot1, fx_call(sc, slot_expression(slot1)));
		  slot1 = next_slot(slot1);
		} while (is_not_slot_end(slot1));
	      } while ((sc->value = endf(sc, endp)) == sc->F);
	    }
	  else
	    do { /* (do ((i 0 (+ i 1)) (ph 0.0 (+ ph incr)) (kph 0.0 (+ kph kincr))) ((= i 4410)) (float-vector-set! v1 i (+ (cos ph) (cos kph)))) */
	      s7_pointer slot1 = slots;
	      bodyf(sc);
	      do {
		if (slot_has_expression(slot1))
		  slot_set_value(slot1, fx_call(sc, slot_expression(slot1)));
		slot1 = next_slot(slot1);
	      } while (is_not_slot_end(slot1));
	    } while ((sc->value = endf(sc, endp)) == sc->F);
	  sc->code = cdr(end);
	  sc->do_body_p = NULL;
	  return(goto_do_end_clauses);
	} /* if (bodyf) ... */

      if ((steppers == 1) &&
	  (car(body) == sc->set_symbol) &&
	  (is_pair(cdr(body))) &&
	  (is_symbol(cadr(body))) &&
	  (is_pair(cddr(body))) &&
	  ((has_fx(cddr(body))) || (is_fxable(sc, caddr(body)))) &&
	  (is_null(cdddr(body))))
	{
	  s7_pointer val = cddr(body), stepa;
	  s7_function stepf, valf;
	  const s7_pointer slot = s7_slot(sc, cadr(body));
	  if (slot == sc->undefined)      /* (let ((lim 1)) (define (f) (let ((y 1)) (do ((i 0 (+ i y))) ((= i lim)) (set! xxx 3)))) (f)) */
	    unbound_variable_error_nr(sc, cadr(body));
	  /* here we could jump to the end of this procedure (unsetting op_dox etc) to avoid (set! a a) as an error if 'a is immutable */
	  if (is_immutable_slot(slot))    /* (let ((lim 1)) (define-constant x 1) (define (f) (let ((y 1)) (do ((i 0 (+ i y))) ((= i lim)) (set! x 3)))) (f)) */
	    immutable_object_error_nr(sc, set_elist_3(sc, wrap_string(sc, "~S is immutable in ~S", 21), cadr(body), body)); /* "x is immutable in (set! x 3)" */

	  if (!has_fx(val))
	    set_fx(val, fx_choose(sc, val, sc->curlet, let_symbol_is_safe));
	  valf = fx_proc(val);
	  val = car(val);
	  stepf = fx_proc(slot_expression(stepper));
	  stepa = car(slot_expression(stepper));
	  do {             /* (do ((i 1 4)) ((> i 3)) (set! x (+ x i))) */
	    slot_set_value(slot, valf(sc, val));
	    slot_set_value(stepper, stepf(sc, stepa));
	  } while ((sc->value = endf(sc, endp)) == sc->F);
	  sc->code = cdr(end);
	  return(goto_do_end_clauses);
	}}
  else /* more than one expr */
    {
      s7_pointer p = code;
      bool use_opts = false;
      int32_t body_len = 0;
      opt_info *body[32];
      #define MAX_OPT_BODY_SIZE 32

      if ((!no_cell_opt(code)) &&
	  (has_safe_steppers(sc, sc->curlet)))
	{
	  sc->pc = 0;
	  for (int32_t k = 0; (is_pair(p)) && (k < MAX_OPT_BODY_SIZE); k++, p = cdr(p), body_len++)
	    {
	      opt_info *start = sc->opts[sc->pc];
	      if (!cell_optimize(sc, p))
		{
		  set_no_cell_opt(code);
		  p = code;
		  break;
		}
	      oo_idp_nr_fixup(start);
	      body[k] = start;
	    }
	  use_opts = is_null(p);
	}
      if (p == code)
	for (; is_pair(p); p = cdr(p))
	  if (!is_fxable(sc, car(p)))
	    break;
      if (is_null(p))
	{
	  s7_pointer stepa = NULL;
	  s7_function stepf = NULL;
	  if (!use_opts)
	    fx_annotate_args(sc, code, sc->curlet);
	  if (stepper)
	    {
	      stepf = fx_proc(slot_expression(stepper));
	      stepa = car(slot_expression(stepper));
	    }
	  while (true) /* (do ((i 0 (+ 1 i))) ((= end i)) (set! end 8) (display i)) */
	    {
	      if (use_opts)
		for (int32_t i = 0; i < body_len; i++)
		  q_call(body[i]).fp(body[i]);
	      /* opt_set_p_d_f shoot: 144,186,857  => s7.c:opt_set_p_d_f (2,093,278x) (b also, big/fft as part of fft code 7M) */
	      else
		for (s7_pointer p1 = code; is_pair(p1); p1 = cdr(p1))
		  fx_call(sc, p1);

	      if (steppers == 1)
		slot_set_value(stepper, stepf(sc, stepa));
	      else
		{
		  s7_pointer slot = slots;
		  do {
		    if (slot_has_expression(slot))
		      slot_set_value(slot, fx_call(sc, slot_expression(slot)));
		    slot = next_slot(slot);
		  } while (is_not_slot_end(slot));
		}
	      if (is_true(sc, sc->value = endf(sc, endp)))
		{
		  sc->code = cdr(end);
		  return(goto_do_end_clauses);
		}}}}
  if ((is_null(cdr(code))) && /* one expr */
      (is_pair(car(code))))
    {
      code = car(code);
      if ((is_syntactic_pair(code)) ||
	  (is_symbol_and_syntactic(car(code))))
	{
	  push_stack_no_args_direct(sc, OP_DOX_STEP_O);
	  if (is_syntactic_pair(code))
	    sc->cur_op = (opcode_t)optimize_op(code);
	  else
	    {
	      sc->cur_op = (opcode_t)symbol_syntax_op_checked(code);
	      pair_set_syntax_op(code, sc->cur_op);
	    }
	  sc->code = code;
	  return(goto_top_no_pop);
	}}
  pair_set_syntax_op(form, OP_DOX_INIT);
  sc->code = T_Pair(cddr(sc->code));
  push_stack_no_args(sc, (intptr_t)((is_null(cdr(sc->code))) ? OP_DOX_STEP_O : OP_DOX_STEP), cdr(form));
  return(goto_begin);
}

static inline bool op_dox_step_1(s7_scheme *sc) /* inline for 50 in concordance, 30 in dup */
{
  s7_pointer slot = let_slots(sc->curlet);
  do {                                      /* every dox case has vars (else op_do_no_vars) */
    if (slot_has_expression(slot))          /* splitting out 1-slot has_expr case is not faster (not enough hits) */
      slot_set_value(slot, fx_call(sc, slot_expression(slot)));
    slot = next_slot(slot);
    } while (is_not_slot_end(slot));
  sc->value = fx_call(sc, cadr(sc->code));
  if (is_true(sc, sc->value))
    {
      sc->code = cdadr(sc->code);
      return(true);
    }
  return(false);
}

static void op_dox_step(s7_scheme *sc)
{
  push_stack_no_args_direct(sc, OP_DOX_STEP);
  sc->code = T_Pair(cddr(sc->code));
}

static void op_dox_step_o(s7_scheme *sc)
{
  push_stack_no_args_direct(sc, OP_DOX_STEP_O);
  sc->code = caddr(sc->code);
}

static void op_dox_no_body(s7_scheme *sc)
{
  s7_pointer slot, var, test, result;
  s7_function testf;

  sc->code = cdr(sc->code);
  var = caar(sc->code);
  testf = fx_proc(cadr(sc->code));
  test = caadr(sc->code);
  result = cdadr(sc->code);

  if ((!in_heap(sc->code)) &&
      (is_let(opt3_any(sc->code)))) /* (*repl* 'keymap) anything -> segfault because opt3_any here is #f. (see line 80517) */
    {
      s7_pointer let = update_let_with_slot(sc, opt3_any(sc->code), fx_call(sc, cdr(var)));
      let_set_outlet(let, sc->curlet);
      set_curlet(sc, let);
    }
  else set_curlet(sc, make_let_with_slot(sc, sc->curlet, car(var), fx_call(sc, cdr(var))));

  slot = let_slots(sc->curlet);
  if ((is_t_integer(slot_value(slot))) &&
      ((integer(opt2_con(sc->code))) != 0))
    {
      const s7_int incr = integer(opt2_con(sc->code));
      const s7_pointer istep = make_mutable_integer(sc, integer(slot_value(slot))); /* mutable integer is faster here than wrapped */
      /* this can cause unexpected, but correct behavior: (do ((x 0) (i 0 (+ i 1))) ((= i 1) x) (set! x (memq x '(0)))) -> #f
       *   because (eq? 0 x) here is false -- memv will return '(0).  tree-count is similar.
       */
      slot_set_value(slot, istep);
      if (testf == fx_or_2a)
	{
	  const s7_pointer t1 = cadr(test);
	  const s7_pointer t2 = caddr(test);
	  const s7_function f1 = fx_proc(cdr(test));
	  const s7_function f2 = fx_proc(cddr(test));
	  while ((f1(sc, t1) == sc->F) && (f2(sc, t2) == sc->F))
	    integer(istep) += incr;
	}
      else while (testf(sc, test) == sc->F) {integer(istep) += incr;}
      if (is_small_int(integer(istep)))
	slot_set_value(slot, small_int(integer(istep)));
      else clear_mutable_integer(istep); /* just clears the T_MUTABLE bit */
      sc->value = fx_call(sc, result);
    }
  else
    {
      const s7_function stepf = fx_proc(cddr(var));
      const s7_pointer step = caddr(var);
      if (testf == fx_or_and_2a)
	{
	  const s7_pointer f1_arg = cadr(test), p = opt3_pair(test); /* cdadr(p) */
	  const s7_function f1 = fx_proc(cdr(test));
	  const s7_pointer f2_arg = car(p);
	  const s7_pointer f3_arg = cadr(p);
	  const s7_function f2 = fx_proc(p);
	  const s7_function f3 = fx_proc(cdr(p));
	  if (((stepf == fx_add_t1) || (stepf == fx_add_u1)) && (is_t_integer(slot_value(slot))))
	    {
	      const s7_pointer ip = make_mutable_integer(sc, integer(slot_value(slot)));
	      slot_set_value(slot, ip);
	      while ((f1(sc, f1_arg) == sc->F) &&
		     ((f2(sc, f2_arg) == sc->F) || (f3(sc, f3_arg) == sc->F)))
		integer(ip)++;
	      clear_mutable_integer(ip);
	    }
	  else
	    while ((f1(sc, f1_arg) == sc->F) &&
		   ((f2(sc, f2_arg) == sc->F) || (f3(sc, f3_arg) == sc->F)))
	      slot_set_value(slot, stepf(sc, step));
	}
      else while (testf(sc, test) == sc->F) {slot_set_value(slot, stepf(sc, step));}
      sc->value = fx_call(sc, result);
    }
}

static void op_dox_pending_no_body(s7_scheme *sc)
{
  s7_pointer test, slots;
  bool all_steps = true;
  const s7_pointer let = inline_make_let(sc, sc->curlet);
  sc->temp1 = let;
  sc->code = cdr(sc->code);
  for (s7_pointer vars = car(sc->code); is_pair(vars); vars = cdr(vars))
    {
      add_slot(sc, let, caar(vars), fx_call(sc, cdar(vars)));
      if (is_pair(cddar(vars)))
	slot_set_expression(let_slots(let), cddar(vars));
      else
	{
	  all_steps = false;
	  slot_just_set_expression(let_slots(let), sc->nil);
	}}
  slots = let_slots(let);
  set_curlet(sc, let);
  sc->temp1 = sc->unused;
  test = cadr(sc->code);

  let_set_has_pending_value(sc->curlet);
  if ((all_steps) &&
      (!is_not_slot_end(next_slot(next_slot(slots)))) &&
      (is_pair(cdr(test))))
    {
      const s7_pointer slot1 = slots;
      const s7_pointer expr1 = slot_expression(slot1);
      const s7_pointer slot2 = next_slot(slot1);
      const s7_pointer expr2 = slot_expression(slot2);
      while (fx_call(sc, test) == sc->F)
	{
	  slot_simply_set_pending_value(slot1, fx_call(sc, expr1)); /* use pending_value for GC protection */
	  slot_set_value(slot2, fx_call(sc, expr2));
	  slot_set_value(slot1, slot_pending_value(slot1));
	}
      sc->code = cdr(test);
      let_clear_has_pending_value(sc, sc->curlet);
      return;
    }
  while ((sc->value = fx_call(sc, test)) == sc->F)
    {
      s7_pointer slot = slots;
      do {
	if (slot_has_expression(slot))
	  slot_simply_set_pending_value(slot, fx_call(sc, slot_expression(slot)));
	slot = next_slot(slot);
      } while (is_not_slot_end(slot));
      slot = slots;
      do {
	if (slot_has_expression(slot))
	  slot_set_value(slot, slot_pending_value(slot));
	slot = next_slot(slot);
      } while (is_not_slot_end(slot));
    }
  sc->code = cdr(test);
  let_clear_has_pending_value(sc, sc->curlet);
}

static bool op_do_no_vars_no_opt_1(s7_scheme *sc)
{
  sc->value = fx_call(sc, cadr(sc->code));
  if (is_true(sc, sc->value))
    {
      sc->code = cdadr(sc->code);
      return(true);
    }
  push_stack_no_args_direct(sc, OP_DO_NO_VARS_NO_OPT_1);
  sc->code = T_Pair(cddr(sc->code));
  return(false);
}

static bool op_do_no_vars(s7_scheme *sc)
{
  s7_pointer p;
  const s7_pointer form = sc->code;
  int32_t i;
  opt_info *body[32];

  sc->code = cdr(sc->code);
  sc->pc = 0;
  for (i = 0, p = cddr(sc->code); (is_pair(p)) && (i < 32); i++, p = cdr(p))
    {
      body[i] = sc->opts[sc->pc];
      if (!cell_optimize(sc, p))
	break;
    }
  if (is_null(p))
    {
      const s7_pointer end = cadr(sc->code);
      set_curlet(sc, inline_make_let(sc, sc->curlet));
      if (i == 1)
	while ((sc->value = fx_call(sc, end)) == sc->F) q_call(body[0]).fp(body[0]); /* presetting body[0] and body[0]-v[0].fp is not faster */
      else
	if (i == 2)
	  {
	    opt_info *o0 = body[0], *o1 = body[1];
	    s7_pointer (*fp0)(opt_info *o) = q_call(o0).fp;
	    s7_pointer (*fp1)(opt_info *o) = q_call(o1).fp;
	    while ((sc->value = fx_call(sc, end)) == sc->F) {fp0(o0); fp1(o1);}
	  }
	else
	  if (i == 0) /* null body! */
	    {
	      s7_function endf = fx_proc(end);
	      s7_pointer endp = car(end);
	      while (!is_true(sc, sc->value = endf(sc, endp))); /* the assignment is (normally) in the noise */
	    }
	  else
	    while ((sc->value = fx_call(sc, end)) == sc->F)
	      for (int32_t k = 0; k < i; k++)
		q_call(body[k]).fp(body[k]);
      sc->code = cdr(end); /* inner let still active during result */
      return(true);
    }
  /* back out */
  pair_set_syntax_op(form, OP_DO_NO_VARS_NO_OPT);
  set_curlet(sc, make_let(sc, sc->curlet));
  return(op_do_no_vars_no_opt_1(sc));
}

static void op_do_no_vars_no_opt(s7_scheme *sc)
{
  sc->code = cdr(sc->code);
  set_curlet(sc, inline_make_let(sc, sc->curlet));
}

static void op_do_no_body_na_vars(s7_scheme *sc) /* vars fxable, end-test not */
{
  s7_pointer stepper = NULL;
  s7_int steppers = 0;
  const s7_pointer let = inline_make_let(sc, sc->curlet);
  sc->temp1 = let;
  sc->code = cdr(sc->code);
  for (s7_pointer vars = car(sc->code); is_pair(vars); vars = cdr(vars))
    {
      add_slot(sc, let, caar(vars), fx_call(sc, cdar(vars)));
      if (is_pair(cddar(vars)))
	{
	  slot_set_expression(let_slots(let), cddar(vars));
	  steppers++;
	  stepper = let_slots(let);
	}
      else slot_just_set_expression(let_slots(let), sc->nil);
    }
  if (steppers == 1) let_set_dox_slot1(let, stepper);
  set_curlet(sc, let);
  sc->temp1 = sc->unused;
  push_stack_no_args_direct(sc, (intptr_t)((steppers == 1) ? OP_DO_NO_BODY_NA_VARS_STEP_1 : OP_DO_NO_BODY_NA_VARS_STEP));
  sc->code = caadr(sc->code);
}

static bool op_do_no_body_na_vars_step(s7_scheme *sc)
{
  if (sc->value != sc->F)
    {
      sc->code = cdadr(sc->code);
      return(true);
    }
  for (s7_pointer slot = let_slots(sc->curlet); is_not_slot_end(slot); slot = next_slot(slot))
    if (slot_has_expression(slot))
      slot_set_value(slot, fx_call(sc, slot_expression(slot)));
  push_stack_no_args_direct(sc, OP_DO_NO_BODY_NA_VARS_STEP);
  sc->code = caadr(sc->code);
  return(false);
}

static bool op_do_no_body_na_vars_step_1(s7_scheme *sc)
{
  if (sc->value != sc->F)
    {
      sc->code = cdadr(sc->code);
      return(true);
    }
  slot_set_value(let_dox_slot1(sc->curlet), fx_call(sc, slot_expression(let_dox_slot1(sc->curlet))));
  push_stack_no_args_direct(sc, OP_DO_NO_BODY_NA_VARS_STEP_1);
  sc->code = caadr(sc->code);
  return(false);
}

static bool do_step1(s7_scheme *sc)
{
  while (true)
    {
      s7_pointer code;
      if (is_null(sc->args)) /* after getting the new values, transfer them into the slot_values */
	{
	  for (s7_pointer slots = sc->code; is_pair(slots); slots = cdr(slots))   /* sc->code here is the original sc->args list */
	    {
	      const s7_pointer slot = car(slots);
	      if (is_immutable_slot(slot))    /* (let () (define (func) (do ((x 0) (i 0 (+ i 1))) ((= i 1) x) (set! x (immutable! 'i)))) (func)) */
		immutable_object_error_nr(sc, set_elist_3(sc, wrap_string(sc, "~S is immutable in ~S", 21), slot_symbol(slot), car(slot_expression(slot))));
	      slot_set_value(slot, slot_pending_value(slot));
	      slot_clear_has_pending_value(slot);
	    }
	  pop_stack_no_op(sc);
	  return(true);
	}
      code = T_Pair(slot_expression(car(sc->args))); /* get the next stepper new value */
      if (has_fx(code))
	{
	  sc->value = fx_call(sc, code);
	  slot_set_pending_value(car(sc->args), sc->value); /* consistently slower if slot_simply_set... here? */
	  sc->args = T_Lst(cdr(sc->args));           /* go to next step var */
	}
      else
	{
	  push_stack_direct(sc, OP_DO_STEP2);
	  sc->code = car(code);
	  return(false);
	}}
}

static bool op_do_step2(s7_scheme *sc)
{
  if (is_multiple_value(sc->value))
    syntax_error_nr(sc, "do: variable step value can't be ~S", 35, set_ulist_1(sc, sc->values_symbol, sc->value));
  slot_set_pending_value(car(sc->args), sc->value);  /* save current value */
  sc->args = cdr(sc->args);                   /* go to next step var */
  return(do_step1(sc));
}

static bool op_do_step(s7_scheme *sc)     /* called only in eval OP_DO_STEP via op_do_end_false */
{
  /* increment all vars, return to endtest
   *   these are also updated in parallel at the end, so we gather all the incremented values first
   * here we know car(sc->args) is not null, args is the list of steppable vars,
   *   any unstepped vars in the do var section are not in this list, so
   *  (do ((i 0 (+ i 1)) (j 2)) ...) arrives here with sc->args: '(slot<((+ i 1)=expr, 0=pending_value>)) -- is this comment correct?
   */
  push_stack_direct(sc, OP_DO_END);
  sc->args = car(sc->args);                /* the var data lists */
  sc->code = T_Lst(sc->args);              /* save the top of the list */
  return(do_step1(sc));
}

static goto_t do_end_code(s7_scheme *sc)
{
  if (is_pair(cdr(sc->code)))
    {
      if (is_undefined_feed_to(sc, car(sc->code)))
	return(goto_feed_to);
      /* never has_fx(sc->code) here (first of a body) */
      push_stack_no_args(sc, sc->begin_op, cdr(sc->code));
      sc->code = car(sc->code);
      return(goto_eval);
    }
  if (has_fx(sc->code))
    {
      sc->value = fx_call(sc, sc->code);
      return(goto_start);
    }
  sc->code = T_Pair(car(sc->code));
  return(goto_eval);
}

static bool do_end_clauses(s7_scheme *sc)
{
  if (!is_null(sc->code))
    return(false);
  if (is_multiple_value(sc->value))
    sc->value = splice_in_values(sc, multiple_value(sc->value));
  return(true);
}

bool op_simple_do_1(s7_scheme *sc, s7_pointer code)
{
  s7_pointer step_expr, step_var, ctr_slot, end_slot;
  s7_function stepf, endf;
  s7_pfunc func;

  if (no_cell_opt(cddr(code)))
    return(false);
  sc->do_body_p = caddr(code);
  func = s7_optimize_nv(sc, cddr(code));
  if (!func)
    {
      set_no_cell_opt(cddr(code));
      return(false);
    }
  /* func must be set */
  step_expr = opt2_pair(code); /* caddr(caar(code)) */
  stepf = fn_proc(step_expr);
  endf = fn_proc(caadr(code));
  ctr_slot = let_dox_slot1(sc->curlet);
  end_slot = let_dox_slot2(sc->curlet);
  step_var = caddr(step_expr);
  /* use g* funcs (not fx) because we're passing the actual values, not the expressions */

  if ((stepf == g_add_x1) &&
      (is_t_integer(slot_value(ctr_slot))) &&
      ((endf == g_num_eq_2) || (endf == g_num_eq_xi) || (endf == g_geq_2)) &&
      (is_t_integer(slot_value(end_slot))))
    {
      const s7_int start = integer(slot_value(ctr_slot)), stop = integer(slot_value(end_slot));
      if (func == opt_cell_any_nv)
	{
	  opt_info *o = sc->opts[0];
	  s7_pointer (*fp)(opt_info *o) = q_call(o).fp;
	  if ((fp == opt_p_ppp_sss) || (fp == opt_p_ppp_sss_mul) || (fp == opt_p_ppp_sss_hset))
	    { /* (do ((i 0 (+ i 1))) ((= i 1) (let-ref lt 'a)) (let-set! lt sym i)) */
	      s7_p_ppp_t fpt = q_func(o).p_ppp_f;
	      for (s7_int i = start; i < stop; i++)  /* thash and below */
		{
		  slot_set_value(ctr_slot, make_integer(sc, i));
		  fpt(sc, slot_value(q_arg1(o).p), slot_value(q_arg2(o).p), slot_value(q_arg3(o).p));
		}}
	  else
	    if (fp == opt_p_ppp_sfs)
	      { /* (do ((i 0 (+ i 1))) ((= i 9)) (vector-set! v4 (expt 2 i) i)) */
		s7_p_ppp_t fpt = q_func(o).p_ppp_f;
		for (s7_int i = start; i < stop; i++)
		  {
		    slot_set_value(ctr_slot, make_integer(sc, i));
		    fpt(sc, slot_value(q_arg1(o).p), q_p_func1_call(o), slot_value(q_arg2(o).p));
		  }}
	    else
	      if ((fp == opt_p_pip_sss_vset) && (start >= 0) && (stop <= vector_length(slot_value(q_arg1(o).p))))
		{ /* (do ((i 0 (+ i 1))) ((= i 10) v) (vector-set! v i i)) */
		  s7_pointer *vels = vector_elements(slot_value(q_arg1(o).p)); /* better in callgrind, possibly slightly slower in time */
		  check_free_heap_size(sc, stop - start);
		  for (s7_int i = start; i < stop; i++)
		    {
		      slot_set_value(ctr_slot, make_integer_unchecked(sc, i));
		      vels[integer(slot_value(q_arg2(o).p))] = slot_value(q_arg3(o).p);
		    }}
	      else /* (do ((i 0 (+ i 1))) ((= i 1) (let-ref lt 'a)) (let-set! lt 'a i)) or (do ((i 0 (+ i 1))) ((= i 10)) (list-set! lst i i)) */
		for (s7_int i = start; i < stop; i++)
		  {
		    slot_set_value(ctr_slot, make_integer(sc, i));
		    fp(o);
		  }}
      else
	{ /* (do ((j (+ nv k -1) (- j 1))) ((< j k)) (set! (r j) (- (r j) (* (q k) (p2 (- j k)))))) */
	  /* (do ((__i__ 0 (+ __i__ 1))) ((= __i__ 1) 32.0) (b 0)) and many more, all wrap-int safe I think */
	  /* splitting out opt_float_any_nv here saves almost nothing */
	  for (s7_int i = start; i < stop; i++)
	    {
	      slot_set_value(ctr_slot, make_integer(sc, i));
	      func(sc);
	    }}
      sc->value = sc->T;
      sc->code = cdadr(code);
      sc->do_body_p = NULL;
      return(true);
    }
  if ((stepf == g_subtract_x1) &&
      (is_t_integer(slot_value(ctr_slot))) &&
      ((endf == g_less_x0) || (endf == g_less_2) || (endf == g_less_xi)) &&
      (is_t_integer(slot_value(end_slot))))
    {
      const s7_int start = integer(slot_value(ctr_slot)), stop = integer(slot_value(end_slot));
      if (func == opt_cell_any_nv)
	{
	  opt_info *o = sc->opts[0];
	  if (!opt_do_copy(sc, o, stop, start + 1))
	    { /* (do ((i 9 (- i 1))) ((< i 0) v) (vector-set! v i i)) */
	      s7_pointer (*fp)(opt_info *o) = q_call(o).fp;
	      for (s7_int i = start; i >= stop; i--)
		{
		  slot_set_value(ctr_slot, make_integer(sc, i));
		  fp(o);
		}}}
      else /* (do ((i 9 (- i 1))) ((< i 0)) (set! (v i) (delay gen 0.5 i))) */
	for (s7_int i = start; i >= stop; i--)
	  {
	    slot_set_value(ctr_slot, make_integer(sc, i));
	    func(sc);
	  }
      sc->value = sc->T;
      sc->code = cdadr(code);
      sc->do_body_p = NULL;
      return(true);
    }
  if ((stepf == g_add_2) &&                   /* this was g_add_2_xi, 27-Sep-24 */
      (is_t_integer(slot_value(ctr_slot))) &&
      ((endf == g_num_eq_2) || (endf == g_num_eq_xi) || (endf == g_geq_2)) &&
      (is_t_integer(slot_value(end_slot))))
    {
      const s7_int start = integer(slot_value(ctr_slot)), stop = integer(slot_value(end_slot)), incr = integer(caddr(step_expr));
      if (func == opt_cell_any_nv)
	{ /* (do ((i 0 (+ i 2))) ((= i 20)) (display (/ i 2))) */
	  /* (do ((i 0 (+ i 8))) ((= i 64)) (write-byte (logand (ash int (- i)) 255))) */
	  opt_info *o = sc->opts[0];
	  s7_pointer (*fp)(opt_info *o) = q_call(o).fp;
	  for (s7_int i = start; i < stop; i += incr)
	    {
	      slot_set_value(ctr_slot, make_integer(sc, i));
	      fp(o);
	    }}
      else
	for (s7_int i = start; i < stop; i += incr)
	  {
	    slot_set_value(ctr_slot, make_integer(sc, i));
	    func(sc);
	  }
      sc->value = sc->T;
      sc->code = cdadr(code);
      sc->do_body_p = NULL;
      return(true);
    }
  if (func == opt_cell_any_nv)
    {
      opt_info *o = sc->opts[0];
      s7_pointer (*fp)(opt_info *o) = q_call(o).fp;
      if ((stepf == g_add_x1) && (is_t_integer(slot_value(ctr_slot))) &&
	  (endf == g_greater_2) && (is_t_integer(slot_value(end_slot))))
	{
	  const s7_int start = integer(slot_value(ctr_slot)), stop = integer(slot_value(end_slot));
	  if (fp == opt_cond_1b)
	    { /*  (do ((i 0 (+ i 1))) ((> i a)) (cond (i i))) ! */
	      s7_pointer (*test_fp)(opt_info *o) = q_func1_arg(o).q_temp(o1).fp; /* see opt_cond_1b test expr */
	      opt_info *test_o1 = q_func1_arg(o).o1;
	      opt_info *o2 = q_cond_val1(o).o1;
	      for (s7_int i = start; i <= stop; i++)
		{
		  slot_set_value(ctr_slot, make_integer(sc, i));
		  if (test_fp(test_o1) != sc->F) cond_value(o2);
		}}
	  else /* (do ((i 0 (+ i 1))) ((> i a)) (vector-set! v i 1)) */
	    for (s7_int i = start; i <= stop; i++)
	      {
		slot_set_value(ctr_slot, make_integer(sc, i));
		fp(o);
	      }}
      else /*  (do ((i 0 (+ i 1))) ((> i 10)) (display i)) */
	do {
	  fp(o);
	  set_car(sc->t2_1, slot_value(ctr_slot));
	  set_car(sc->t2_2, step_var);
	  slot_set_value(ctr_slot, stepf(sc, sc->t2_1));
	  set_car(sc->t2_1, slot_value(ctr_slot));
	  set_car(sc->t2_2, slot_value(end_slot));
	} while ((sc->value = endf(sc, sc->t2_1)) == sc->F);
    }
  else /* (do ((i 0 (+ i 1))) ((> i 3) i) (set! i (* i 10))) */
    do {
	func(sc);
	set_car(sc->t2_1, slot_value(ctr_slot));
	set_car(sc->t2_2, step_var);
	slot_set_value(ctr_slot, stepf(sc, sc->t2_1));
	set_car(sc->t2_1, slot_value(ctr_slot));
	set_car(sc->t2_2, slot_value(end_slot));
      } while ((sc->value = endf(sc, sc->t2_1)) == sc->F);
  sc->code = cdadr(code);
  sc->do_body_p = NULL;
  return(true);
}

static bool op_simple_do(s7_scheme *sc)
{
  /* body might not be safe in this case, but the step and end exprs are easy */
  const s7_pointer code = cdr(sc->code);
  const s7_pointer end = opt1_any(code);        /* caddr(caadr(code)) */
  const s7_pointer body = cddr(code);

  set_curlet(sc, make_let(sc, sc->curlet));
  sc->value = fx_call(sc, cdaar(code));
  let_set_dox_slot1(sc->curlet, add_slot_checked(sc, sc->curlet, caaar(code), sc->value));

  if (is_symbol(end))
    let_set_dox_slot2(sc->curlet, s7_t_slot(sc, end));
  else let_set_dox_slot2(sc->curlet, make_slot(sc, caaar(code), end));
  set_car(sc->t2_1, let_dox1_value(sc->curlet));
  set_car(sc->t2_2, let_dox2_value(sc->curlet));
  sc->value = fn_proc(caadr(code))(sc, sc->t2_1);
  if (is_true(sc, sc->value))
    {
      sc->code = cdadr(code);
      return(true);                       /* goto DO_END_CLAUSES */
    }
  if ((is_null(cdr(body))) &&             /* one expr in body */
      (is_pair(car(body))) &&             /*   and it is a pair */
      (is_symbol(cadr(opt2_pair(code)))) && /* caddr(caar(code)), caar=(i 0 (+ i 1)), caddr=(+ i 1), so this checks that stepf is reasonable? */
      (is_t_integer(caddr(opt2_pair(code)))) &&
      (op_simple_do_1(sc, cdr(sc->code))))
    return(true);                         /* goto DO_END_CLAUSES */

  push_stack_no_args(sc, OP_SIMPLE_DO_STEP, code);
  sc->code = body;
  return(false);                          /* goto BEGIN */
}

static bool op_simple_do_step(s7_scheme *sc)
{
  const s7_pointer ctr = let_dox_slot1(sc->curlet);
  s7_pointer end = let_dox_slot2(sc->curlet);
  const s7_pointer code = sc->code;
  const s7_pointer step = opt2_pair(code); /* caddr(caar(code)) */
  if (is_symbol(cadr(step)))
    {
      set_car(sc->t2_1, slot_value(ctr));
      set_car(sc->t2_2, caddr(step));
    }
  else /* is_symbol(caddr(step)) I think: (+ 1 x) vs (+ x 1) */
    {
      set_car(sc->t2_2, slot_value(ctr));
      set_car(sc->t2_1, cadr(step));
    }
  slot_set_value(ctr, fn_proc(step)(sc, sc->t2_1));
  set_car(sc->t2_1, slot_value(ctr));
  set_car(sc->t2_2, slot_value(end));
  end = cadr(code);
  sc->value = fn_proc(car(end))(sc, sc->t2_1);
  if (is_true(sc, sc->value))
    {
      sc->code = cdr(end);
      return(true);
    }
  push_stack_direct(sc, OP_SIMPLE_DO_STEP);
  sc->code = T_Pair(cddr(code));
  return(false);
}

static bool op_safe_do_step(s7_scheme *sc)
{
  const s7_int end = integer(let_dox2_value(sc->curlet));
  const s7_pointer slot = let_dox_slot1(sc->curlet);
  const s7_int step = integer(slot_value(slot)) + 1;
  slot_set_value(slot, make_integer(sc, step));
  if ((step == end) ||
      ((step > end) && (opt1_cfunc(caadr(sc->code)) == sc->geq_2)))
    {
      sc->value = sc->T;
      sc->code = cdadr(sc->code);
      return(true);
    }
  push_stack_direct(sc, OP_SAFE_DO_STEP);
  sc->code = T_Pair(opt2_pair(sc->code));
  return(false);
}

static bool op_safe_dotimes_step(s7_scheme *sc)
{
  const s7_pointer arg = slot_value(sc->args);
  numerator(arg)++;
  if (numerator(arg) == loop_end(sc->args))
    {
      sc->value = sc->T;
      sc->code = cdadr(sc->code);
      return(true);
    }
  push_stack_direct(sc, OP_SAFE_DOTIMES_STEP);
  sc->code = opt2_pair(sc->code); /* here we know the body has more than one form */
  push_stack_no_args(sc, sc->begin_op, T_Pair(cdr(sc->code)));
  sc->code = car(sc->code);
  return(false);
}

static bool op_safe_dotimes_step_o(s7_scheme *sc)
{
  const s7_pointer arg = slot_value(sc->args);
  numerator(arg)++;
  if (numerator(arg) == loop_end(sc->args))
    {
      sc->value = sc->T;
      sc->code = cdadr(sc->code);
      return(true); /* goto DO_END_CLAUSES */
    }
  push_stack_direct(sc, OP_SAFE_DOTIMES_STEP_O);
  sc->code = opt2_pair(sc->code);
  return(false); /* goto EVAL */
}

static /* inline */ bool op_dotimes_step_o(s7_scheme *sc) /* called once in eval, mat(10+6), num(7+1) */
{
  const s7_pointer ctr = let_dox_slot1(sc->curlet);
  s7_pointer end = let_dox2_value(sc->curlet);
  s7_pointer now = slot_value(ctr);
  const s7_pointer code = sc->code;
  const s7_pointer end_test = opt2_pair(code);

  if (is_t_integer(now))
    {
      slot_set_value(ctr, make_integer(sc, integer(now) + 1));
      now = slot_value(ctr);
      if (is_t_integer(end))
	{
	  if ((integer(now) == integer(end)) ||
	      ((integer(now) > integer(end)) && (opt1_cfunc(end_test) == sc->geq_2)))
	    {
	      sc->value = sc->T;
	      sc->code = cdadr(code);
	      return(true);
	    }}
      else
	{
	  set_car(sc->t2_1, now);
	  set_car(sc->t2_2, end);
	  end = cadr(code);
	  sc->value = fn_proc(car(end))(sc, sc->t2_1);
	  if (is_true(sc, sc->value))
	    {
	      sc->code = cdr(end);
	      return(true);
	    }}}
  else
    {
      slot_set_value(ctr, g_add_x1(sc, with_list_t1(sc, now)));
      /* (define (hi) (let ((x 0.0) (y 1.0)) (do ((i y (+ i 1))) ((= i 6)) (do ((i i (+ i 1))) ((>= i 7)) (set! x (+ x i)))) x)) */
      set_car(sc->t2_1, slot_value(ctr));
      set_car(sc->t2_2, end);
      end = cadr(code);
      sc->value = fn_proc(car(end))(sc, sc->t2_1);
      if (is_true(sc, sc->value))
	{
	  sc->code = cdr(end);
	  return(true);
	}}
  push_stack_direct(sc, OP_DOTIMES_STEP_O);
  sc->code = caddr(code);
  return(false);
}

static goto_t op_safe_dotimes(s7_scheme *sc)
{
  const s7_pointer form = sc->code;
  s7_pointer init_val;

  sc->code = cdr(sc->code);
  init_val = fx_call(sc, cdaar(sc->code));
  if (s7_is_integer(init_val))
    {
      const s7_pointer end_expr = caadr(sc->code);
      const s7_pointer code = sc->code;
      s7_pointer end_val = caddr(end_expr);
      if (is_symbol(end_val))
	end_val = lookup_checked(sc, end_val);

      if (s7_is_integer(end_val))
	{
	  sc->code = cddr(code);
	  set_curlet(sc, make_let(sc, sc->curlet));
	  sc->args = add_slot_checked(sc, sc->curlet, caaar(code), make_mutable_integer(sc, s7_integer_clamped_if_gmp(sc, init_val)));
	  set_loop_end(sc->args, s7_integer_clamped_if_gmp(sc, end_val));
	  set_has_loop_end(sc->args);  /* safe_dotimes step is by 1 */

	  /* (define (hi) (do ((i 1 (+ 1 i))) ((= i 1) i))) -- we need the let even if the loop is not evaluated */
	  /* safe_dotimes: (car(body) is known to be a pair here)
	   *   if 1-expr body look for syntactic case, if let(*) goto do_let, else opt_dotimes
	   *       if they are unhappy, goto safe_dotimes_step_o
	   *   else goto opt_dotimes then safe_dotimes_step_o
	   *   if multi-line body, check opt_dotimes, then safe_dotimes_step
	   */
	  if (s7_integer_clamped_if_gmp(sc, init_val) == s7_integer_clamped_if_gmp(sc, end_val))
	    {
	      sc->value = sc->T;
	      sc->code = cdadr(code);
	      return(goto_safe_do_end_clauses);
	    }
	  if ((is_null(cdr(sc->code))) && (is_pair(car(sc->code))))
	    {
	      sc->code = car(sc->code);
	      set_opt2_pair(code, sc->code); /* is_pair above */
	      if ((is_syntactic_pair(sc->code)) ||
		  (is_symbol_and_syntactic(car(sc->code))))
		{
		  if (!is_unsafe_do(code))
		    {
		      if (do_let_or_dotimes(sc, code, true))
			return(goto_safe_do_end_clauses);
		      set_unsafe_do(code);
		    }
		  push_stack(sc, OP_SAFE_DOTIMES_STEP_O, sc->args, code);
		  if (is_syntactic_pair(sc->code))
		    sc->cur_op = (opcode_t)optimize_op(sc->code);
		  else
		    {
		      sc->cur_op = (opcode_t)symbol_syntax_op_checked(sc->code);
		      pair_set_syntax_op(sc->code, sc->cur_op);
		    }
		  return(goto_top_no_pop);
		}
	      /* car not syntactic? */
	      if ((!is_unsafe_do(code)) &&
		  (opt_dotimes(sc, cddr(code), code, true)))
		return(goto_safe_do_end_clauses);
	      set_unsafe_do(code);

	      if (has_fx(cddr(code))) /* this almost never happens and the func case below is only in timing tests */
		{
		  const s7_int end = s7_integer_clamped_if_gmp(sc, end_val);
		  const s7_pointer body = cddr(code);
		  for (s7_pointer stepper = slot_value(sc->args); integer(stepper) < end; integer(stepper)++)
		    fx_call(sc, body);
		  sc->value = sc->T;
		  sc->code = cdadr(code);
		  return(goto_safe_do_end_clauses);
		}
	      push_stack(sc, OP_SAFE_DOTIMES_STEP_O, sc->args, code); /* arg is local step var slot, code is do form - do, sc->code is the body */
	      return(goto_eval);
	    }
	  /* multi-line body */
	  if ((!is_unsafe_do(code)) &&
	      (opt_dotimes(sc, sc->code, code, true)))
	    return(goto_safe_do_end_clauses);
	  set_unsafe_do(code);
	  set_opt2_pair(code, sc->code);
	  push_stack(sc, OP_SAFE_DOTIMES_STEP, sc->args, code);
	  return(goto_begin);
	}}
  pair_set_syntax_op(form, OP_SIMPLE_DO);
  sc->code = form;
  if (op_simple_do(sc)) return(goto_do_end_clauses);
  return(goto_begin);
}

static goto_t op_safe_do(s7_scheme *sc)
{
  /* body is safe, step = +1, end is = or >=, but stepper and end might be set (or at least indirectly exported) in the body:
   *    (let ((lst ())) (do ((i 0 (+ i 1))) ((= i 10)) (let ((j (min i 100))) (set! lst (cons j lst)))) lst)
   *  however, we're very restrictive about this in check_do and do_is_safe; even this is considered trouble:
   *    (let ((x 0)) (do ((i i (+ i 1))) ((= i 7)) (set! x (+ x i))) x)
   * but end might not be an integer -- need to catch this earlier.
   */
  const s7_pointer form = sc->code;
  s7_pointer end, init_val, end_val, code;

  /* inits, if not >= opt_dotimes else safe_do_step */
  sc->code = cdr(sc->code);
  code = sc->code;
  init_val = fx_call(sc, cdaar(code));
  end = opt1_any(code);  /* caddr(caadr(code)) */
  end_val = (is_symbol(end)) ? lookup_checked(sc, end) : end;

  if ((!s7_is_integer(init_val)) || (!s7_is_integer(end_val))) /* this almost never happens */
    {
      pair_set_syntax_op(form, OP_DO_UNCHECKED);
      return(goto_do_unchecked);
    }
  /* (let ((sum 0)) (define (hi) (do ((i 10 (+ i 1))) ((= i 10) i) (set! sum (+ sum i)))) (hi)) */
  set_curlet(sc, make_let(sc, sc->curlet));
  let_set_dox_slot1(sc->curlet, add_slot_checked(sc, sc->curlet, caaar(code), init_val)); /* define the step var -- might be needed in the end clauses */

  if ((s7_integer_clamped_if_gmp(sc, init_val) == s7_integer_clamped_if_gmp(sc, end_val)) ||
      ((s7_integer_clamped_if_gmp(sc, init_val) > s7_integer_clamped_if_gmp(sc, end_val)) &&
       (opt1_cfunc(caadr(code)) == sc->geq_2)))
    {
      sc->value = sc->T;
      sc->code = cdadr(code);
      return(goto_safe_do_end_clauses);
    }

  if (is_symbol(end))
    let_set_dox_slot2(sc->curlet, s7_t_slot(sc, end));
  else let_set_dox_slot2(sc->curlet, make_slot(sc, caaar(code), end));
  sc->args = let_dox_slot2(sc->curlet);  /* the various safe steps assume sc->args is the end slot */
  {
    const s7_pointer step_slot = let_dox_slot1(sc->curlet);
    slot_set_value(step_slot, make_mutable_integer(sc, integer(slot_value(step_slot))));
    set_loop_end(step_slot, s7_integer_clamped_if_gmp(sc, end_val));
    set_has_loop_end(step_slot);
  }

  if (!is_unsafe_do(sc->code))
    {
      s7_pointer old_let = sc->curlet;
      sc->temp7 = old_let;
      if (opt_dotimes(sc, cddr(sc->code), sc->code, false))
	{
	  sc->temp7 = sc->unused;
	  return(goto_safe_do_end_clauses);
	}
      set_curlet(sc, old_let);  /* apparently s7_optimize can step on sc->curlet? */
      sc->temp7 = sc->unused;
    }

  if (is_null(cdddr(sc->code))) /* (do ((k 0 (+ k 1))) ((= k 2)) (set! sum (+ sum 1))) */
    {
      const s7_pointer body = caddr(sc->code);
      if ((car(body) == sc->set_symbol) &&
	  (is_pair(cdr(body))) &&
	  (is_symbol(cadr(body))) &&
	  (is_pair(cddr(body))) &&
	  (has_fx(cddr(body))) &&
	  (is_null(cdddr(body))))                   /* so we're (set! symbol (fxable-expr...)) */
	{
	  const s7_pointer step_slot = let_dox_slot1(sc->curlet);
	  if (slot_symbol(step_slot) != cadr(body)) /* we're not setting the stepper */
	    {
	      const s7_int endi = integer(let_dox2_value(sc->curlet));
	      const s7_pointer fx_p = cddr(body);
	      const s7_pointer val_slot = s7_t_slot(sc, cadr(body));
	      s7_int step = integer(slot_value(step_slot));
	      const s7_pointer step_val = slot_value(step_slot);

	      clear_mutable_integer(step_val);
	      do {
		slot_set_value(val_slot, fx_call(sc, fx_p));
		slot_set_value(step_slot, make_integer(sc, step = integer(slot_value(step_slot)) + 1));
	      } while (step != endi);               /* geq not needed here -- we're leq endi and stepping by +1 all ints */

	      sc->value = sc->T;
	      sc->code = cdadr(code);
	      return(goto_safe_do_end_clauses);
	    }}}
  clear_mutable_number(slot_value(let_dox_slot1(sc->curlet)));
  sc->code = cddr(code);
  set_unsafe_do(sc->code);
  set_opt2_pair(code, sc->code);
  push_stack_no_args(sc, OP_SAFE_DO_STEP, code);  /* (do ((i 0 (+ i 1))) ((= i 2)) (set! (str i) #\a)) */
  return(goto_begin);
}

static goto_t op_dotimes_p(s7_scheme *sc)
{
  const s7_pointer code = cdr(sc->code);
  s7_pointer end_val, slot, old_let;
  const s7_pointer end = opt1_any(code); /* caddr(opt2_pair(code)) */
  /* (do ... (set! args ...)) -- one line, syntactic */
  const s7_pointer init_val = fx_call(sc, cdaar(code));
  sc->value = init_val;
  set_opt2_pair(code, caadr(code));
  if (is_symbol(end))
    {
      slot = s7_t_slot(sc, end);
      end_val = slot_value(slot);
    }
  else
    {
      slot = make_slot(sc, make_symbol(sc, "___end___", 9), end); /* name is ignored, but needs to be > 8 chars for gcc's benefit (version 10.2.1)! */
      end_val = end;
    }
  if ((!s7_is_integer(init_val)) || (!s7_is_integer(end_val)))
    {
      pair_set_syntax_op(sc->code, OP_DO_UNCHECKED);
      sc->code = cdr(sc->code);
      return(goto_do_unchecked);
    }
  old_let = sc->curlet;
  set_curlet(sc, make_let(sc, sc->curlet));
  let_set_dox_slot1(sc->curlet, add_slot_checked(sc, sc->curlet, caaar(code), init_val));
  let_set_dox_slot2(sc->curlet, slot);

  set_car(sc->t2_1, let_dox1_value(sc->curlet));
  set_car(sc->t2_2, let_dox2_value(sc->curlet));
  if (is_true(sc, sc->value = fn_proc(caadr(code))(sc, sc->t2_1)))
    {
      sc->code = cdadr(code);
      return(goto_do_end_clauses);
    }
  if ((!is_unsafe_do(code)) &&
      (opt1_cfunc(caadr(code)) != sc->geq_2))
    {
      const s7_pointer old_args = sc->args;
      const s7_pointer old_init = let_dox1_value(sc->curlet);
      sc->args = T_Slt(let_dox_slot1(sc->curlet));  /* used in opt_dotimes */
      slot_set_value(sc->args, make_mutable_integer(sc, integer(let_dox1_value(sc->curlet))));
      set_loop_end(sc->args, integer(let_dox2_value(sc->curlet)));
      set_has_loop_end(sc->args);                  /* dotimes step is by 1 */
      sc->code = cdr(sc->code);
      if (do_let_or_dotimes(sc, code, false))
	return(goto_do_end_clauses);               /* not safe_do here */
      slot_set_value(sc->args, old_init);
      set_curlet(sc, old_let);
      sc->args = old_args;
      set_unsafe_do(code);
      return(goto_do_unchecked);
    }
  push_stack_no_args(sc, OP_DOTIMES_STEP_O, code);
  sc->code = caddr(code);
  return(goto_eval);
}

static bool op_do_init_1(s7_scheme *sc)
{
  /* initially from do_unchecked, sc->args=(), sc->value=sc->code, sc->code=vars */
  while (true)  /* at start, first value is the loop (for GC protection?), returning sc->value is the next value */
    {
      s7_pointer init;
      sc->args = cons(sc, sc->value, sc->args);    /* code will be last element (first after reverse) */
      if (!is_pair(sc->code)) break;
      /* here sc->code is a list like: ((i 0 (+ i 1)) ...) so cadar gets the init value */
      init = cdar(sc->code);
      if (has_fx(init))
	sc->value = fx_call(sc, init);
      else
	{
	  init = car(init);
	  if (is_pair(init))
	    {
	      push_stack(sc, OP_DO_INIT, sc->args, cdr(sc->code));  /* OP_DO_INIT only used here */
	      sc->code = init;
	      return(true); /* goto EVAL */
	    }
	  sc->value = (is_symbol(init)) ? lookup_checked(sc, init) : init;
	}
      sc->code = cdr(sc->code);
    }
  /* all the initial values are now in the args list */
  sc->args = proper_list_reverse_in_place(sc, sc->args);
  sc->code = car(sc->args);                       /* saved at the start */
  sc->args = cdr(sc->args);                       /* init values */
  set_curlet(sc, make_let(sc, T_Let(sc->curlet)));

  /* run through sc->code and sc->args adding '( caar(car(code)) . car(args) ) to sc->curlet */
  sc->value = sc->nil;
  for (s7_pointer vars = car(sc->code), inits = sc->args; is_not_null(inits); vars = cdr(vars), inits = cdr(inits))
    {
      const s7_pointer slot = add_slot_unchecked_with_id(sc, sc->curlet, caar(vars), car_unchecked(inits));
      if (is_pair(cddar(vars)))                   /* else no incr expr, so ignore it henceforth */
	{
	  slot_set_expression(slot, cddar(vars));
	  sc->value = cons_unchecked(sc, slot, sc->value);
	}}
  sc->args = cons(sc, sc->value = proper_list_reverse_in_place(sc, sc->value), cadr(sc->code));
  sc->code = cddr(sc->code);
  return(false); /* fall through */
}

static bool op_do_init(s7_scheme *sc) /* looping through inits via eval */
{
  if (is_multiple_value(sc->value))               /* (do ((i (values 1 2)))...) */
    error_nr(sc, sc->wrong_type_arg_symbol,
	     set_elist_2(sc, wrap_string(sc, "do: variable initial value can't be ~S", 38),
			     set_ulist_1(sc, sc->values_symbol, sc->value)));
  return(!op_do_init_1(sc));
}

static void op_do_unchecked(s7_scheme *sc)
{
  gc_protect_via_stack(sc, sc->code);
  sc->code = cdr(sc->code);
}

static bool do_unchecked(s7_scheme *sc)
{
  if (is_null(car(sc->code)))                     /* (do () ...) -- (let ((i 0)) (do () ((= i 1)) (set! i 1))) */
    {
      set_curlet(sc, make_let(sc, sc->curlet));
      sc->args = cons_unchecked(sc, sc->nil, cadr(sc->code));
      sc->code = cddr(sc->code);
      return(false);
    }
  /* eval each init value, then set up the new let (like let, not let*) */
  sc->args = sc->nil;                             /* the evaluated var-data */
  sc->value = sc->code;                           /* protect it */
  sc->code = car(sc->code);                       /* the vars */
  return(op_do_init_1(sc));
}

static bool op_do_end(s7_scheme *sc)
{
  if (is_pair(cdr(sc->args)))
    {
      if (!has_fx(cdr(sc->args)))
	{
	  push_stack_direct(sc, OP_DO_END1);
	  sc->code = cadr(sc->args);              /* evaluate the end expr */
	  return(true);
	}
      sc->value = fx_call(sc, cdr(sc->args));
    }
  else sc->value = sc->F;                         /* goto "if (is_pair(sc->code))..." below */
  return(false);
}

static goto_t op_do_end_false(s7_scheme *sc)
{
  if (!is_pair(sc->code))
    return((is_null(car(sc->args))) ?             /* no steppers */ goto_do_end : fall_through);
  if (is_null(car(sc->args)))
    push_stack_direct(sc, OP_DO_END);
  else push_stack_direct(sc, OP_DO_STEP);
  return(goto_begin);
}

static goto_t op_do_end_true(s7_scheme *sc)
{
  /* we're done -- deal with result exprs, if there isn't an end test, there also isn't a result (they're in the same list)
   * multiple-value end-test result is ok
   */
  sc->code = T_Lst(cddr(sc->args));      /* result expr (a list -- implicit begin) */
  sc->args = sc->nil;
  if (is_null(sc->code))
    {
      if (is_multiple_value(sc->value))  /* (define (f) (+ 1 (do ((i 2 (+ i 1))) ((values i (+ i 1)))))) -> 6 */
	sc->value = splice_in_values(sc, multiple_value(sc->value));
      /* similarly, if the result is a multiple value: (define (f) (+ 1 (do ((i 2 (+ i 1))) ((= i 3) (values i (+ i 1)))))) -> 8 */
      return(goto_start);
    }
  /* might be => here as in cond and case */
  if (is_null(cdr(sc->code)))
    {
      if (has_fx(sc->code))
	{
	  sc->value = fx_call(sc, sc->code);
	  return(goto_start);
	}
      sc->code = car(sc->code);
      return(goto_eval);
    }
  if (is_undefined_feed_to(sc, car(sc->code)))
    return(goto_feed_to);
  push_stack_no_args(sc, sc->begin_op, cdr(sc->code));
  sc->code = car(sc->code);
  return(goto_eval);
}


/* -------------------------------- apply functions -------------------------------- */
































static bool op_f_np_1(s7_scheme *sc)
{
  s7_pointer slot = gc_protected1(sc);
  if (is_multiple_value(sc->value))
    {
      s7_pointer p, last_slot = slot;
      for (p = sc->value; (is_pair(p)) && (is_not_slot_end(slot)); p = cdr(p), last_slot = slot, slot = next_slot(slot))
	if (is_rest_slot(slot))
	  {
	    if (slot_value(slot) == sc->undefined)
	      slot_set_value(slot, copy_proper_list(sc, p));
	    else slot_set_value(slot, pair_append(sc, slot_value(slot), copy_proper_list(sc, p)));
	    p = sc->nil;
	    break;
	  }
	else slot_set_value(slot, car(p));
      if (is_pair(p))
	error_nr(sc, sc->wrong_number_of_args_symbol,
		 set_elist_3(sc, wrap_string(sc, "not enough arguments: ((lambda ~S ...)~{~^ ~S~})", 48),
			     cadar(sc->code), cdr(sc->code)));
      slot = last_slot; /* snd-test 22 grani */
    }
  else /* not mv */
    if (!is_rest_slot(slot))
      slot_set_value(slot, sc->value);
    else
      if (slot_value(slot) == sc->undefined)
	slot_set_value(slot, list_1(sc, sc->value));
      else slot_set_value(slot, pair_append(sc, slot_value(slot), list_1(sc, sc->value)));
  {
    const s7_pointer arg = gc_protected2(sc);
    if (is_pair(arg))
      {
	if ((!is_not_slot_end(next_slot(slot))) && (!is_rest_slot(slot)))
	  error_nr(sc, sc->wrong_number_of_args_symbol,
		   set_elist_3(sc, wrap_string(sc, "too many arguments: ((lambda ~S ...)~{~^ ~S~})", 46),
			       cadar(sc->code), cdr(sc->code)));
	set_gc_protected1(sc, (is_rest_slot(slot)) ? slot : next_slot(slot));
	set_gc_protected2(sc, cdr(arg));
	push_stack_direct(sc, OP_F_NP_1); /* sc->args=e, sc->code from start */
	sc->code = car(arg);
	return(true);
      }}
  if (is_not_slot_end(next_slot(slot)))
    {
      if (!is_rest_slot(next_slot(slot)))
	error_nr(sc, sc->wrong_number_of_args_symbol,
		 set_elist_3(sc, wrap_string(sc, "not enough arguments: ((lambda ~S ...)~{~^ ~S~})", 48),
			     cadar(sc->code), cdr(sc->code)));
      if (slot_value(next_slot(slot)) == sc->undefined)
	slot_set_value(next_slot(slot), sc->nil);
    }
  {
    s7_pointer let = sc->args;
    let_set_id(let, ++sc->let_number);
    set_curlet(sc, let);
    update_symbol_ids(sc, let);
  }
  sc->code = cddar(sc->code);
  unstack_gc_protect(sc);
  return(false);
}

static void op_lambda_star(s7_scheme *sc)
{
  check_lambda_star(sc);
  if (!is_pair(car(sc->code)))
    sc->value = make_closure(sc, car(sc->code), cdr(sc->code),
			     (is_symbol(car(sc->code))) ? (T_CLOSURE | T_COPY_ARGS) : T_CLOSURE,
			     CLOSURE_ARITY_NOT_SET);
  else sc->value = make_closure(sc, car(sc->code), cdr(sc->code),
				(!arglist_has_rest(sc, car(sc->code))) ? T_CLOSURE_STAR : (T_CLOSURE_STAR | T_COPY_ARGS),
				CLOSURE_ARITY_NOT_SET);
}

static void op_lambda_star_unchecked(s7_scheme *sc)
{
  s7_pointer code = cdr(sc->code);
  if (!is_pair(car(code)))
    sc->value = make_closure(sc, car(code), cdr(code),
			     (is_symbol(car(code))) ? (T_CLOSURE | T_COPY_ARGS) : T_CLOSURE,
			     CLOSURE_ARITY_NOT_SET);
  else sc->value = make_closure(sc, car(code), cdr(code),
				(!arglist_has_rest(sc, car(code))) ? T_CLOSURE_STAR : (T_CLOSURE_STAR | T_COPY_ARGS),
				CLOSURE_ARITY_NOT_SET);
}

static s7_pointer star_set(s7_scheme *sc, s7_pointer slot, s7_pointer val, bool check_rest)
{
  if (is_checked_slot(slot))
    error_nr(sc, sc->wrong_type_arg_symbol,
	     set_elist_3(sc, parameter_set_twice_string, slot_symbol(slot), sc->args));
  if ((check_rest) && (is_rest_slot(slot)))
    error_nr(sc, sc->wrong_type_arg_symbol,
	     set_elist_3(sc, wrap_string(sc, "can't set rest argument ~S to ~S via keyword", 44), slot_symbol(slot), val));
  set_checked_slot(slot);
  slot_set_value(slot, val);
  return(val);
}

static s7_pointer lambda_star_argument_set_value(s7_scheme *sc, const s7_pointer sym, s7_pointer val, s7_pointer slot, bool check_rest)
{
  if (val == sc->no_value) val = sc->unspecified;
  if (sym == slot_symbol(slot))
    return(star_set(sc, slot, val, check_rest));
  for (s7_pointer slot1 = let_slots(sc->curlet) /* presumably the arglist */; is_not_slot_end(slot1); slot1 = next_slot(slot1))
    if (slot_symbol(slot1) == sym)
      return(star_set(sc, slot1, val, check_rest));
  return(sc->no_value);
}

static s7_pointer lambda_star_set_args(s7_scheme *sc)
{
  s7_pointer arg_vals = sc->args, rest_key = sc->nil;
  const s7_pointer code = sc->code, args = sc->args;
  s7_pointer slot = let_slots(sc->curlet);
  s7_pointer pars = closure_pars(code);
  const bool allow_other_keys = ((is_pair(pars)) && (allows_other_keys(pars)));

  while ((is_pair(pars)) && (is_pair(arg_vals)))
    {
      if (car(pars) == sc->rest_keyword)           /* the rest arg: a default is not allowed here (see check_lambda_star_args) */
	{
	  /* next arg is bound to trailing args from this point as a list */
	  pars = cdr(pars);
	  if ((is_symbol_and_keyword(car(arg_vals))) &&
	      (is_pair(cdr(arg_vals))) &&
	      (keyword_symbol(car(arg_vals)) == car(pars)))
	    error_nr(sc, sc->wrong_type_arg_symbol,
		     set_elist_3(sc, wrap_string(sc, "can't set rest argument ~S to ~S via keyword", 44),
				 car(pars), cadr(arg_vals)));
	  lambda_star_argument_set_value(sc, car(pars), (in_heap(arg_vals)) ? arg_vals : copy_proper_list(sc, arg_vals), slot, false); /* sym5 :rest bug */
	  rest_key = sc->rest_keyword;
	  arg_vals = cdr(arg_vals);
	  pars = cdr(pars);
	  slot = next_slot(slot);
	}
      else
	{
	  const s7_pointer arg_val = car(arg_vals);
	  if (is_symbol_and_keyword(arg_val))
	    {
	      if (!is_pair(cdr(arg_vals)))
		{
		  if (!sc->accept_all_keyword_arguments)
		    error_nr(sc, sc->wrong_type_arg_symbol,
			     set_elist_4(sc, keyword_value_missing_string, closure_name(sc, code), arg_vals, args));
		  slot_set_value(slot, arg_val);
		  set_checked_slot(slot);
		  arg_vals = cdr(arg_vals);
		}
	      else
		{
		  const s7_pointer sym = keyword_symbol(arg_val);
		  if (lambda_star_argument_set_value(sc, sym, cadr(arg_vals), slot, true) == sc->no_value)
		    {
		      /* if default value is a key, go ahead and use this value. (define* (f (a :b)) a) (f :c), this has become much trickier than I anticipated... */
		      if (allow_other_keys)
			/* in CL: (defun hi (&key (a 1) &allow-other-keys) a) (hi :b :a :a 3) -> 3
			 * in s7: (define* (hi (a 1) :allow-other-keys) a)    (hi :b :a :a 3) -> 3
			 */
			arg_vals = cddr(arg_vals);
		      else
			{
			  if (!sc->accept_all_keyword_arguments)
			    error_nr(sc, sc->wrong_type_arg_symbol,
				     set_elist_4(sc, wrap_string(sc, "~A: unknown key: ~S in ~S", 25), closure_name(sc, code), arg_vals, args));
			  slot_set_value(slot, arg_val);
			  set_checked_slot(slot);
			  arg_vals = cdr(arg_vals);
			  pars = cdr(pars);
			  slot = next_slot(slot);
			}
		      continue;
		    }
		  arg_vals = cddr(arg_vals);
		}
	      slot = next_slot(slot);
	    }
	  else /* not a key/value pair */
	    {
	      if (is_checked_slot(slot))
		error_nr(sc, sc->wrong_type_arg_symbol, set_elist_3(sc, parameter_set_twice_string, slot_symbol(slot), sc->args));
	      set_checked_slot(slot);
	      slot_set_value(slot, car(arg_vals));
	      slot = next_slot(slot);
	      arg_vals = cdr(arg_vals);
	    }
	  pars = cdr(pars);
	}}
  /* (let () (define* (hi (a 1) :allow-other-keys) a) (hi :a 2 32)) -> 'error */
  /* (let () (define* (f (a :b)) a) (list (f) (f 1) (f :c) (f :a :c) (f :a 1) (f))) -> 'error */

  /* check for trailing args with no :rest arg */
  if (is_not_null(arg_vals))
    {
      if ((is_not_null(pars)) ||
	  (rest_key == sc->rest_keyword))
	{
	  if (is_symbol(pars))
	    {
	      if ((is_symbol_and_keyword(car(arg_vals))) &&
		  (is_pair(cdr(arg_vals))) &&
		  (keyword_symbol(car(arg_vals)) == pars))
		error_nr(sc, sc->wrong_type_arg_symbol,
			 set_elist_3(sc, wrap_string(sc, "can't set rest argument ~S to ~S via keyword", 44), pars, cadr(arg_vals)));
	      slot_set_value(slot, (in_heap(arg_vals)) ? arg_vals : copy_proper_list(sc, arg_vals)); /* sym5 :rest bug */
	    }}
      else
	{
	  if (!allow_other_keys)                                 /* ((lambda* (a) a) :a 1 2) */
	    error_nr(sc, sc->wrong_number_of_args_symbol,
		     set_elist_4(sc, wrap_string(sc, "too many arguments: (~S ~S ...)~{~^ ~S~})", 41),
				 (is_closure_star(code)) ? sc->lambda_star_symbol : ((is_bacro_star(sc->code)) ? sc->bacro_star_symbol : sc->macro_star_symbol),
				 closure_pars(code), args));
	  /* check trailing args for repeated keys or keys with no values or values with no keys */
	  while (is_pair(arg_vals))
	    {
	      if ((!is_symbol_and_keyword(car(arg_vals))) ||     /* ((lambda* (a :allow-other-keys) a) :a 1 :b 2 3) */
		  (!is_pair(cdr(arg_vals))))                     /* ((lambda* (a :allow-other-keys) a) :a 1 :b) */
		error_nr(sc, sc->wrong_type_arg_symbol,
			 set_elist_3(sc, wrap_string(sc, "~A: not a key/value pair: ~S", 28), closure_name(sc, code), arg_vals));
	      slot = symbol_to_local_slot(sc, keyword_symbol(car(arg_vals)), sc->curlet);
	      if ((is_slot(slot)) &&
		  (is_checked_slot(slot)))
		error_nr(sc, sc->wrong_type_arg_symbol,
			 set_elist_3(sc, parameter_set_twice_string, slot_symbol(slot), sc->args));
	      arg_vals = cddr(arg_vals);
	    }}}
  return(sc->nil);
}

static inline bool lambda_star_default(s7_scheme *sc)
{
  for (s7_pointer slot = sc->args; is_not_slot_end(slot); slot = next_slot(slot))
    {
      if ((slot_value(slot) == sc->undefined) &&    /* trouble: (lambda* ((e #<undefined>))...) */
	  (slot_has_expression(slot)) &&            /* if default val is not a pair or a symbol, this is false */
	  (!is_checked_slot(slot)))
	{
	  const s7_pointer val = slot_expression(slot);
	  if (is_symbol(val))
	    {
	      slot_set_value(slot, lookup_checked(sc, val));
	      if (slot_value(slot) == sc->undefined)
		{
		  /* the current environment here contains the function parameters which defaulted to #<undefined>
		   *   (or maybe #<unused>?) earlier in apply_*_closure_star_1, so (define (f f) (define* (f (f f)) f) (f)) (f 0)
		   *   looks for the default f, finds itself currently undefined, and raises an error! So, before
		   *   claiming it is unbound, we need to check outlet as well. But in the case above, the inner
		   *   define* shadows the caller's parameter before checking the default arg values, so the default f
		   *   refers to the define* -- I'm not sure this is a bug.  It means that (define* (f (a f)) a)
		   *   returns f: (equal? f (f)) -> #t, so any outer f needs an extra let and endless outlets:
		   *   (let ((f 3)) (let () (define* (f (a ((outlet (outlet (outlet (curlet)))) 'f))) a) (f))) -> 3
		   *   We want the shadowing once the define* is done, so the current mess is simplest.
		   */
		  slot_set_value(slot, s7_symbol_local_value(sc, val, let_outlet(sc->curlet)));
		  if (slot_value(slot) == sc->undefined)
		    syntax_error_nr(sc, "lambda* defaults: ~A is unbound", 31, slot_symbol(slot));
		}}
	  else
	    if (!is_pair(val))
	      slot_set_value(slot, val);
	    else
	      if (is_quote(sc, car(val)))
		{
		  if ((!is_pair(cdr(val))) ||      /* (lambda* ((a (quote))) a) or (lambda* ((a (quote 1 1))) a) etc */
		      (is_pair(cddr(val))))
		    syntax_error_nr(sc, "lambda* default: ~A is messed up", 32, val);
		  slot_set_value(slot, cadr(val));
		}
	      else
		{
		  push_stack(sc, OP_LAMBDA_STAR_DEFAULT, slot, sc->code);
		  sc->code = val;
		  return(true); /* goto eval */
		}}}
  return(false); /* goto BEGIN */
}

static bool op_lambda_star_default(s7_scheme *sc)
{
  /* sc->args is the current let slots position, sc->value is the default expression's value */
  if (is_multiple_value(sc->value))
    syntax_error_nr(sc, "lambda*: argument default value can't be ~S", 43, set_ulist_1(sc, sc->values_symbol, sc->value));
  slot_set_value(sc->args, sc->value);
  sc->args = next_slot(sc->args);
  if (lambda_star_default(sc)) return(true);
  pop_stack_no_op(sc);
  sc->code = T_Pair(closure_body(sc->code));
  return(false); /* goto BEGIN */
}

static inline bool set_star_args(s7_scheme *sc, s7_pointer top)
{
  lambda_star_set_args(sc);                     /* load up current arg vals */
  sc->args = top;
  if (is_slot(sc->args))
    {
      /* get default values, which may involve evaluation -- see also OP_LAMBDA_STAR_DEFAULT  */
      push_stack_direct(sc, OP_GC_PROTECT);
      if (lambda_star_default(sc)) return(true); /* else fall_through */
      pop_stack_no_op(sc);              /* get original args and code back */
    }
  sc->code = closure_body(sc->code);
  return(false); /* goto BEGIN */
}

static inline bool apply_safe_closure_star_1(s7_scheme *sc)  /* -------- define* (lambda*) -------- */
{
  /* slots are in "reverse order" -- in the same order as the args, despite let printout (which reverses the order!) */
  set_curlet(sc, closure_let(sc->code));
  if (has_no_defaults(sc->code))
    {
      for (s7_pointer slot = let_slots(sc->curlet); is_not_slot_end(slot); slot = next_slot(slot))
	{
	  clear_checked_slot(slot);
	  slot_set_value(slot, sc->F);
	}
      if (!is_null(sc->args))
	lambda_star_set_args(sc);                     /* load up current arg vals */
      sc->code = closure_body(sc->code);
      return(false); /* goto BEGIN */
    }
  for (s7_pointer slot = let_slots(sc->curlet); is_not_slot_end(slot); slot = next_slot(slot))
    {
      clear_checked_slot(slot);
      slot_set_value(slot, (slot_defaults(slot)) ? sc->undefined : slot_expression(slot));
    }
  return(set_star_args(sc, slot_pending_value(let_slots(sc->curlet))));
}

static bool apply_unsafe_closure_star_1(s7_scheme *sc)
{
  s7_pointer pars, top = sc->nil;
  for (pars = closure_pars(sc->code); is_pair(pars); pars = cdr(pars))
    {
      const s7_pointer par = car(pars);
      if (is_pair(par))           /* parameter has a default value */
	{
	  s7_pointer slot;
	  const s7_pointer val = cadr(par);
	  if ((!is_pair(val)) &&
	      (!is_symbol(val)))
	    slot = add_slot_checked(sc, sc->curlet, car(par), val);
	  else
	    {
	      add_slot(sc, sc->curlet, car(par), sc->undefined);
	      slot = let_slots(sc->curlet);
	      slot_set_expression(slot, val);
	    }
	  if (is_null(top))
	    top = slot;
	}
      else
	if (!is_keyword(par))
	  add_slot_checked(sc, sc->curlet, par, sc->F); /* checked tlimit */
	else
	  if (par == sc->rest_keyword) /* else it's :allow-other-keys? */
	    {
	      set_is_rest_slot(add_slot_checked(sc, sc->curlet, cadr(pars), sc->nil));
	      pars = cdr(pars);
	    }}
  if (is_symbol(pars))
    set_is_rest_slot(add_slot_checked(sc, sc->curlet, pars, sc->nil));     /* set up rest arg */
  let_set_slots(sc->curlet, reverse_slots(let_slots(sc->curlet)));
  return(set_star_args(sc, top));
}

static void apply_macro_star_1(s7_scheme *sc)
{
  /* here the defaults (if any) are not evalled, and there is not an existing let */
  s7_pointer pars;
  for (pars = closure_pars(sc->code); is_pair(pars); pars = cdr(pars))
    {
      const s7_pointer par = car(pars);
      if (is_pair(par))
	add_slot_checked(sc, sc->curlet, car(par), cadr(par));
      else
	if (!is_keyword(par))
	  add_slot_checked(sc, sc->curlet, par, sc->F);
	else
	  if (par == sc->rest_keyword)
	    {
	      set_is_rest_slot(add_slot_checked(sc, sc->curlet, cadr(pars), sc->nil));
	      pars = cdr(pars);
	    }}
  if (is_symbol(pars))
    set_is_rest_slot(add_slot_checked(sc, sc->curlet, pars, sc->nil));
  let_set_slots(sc->curlet, reverse_slots(let_slots(sc->curlet)));
  lambda_star_set_args(sc);
  sc->code = T_Pair(closure_body(sc->code));
}

static void clear_absolutely_all_optimizations(s7_pointer p)
{
  if ((is_pair(p)) && (!is_matched_pair(p)))
    {
      clear_has_fx(p);
      clear_optimized(p);
      clear_optimize_op(p);
      set_match_pair(p);
      clear_absolutely_all_optimizations(cdr(p));
      clear_absolutely_all_optimizations(car(p));
    }
}

static void clear_matches(s7_pointer p)
{
  if ((is_pair(p)) && (is_matched_pair(p)))
    {
      clear_match_pair(p);
      clear_matches(car(p));
      clear_matches(cdr(p));
    }
}

static void apply_macro(s7_scheme *sc)  /* this is not from the reader, so treat expansions here as normal macros */
{
  check_stack_size(sc);
  if (closure_arity_to_int(sc, sc->code) < 0)
    {
      clear_absolutely_all_optimizations(sc->args); /* desperation... */
      clear_matches(sc->args);
    }
  push_stack_op_let(sc, OP_EVAL_MACRO);
  set_curlet(sc, inline_make_let(sc, closure_let(sc->code))); /* closure_let -> sc->curlet, sc->code is the macro */
  transfer_macro_info(sc, sc->code);
}

static void apply_bacro(s7_scheme *sc)
{
  check_stack_size(sc);
  push_stack_op_let(sc, OP_EVAL_MACRO);
  set_curlet(sc, make_let(sc, sc->curlet)); /* like let* -- we'll be adding macro args, so might as well sequester things here */
  transfer_macro_info(sc, sc->code);
}

static void apply_macro_star(s7_scheme *sc)
{
  check_stack_size(sc);
  push_stack_op_let(sc, OP_EVAL_MACRO);
  set_curlet(sc, make_let(sc, closure_let(sc->code)));
  transfer_macro_info(sc, sc->code);
  apply_macro_star_1(sc);
}

static void apply_bacro_star(s7_scheme *sc)
{
  check_stack_size(sc);
  push_stack_op_let(sc, OP_EVAL_MACRO);
  set_curlet(sc, make_let(sc, sc->curlet));
  transfer_macro_info(sc, sc->code);
  apply_macro_star_1(sc);
}

static void apply_closure(s7_scheme *sc)
{
  /* we can get safe_closures here, but can't easily determine whether we have the expected saved funclet */
  check_stack_size(sc);
  set_curlet(sc, inline_make_let(sc, closure_let(sc->code)));
}

static bool apply_closure_star(s7_scheme *sc)
{
  if (is_safe_closure(sc->code))
    return(apply_safe_closure_star_1(sc));
  check_stack_size(sc);
  set_curlet(sc, make_let(sc, closure_let(sc->code)));
  return(apply_unsafe_closure_star_1(sc));
}

static inline s7_pointer op_safe_closure_star_a1(s7_scheme *sc, s7_pointer code) /* called in eval and below, tlamb */
{
  const s7_pointer func = opt1_lambda(code);
  const s7_pointer val = fx_call(sc, cdr(code));
  if ((is_symbol_and_keyword(val)) &&
      (!sc->accept_all_keyword_arguments))
    error_nr(sc, sc->wrong_type_arg_symbol, set_elist_4(sc, keyword_value_missing_string, closure_name(sc, func), val, sc->args));
  set_curlet(sc, update_let_with_slot(sc, closure_let(func), val));
  sc->code = T_Pair(closure_body(func));
  return(func);
}

static void op_safe_closure_star_a(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer func = op_safe_closure_star_a1(sc, code);
  s7_pointer p = cdr(closure_pars(func));
  if (is_pair(p))
    for (s7_pointer slot = next_slot(let_slots(closure_let(func))); is_pair(p); p = cdr(p), slot = next_slot(slot))
      {
	if (is_pair(car(p)))
	  {
	    s7_pointer defval = cadar(p);
	    slot_set_value(slot, (is_pair(defval)) ? cadr(defval) : defval);
	  }
	else slot_set_value(slot, sc->F);
	symbol_set_local_slot(slot_symbol(slot), let_id(sc->curlet), slot);
      }
}

static void op_safe_closure_star_ka(s7_scheme *sc, s7_pointer code) /* two args, but k=arg key, key has been checked. no trailing pars */
{
  const s7_pointer func = opt1_lambda(code);
  set_curlet(sc, update_let_with_slot(sc, closure_let(func), fx_call(sc, cddr(code))));
  sc->code = T_Pair(closure_body(func));
}

static void op_safe_closure_star_aa(s7_scheme *sc, s7_pointer code)
{
  /* here closure_arity == 2 and we have 2 args and those args' defaults are simple (no eval or lookup needed) */
  const s7_pointer func = opt1_lambda(code);
  s7_pointer arg2, arg1 = fx_call(sc, cdr(code));
  sc->w = arg1; /* weak GC protection */
  arg2 = fx_call(sc, cddr(code));

  if (is_symbol_and_keyword(arg1))
    {
      if (keyword_symbol(arg1) == slot_symbol(let_slots(closure_let(func))))
	{
	  arg1 = arg2;
	  arg2 = cadr(closure_pars(func));
	  if (is_pair(arg2)) arg2 = (is_pair(cadr(arg2))) ? cadadr(arg2) : cadr(arg2); else arg2 = sc->F;
	}
      else
	if (keyword_symbol(arg1) == slot_symbol(next_slot(let_slots(closure_let(func)))))
	  {
	    arg1 = car(closure_pars(func));
	    if (is_pair(arg1)) arg1 = (is_pair(cadr(arg1))) ? cadadr(arg1) : cadr(arg1); else arg1 = sc->F;
	  }
	else
	  if (!sc->accept_all_keyword_arguments)
	    error_nr(sc, sc->wrong_type_arg_symbol,
		     set_elist_4(sc, wrap_string(sc, "~A: unknown keyword argument: ~S in ~S", 38),
				 closure_name(sc, func), arg1, code));  /* arg1 is already the value */
    }
  else
    if ((is_symbol_and_keyword(arg2)) &&
	(!sc->accept_all_keyword_arguments))
      error_nr(sc, sc->wrong_type_arg_symbol, set_elist_4(sc, keyword_value_missing_string, closure_name(sc, func), arg2, code));
  set_curlet(sc, update_let_with_two_slots(sc, closure_let(func), arg1, arg2));
  sc->code = T_Pair(closure_body(func));
}

static bool call_lambda_star(s7_scheme *sc, s7_pointer code, s7_pointer arglist)
{
  bool target;
  sc->code = opt1_lambda(code);
  target = apply_safe_closure_star_1(sc);
  if (!in_heap(arglist)) clear_safe_list_in_use(sc, arglist);
  return(target);
}

static bool op_safe_closure_star_3a(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer func = opt1_lambda(code), arg1 = fx_call(sc, cdr(code));
  s7_pointer arg2, arg3;
  gc_protect_via_stack(sc, arg1);
  arg2 = fx_call(sc, cddr(code));
  set_gc_protected2(sc, arg2);
  arg3 = fx_call(sc, cdddr(code));
  if ((is_symbol_and_keyword(arg1)) || (is_symbol_and_keyword(arg2)) || (is_symbol_and_keyword(arg3)))
    {
      s7_pointer arglist = make_safe_list(sc, 3);
      sc->args = arglist;
      set_car(arglist, arg1);
      set_cadr(arglist, arg2);
      set_caddr(arglist, arg3);
      unstack_gc_protect(sc);
      return(call_lambda_star(sc, code, arglist));       /* this clears safe_list_in_use */
    }
  set_curlet(sc, update_let_with_three_slots(sc, closure_let(func), arg1, arg2, arg3));
  unstack_gc_protect(sc);
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin_unchecked(sc);
  return(true);
}

static bool op_safe_closure_star_na_0(s7_scheme *sc, s7_pointer code)
{
  sc->args = sc->nil;
  sc->code = opt1_lambda(code);
  return(apply_safe_closure_star_1(sc));
}

static bool op_safe_closure_star_na_1(s7_scheme *sc, s7_pointer code)
{
  s7_pointer arglist = safe_list_1(sc);
  sc->args = arglist;
  set_car(arglist, fx_call(sc, cdr(code)));
  return(call_lambda_star(sc, code, arglist));  /* clears safe_list_in_use */
}

static bool op_safe_closure_star_na_2(s7_scheme *sc, s7_pointer code)
{
  s7_pointer arglist = safe_list_2(sc);
  sc->args = arglist;
  set_car(arglist, fx_call(sc, cdr(code)));
  set_cadr(arglist, fx_call(sc, cddr(code)));
  return(call_lambda_star(sc, code, arglist));  /* clears safe_list_in_use */
}

static inline bool op_safe_closure_star_na(s7_scheme *sc, s7_pointer code) /* called once in eval, clo */
{
  s7_pointer arglist = safe_list_if_possible(sc, opt3_arglen(cdr(code)));
  sc->args = arglist;
  for (s7_pointer p = arglist, old_args = cdr(code); is_pair(p); p = cdr(p), old_args = cdr(old_args))
    set_car(p, fx_call(sc, old_args));
  return(call_lambda_star(sc, code, arglist));   /* clears safe_list_in_use */
}

static void op_closure_star_ka(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer func = opt1_lambda(code);
  const s7_pointer par = car(closure_pars(func));
  sc->value = fx_call(sc, cddr(code));
  set_curlet(sc, inline_make_let_with_slot(sc, closure_let(func), (is_pair(par)) ? car(par) : par, sc->value));
  sc->code = T_Pair(closure_body(func));
}

static void op_closure_star_a(s7_scheme *sc, s7_pointer code)
{
  s7_pointer par1;
  const s7_pointer func = opt1_lambda(code);
  sc->value = fx_call(sc, cdr(code));
  if ((is_symbol_and_keyword(sc->value)) &&
      (!sc->accept_all_keyword_arguments))
    error_nr(sc, sc->wrong_type_arg_symbol,
	     set_elist_4(sc, keyword_value_missing_string, closure_name(sc, opt1_lambda(code)), sc->value, code));
  par1 = car(closure_pars(func));
  set_curlet(sc, make_let_with_slot(sc, closure_let(func), (is_pair(par1)) ? car(par1) : par1, sc->value));
  if (closure_star_arity_to_int(sc, func) > 1)
    {
      s7_pointer last_slot = let_slots(sc->curlet);
      const s7_int id = let_id(sc->curlet);
      for (s7_pointer p1 = cdr(closure_pars(func)); is_pair(p1); p1 = cdr(p1))
	{
	  s7_pointer par = car(p1);
	  if (is_pair(par))
	    last_slot = add_slot_checked_at_end(sc, id, last_slot, car(par), (is_pair(cadr(par))) ? cadadr(par) : cadr(par)); /* possible quoted list as default value */
	  else last_slot = add_slot_checked_at_end(sc, id, last_slot, par, sc->F);
	}}
  sc->code = T_Pair(closure_body(func));
}

static inline bool op_closure_star_na(s7_scheme *sc, s7_pointer code)
{
  /* check_stack_size(sc); */
  if (is_pair(cdr(code)))
    {
      sc->w = cdr(code);               /* args aren't evaluated yet */
      sc->args = make_list(sc, opt3_arglen(cdr(code)), sc->unused);
      for (s7_pointer p = sc->args, old_args = sc->w; is_pair(p); p = cdr(p), old_args = cdr(old_args))
	set_car(p, fx_call(sc, old_args));
      sc->w = sc->unused;
    }
  else sc->args = sc->nil;
  sc->code = opt1_lambda(code);
  set_curlet(sc, inline_make_let(sc, closure_let(sc->code)));
  return(apply_unsafe_closure_star_1(sc));
}

static s7_pointer define1_caller(s7_scheme *sc)
{
  /* we can jump to op_define1, so this is not fool-proof */
  if (sc->cur_op == OP_DEFINE_CONSTANT) return(sc->define_constant_symbol);
  if ((sc->cur_op == OP_DEFINE_STAR) || (sc->cur_op == OP_DEFINE_STAR_UNCHECKED)) return(sc->define_star_symbol);
  return(sc->define_symbol);
}

static bool op_define1(s7_scheme *sc)
{
  /* sc->code is the symbol being defined, sc->value is its value
   *   if sc->value is a closure, car is of the form ((args...) body...)
   * it's not possible to expand and replace macros at this point without evaluating
   *   the body.  Just as examples, say we have a macro "mac",
   *   (define (hi) (call/cc (lambda (mac) (mac 1))))
   *   (define (hi) (quote (mac 1))) or macroexpand etc
   *   (define (hi mac) (mac 1)) assuming mac here is a function passed as an arg, etc...
   * the immutable constant check needs to wait until we have the actual new value because
   *   we want to ignore the rebinding (not raise an error) if it is the existing value.
   *   This happens when we reload a file that calls define-constant.  But we want a
   *   warning if we got define (as opposed to the original define-constant).
   */
  s7_pointer slot;
  if (is_multiple_value(sc->value))                 /* (define x (values 1 2)) */
    error_nr(sc, sc->syntax_error_symbol,
	     set_elist_5(sc, wrap_string(sc, "~A: more than one value: (~A ~A ~S)", 35),
			 define1_caller(sc), define1_caller(sc), sc->code, sc->value));
  if (is_constant_symbol(sc, sc->code))             /* (define pi 3) or (define (pi a) a) */
    {
      slot = (is_slot(global_slot(sc->code))) ? global_slot(sc->code) : s7_t_slot(sc, sc->code);
      /* local_slot can be free even if sc->code is immutable (local constant now defunct) */

      if (!((is_slot(slot)) &&
	    (type(sc->value) == type_unchecked(slot_value(slot))) &&
	    (s7_is_equivalent(sc, sc->value, slot_value(slot)))))                                    /* if value is unchanged, just ignore this (re)definition */
	syntax_error_with_caller_nr(sc, "~A: ~S is immutable", 19, define1_caller(sc), sc->code); /*   can't use s7_is_equal because value might be NaN, etc */

      if ((sc->safety > no_safety) &&          /* (define-constant x 3) (define x 3)... */
	  (sc->cur_op == OP_DEFINE))
	s7_warn(sc, 256, "(define %s %s), but %s is a constant\n", display(sc->code), display(sc->value), display(sc->code));
    }
  else slot = s7_slot(sc, sc->code);
  if ((is_slot(slot)) && (slot_has_setter(slot)))
    {
      sc->value = bind_symbol_with_setter(sc, OP_DEFINE_WITH_SETTER, sc->code, sc->value);
      if (sc->value == sc->no_value)
	return(true); /* goto apply, if all goes well, OP_DEFINE_WITH_SETTER will jump to DEFINE2 */
    }
  return(false); /* fall through */
}

static void set_let_file_and_line(s7_scheme *sc, s7_pointer new_let, s7_pointer new_func)
{
  if (port_file(current_input_port(sc)) != stdin)
    {
      const s7_pointer body = closure_body(new_func);
      const s7_pointer pars = closure_pars(new_func);
      if ((is_pair(closure_pars(new_func))) &&
	  (has_location(pars)))
	{
	  let_set_file(new_let, pair_file_number(pars));
	  let_set_line(new_let, pair_line_number(pars));
	}
      else
	if (has_location(body))
	  {
	    let_set_file(new_let, pair_file_number(body));
	    let_set_line(new_let, pair_line_number(body));
	  }
	else
	  {
	    s7_pointer p;
	    for (p = cdr(body); is_pair(p); p = cdr(p))
	      if ((is_pair(car(p))) && (has_location(car(p))))
		break;
	    let_set_file(new_let, (is_pair(p)) ? pair_file_number(car(p)) : port_file_number(current_input_port(sc)));
	    let_set_line(new_let, (is_pair(p)) ? pair_line_number(car(p)) : port_line_number(current_input_port(sc)));
	  }
      set_has_let_file(new_let);
    }
  else
    {
      let_set_file(new_let, 0);
      let_set_line(new_let, 0);
      clear_has_let_file(new_let);
    }
}

static void op_define_with_setter(s7_scheme *sc)
{
  const s7_pointer code = sc->code;
  if ((is_immutable(sc->curlet)) &&
      (is_let(sc->curlet))) /* not () */
    immutable_object_error_nr(sc, set_elist_2(sc, wrap_string(sc, "can't define ~S: curlet is immutable", 36), code));

  if ((is_any_closure(sc->value)) &&
      ((!is_let(closure_let(sc->value))) ||
       (!is_funclet(closure_let(sc->value)))))  /* otherwise it's (define f2 f1) or something similar */
    {
      const s7_pointer new_func = sc->value;
      s7_pointer new_let;
      if (is_safe_closure_body(closure_body(new_func)))
	{
	  set_safe_closure(new_func);
	  if (is_very_safe_closure_body(closure_body(new_func)))
	    set_very_safe_closure(new_func);
	}
      new_let = make_funclet(sc, new_func, code, closure_let(new_func));

      /* this should happen only if the closure* default values do not refer in any way to
       *   the enclosing environment (else we can accidentally shadow something that happens
       *   to share an argument name that is being used as a default value -- kinda dumb!).
       *   I think I'll check this before setting the safe_closure bit.
       */
      set_let_file_and_line(sc, new_let, new_func);
      /* add the newly defined thing to the current environment */
      if ((is_let(sc->curlet)) && (sc->curlet != sc->rootlet))
	{
	  if (let_id(sc->curlet) <= symbol_id(code)) /* we're adding a later-bound symbol to an old let (?) */
	    {                                        /* was < 16-Aug-22: (let ((a 3)) (define (a) 4) (curlet)) */
	      s7_pointer slot;
	      sc->let_number++; /* dummy let, force symbol lookup */
	      for (slot = let_slots(sc->curlet); is_not_slot_end(slot); slot = next_slot(slot))
		if (slot_symbol(slot) == code)
		  {
		    if (is_immutable_slot(slot))
		      syntax_error_nr(sc, "define ~S, but it is immutable", 30, code); /* someday give the location of the immutable definition or setting */
		    slot_set_value(slot, new_func);
		    symbol_set_local_slot(code, sc->let_number, slot);
		    set_local(code);
		    sc->value = new_func; /* probably not needed? */
		    return;
		  }
	      new_cell_unchecked(sc, slot, T_SLOT);
	      slot_set_symbol_and_value(slot, code, new_func);
	      symbol_set_local_slot(code, sc->let_number, slot);
	      slot_set_next(slot, let_slots(sc->curlet));
	      let_set_slots(sc->curlet, slot);
	    }
	  else add_slot(sc, sc->curlet, code, new_func);
	  set_local(code);
	}
      else
	{
	  if ((is_slot(global_slot(code))) &&
	      (is_immutable_slot(global_slot(code))))
	    {
	      s7_pointer old_symbol = code, old_value = global_value(code);
	      if ((type(old_value) != type(new_func)) ||
		  (!s7_is_equivalent(sc, old_value, new_func)))    /* if value is unchanged, just ignore this (re)definition */
		syntax_error_nr(sc, "define ~S, but it is immutable", 30, old_symbol);
	    }
	  else s7_make_slot(sc, sc->curlet, code, new_func);
	}
      sc->value = new_func; /* 25-Jul-14 so define returns the value not the name */
    }
  else
    {
      const s7_pointer slot = symbol_to_local_slot(sc, code, sc->curlet);
      if (is_slot(slot))
	{
	  if (is_immutable_slot(slot))
	    {
	      s7_pointer old_value = slot_value(slot);
	      if ((type(old_value) != type(sc->value)) ||
		  (!s7_is_equivalent(sc, old_value, sc->value)))    /* if value is unchanged, just ignore this (re)definition */
		syntax_error_nr(sc, "define ~S, but it is immutable", 30, code);
	    }
	  else
	    {
	      slot_set_value_with_hook(slot, sc->value);
	      symbol_increment_ctr(code);
	    }}
      else s7_make_slot(sc, sc->curlet, code, sc->value);
      if ((is_any_macro(sc->value)) && (!is_c_macro(sc->value)))
	{
	  set_pair_macro(closure_body(sc->value), code);
	  set_has_pair_macro(sc->value);
	}}
}


/* -------------------------------- eval -------------------------------- */
static void check_for_cyclic_code(s7_scheme *sc, s7_pointer code)
{
  if (tree_is_cyclic(sc, code))
    {
      /* sc->stack_resize_trigger = (s7_pointer *)(sc->stack_start + (sc->stack_size - ((STACK_RESIZE_TRIGGER) / 2))); */
      syntax_error_nr(sc, "attempt to evaluate a circular list: ~A", 39, code);
    }
  resize_stack(sc); /* we've already checked that resize_stack is needed */
}

static void op_thunk(s7_scheme *sc)                  /* sc->code: (generate-leaves) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, inline_make_let(sc, closure_let(func)));
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin(sc);
}

static void op_thunk_o(s7_scheme *sc)                /* sc->code: (h) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, inline_make_let(sc, closure_let(func)));
  sc->code = car(closure_body(func));
}

static void op_safe_thunk(s7_scheme *sc)             /* no let needed, sc->code: (fc) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, closure_let(func));
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin_unchecked(sc);
}

static s7_pointer op_safe_thunk_a(s7_scheme *sc, s7_pointer code) /* sc->code: (get-ds) */
{
  const s7_pointer func = opt1_lambda(code);
  set_curlet(sc, closure_let(func));
  return(fx_call(sc, closure_body(func)));
}

static void op_thunk_any(s7_scheme *sc)              /* sc->code: (make-hook) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, make_let_with_slot(sc, closure_let(func), closure_pars(func), sc->nil));
  sc->code = closure_body(func);
}

static void op_safe_thunk_any(s7_scheme *sc)         /* sc->code: (m3) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, closure_let(func));
  slot_set_value(let_slots(sc->curlet), sc->nil);
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin_unchecked(sc);
}

static void op_closure_s(s7_scheme *sc)              /* sc->code: (func hook) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  check_stack_size(sc);
  set_curlet(sc, inline_make_let_with_slot(sc, closure_let(func), car(closure_pars(func)), lookup(sc, opt2_sym(sc->code))));
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin_unchecked(sc);
}

static inline void op_closure_s_o(s7_scheme *sc)      /* sc->code: (recompose-1 n) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, inline_make_let_with_slot(sc, closure_let(func), car(closure_pars(func)), lookup(sc, opt2_sym(sc->code))));
  sc->code = car(closure_body(func));
}

static void op_safe_closure_s(s7_scheme *sc)          /* sc->code: (close1 x) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, update_let_with_slot(sc, closure_let(func), lookup(sc, opt2_sym(sc->code))));
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin_unchecked(sc);
}

static void op_safe_closure_s_o(s7_scheme *sc)        /* sc->code: (op2 lst) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, update_let_with_slot(sc, closure_let(func), lookup(sc, opt2_sym(sc->code))));
  sc->code = car(closure_body(func));
}

static void op_safe_closure_p(s7_scheme *sc)          /* sc->code: (close1 ((lambda () (cs11 x)))) */
{
  check_stack_size(sc);
  push_stack_no_args(sc, OP_SAFE_CLOSURE_P_1, opt1_lambda(sc->code));
  sc->code = cadr(sc->code);
}

static void op_safe_closure_p_1(s7_scheme *sc)        /* sc->code: close1 */
{
  set_curlet(sc, update_let_with_slot(sc, closure_let(sc->code), sc->value));
  sc->code = T_Pair(closure_body(sc->code));
}

static void op_safe_closure_p_a(s7_scheme *sc)        /* sc->code: (char->digit (str j)) */
{
  check_stack_size(sc);
  push_stack_no_args_direct(sc, OP_SAFE_CLOSURE_P_A_1);
  sc->code = cadr(sc->code);
}

static void op_safe_closure_p_a_1(s7_scheme *sc)      /* sc->code: (identity (if (= state 0) (call/cc... */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, update_let_with_slot(sc, closure_let(func), sc->value));
  sc->value = fx_call(sc, closure_body(func));
}

static Inline void inline_op_closure_a(s7_scheme *sc) /* used twice in eval, sc->code: (recompose-1 (- n 1)) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  sc->value = fx_call(sc, cdr(sc->code));
  set_curlet(sc, inline_make_let_with_slot(sc, closure_let(func), car(closure_pars(func)), sc->value));
  sc->code = T_Pair(closure_body(func));
}

static void op_safe_closure_3s(s7_scheme *sc)         /* sc->code: (number-ok? otst result oexp) */
{
  const s7_pointer args = cddr(sc->code);
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, update_let_with_three_slots(sc, closure_let(func), lookup(sc, cadr(sc->code)), lookup(sc, car(args)), lookup(sc, cadr(args))));
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin_unchecked(sc);
}

static void op_safe_closure_ssa(s7_scheme *sc)        /* possibly inline b, sc->code: (transparent-memq sym var (outlet e)) */
{ /* ssa_a is hit once, but is only about 3/4% faster -- there's the fx overhead, etc */
  const s7_pointer args = cdr(sc->code);
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, update_let_with_three_slots(sc, closure_let(func), lookup(sc, car(args)), lookup(sc, cadr(args)), fx_call(sc, cddr(args))));
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin_unchecked(sc);
}

static void op_safe_closure_saa(s7_scheme *sc)        /* (not called in s7test) cb.scm: sc->code: (loop a (+ b 1) parts) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  const s7_pointer args = cddr(sc->code);
  const s7_pointer arg2 = lookup(sc, cadr(sc->code)); /* I don't see fx_t|u here? */
  sc->code = fx_call(sc, args);
  set_curlet(sc, update_let_with_three_slots(sc, closure_let(func), arg2, sc->code, fx_call(sc, cdr(args))));
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin_unchecked(sc);
}

static void op_safe_closure_agg(s7_scheme *sc)       /* possibly inline tleft, sc->code: (fx2 3 #t #t) */
{
  const s7_pointer args = cdr(sc->code);
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, update_let_with_three_slots(sc, closure_let(func), fx_call(sc, args), fx_call(sc, cdr(args)), fx_call(sc, cddr(args))));
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin_unchecked(sc);
}

static void op_closure_p(s7_scheme *sc)             /* sc->code: (uncaller (hook 'code)) */
{
  check_stack_size(sc);
  push_stack_no_args(sc, OP_CLOSURE_P_1, opt1_lambda(sc->code));
  sc->code = cadr(sc->code);
}

static void op_closure_p_1(s7_scheme *sc)           /* sc->code: symbol->object */
{
  set_curlet(sc, inline_make_let_with_slot(sc, closure_let(sc->code), car(closure_pars(sc->code)), sc->value));
  sc->code = T_Pair(closure_body(sc->code));
}

static void op_safe_closure_a(s7_scheme *sc)        /* sc->code: (loop (+ index 1)) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, update_let_with_slot(sc, closure_let(func), fx_call(sc, cdr(sc->code))));
  sc->code = T_Pair(closure_body(func));
  push_stack_no_args(sc, sc->begin_op, T_Pair(cdr(sc->code)));
  sc->code = car(sc->code);
}

static void op_safe_closure_a_o(s7_scheme *sc)      /* sc->code: (butlast (cdr (car (cdr (cdr old))))) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, update_let_with_slot(sc, closure_let(func), fx_call(sc, cdr(sc->code))));
  sc->code = car(closure_body(func));
}

static void op_closure_ap(s7_scheme *sc)            /* sc->code: (ack1 (- m 1) (ack1 m (- n 1))) */
{
  const s7_pointer code = sc->code;
  sc->args = fx_call(sc, cdr(code));
  /* (hook-push (undo-hook ind 0) (lambda (hook) (set! u0 #t))) -> #<unused>
   *    g_undo_hook calls s7_eval_c_string so it obviously should be declared unsafe!
   */
  push_stack(sc, OP_CLOSURE_AP_1, opt1_lambda(sc->code), sc->args);
  sc->code = caddr(code);
}

static void op_closure_ap_1(s7_scheme *sc)          /* sc->code: 1 */
{
  /* sc->value is presumably the "P" argument value, "A" is sc->args->sc->code above (sc->args here is opt1_lambda(original sc->code)) */
  set_curlet(sc, inline_make_let_with_two_slots(sc, closure_let(sc->args), car(closure_pars(sc->args)), sc->code, cadr(closure_pars(sc->args)), sc->value));
  sc->code = T_Pair(closure_body(sc->args));
}

static void op_closure_pa(s7_scheme *sc)            /* sc->code: (f-1 (lambda (b) (+ b 1)) 2) */
{
  const s7_pointer code = sc->code;
  sc->args = fx_call(sc, cddr(code));
  check_stack_size(sc);
  push_stack(sc, OP_CLOSURE_PA_1, sc->args, opt1_lambda(sc->code)); /* "p" can be self-call changing func locally! so pass opt1_lambda(sc->code), not sc->code */
  sc->code = cadr(code);
}

static void op_closure_pa_1(s7_scheme *sc)         /* sc->code: #<lambda (x a)> */
{
  set_curlet(sc, inline_make_let_with_two_slots(sc, closure_let(sc->code), car(closure_pars(sc->code)), sc->value, cadr(closure_pars(sc->code)), sc->args));
  sc->code = T_Pair(closure_body(sc->code));
}

static void op_closure_pp(s7_scheme *sc)           /* sc->code: (loop (xf) (yf)) */
{
  check_stack_size(sc);
  push_stack(sc, OP_CLOSURE_PP_1, opt1_lambda(sc->code), sc->code);
  sc->code = cadr(sc->code);
}

static void op_closure_pp_1(s7_scheme *sc)         /* sc->code: as above */
{
  push_stack(sc, OP_CLOSURE_AP_1, sc->args, sc->value);
  sc->code = caddr(sc->code);
}

static void op_safe_closure_ap(s7_scheme *sc)     /* sc->code: (somefunc (call/cc (lambda (c1)... */
{
  check_stack_size(sc);
  sc->args = fx_call(sc, cdr(sc->code));
  push_stack(sc, OP_SAFE_CLOSURE_AP_1, sc->args, opt1_lambda(sc->code));
  sc->code = caddr(sc->code);
}

static void op_safe_closure_ap_1(s7_scheme *sc)   /* sc->code: somefunc */
{
  set_curlet(sc, update_let_with_two_slots(sc, closure_let(sc->code), sc->args, sc->value));
  sc->code = T_Pair(closure_body(sc->code));
}

static void op_safe_closure_pa(s7_scheme *sc)    /* sc->code: (string-wi=? (object->string (append...) :readable)) */
{
  check_stack_size(sc);
  sc->args = fx_call(sc, cddr(sc->code));
  push_stack(sc, OP_SAFE_CLOSURE_PA_1, sc->args, opt1_lambda(sc->code));
  sc->code = cadr(sc->code);
}

static void op_safe_closure_pa_1(s7_scheme *sc)  /* sc->code: string-wi=? */
{
  set_curlet(sc, update_let_with_two_slots(sc, closure_let(sc->code), sc->value, sc->args));
  sc->code = T_Pair(closure_body(sc->code));
}

static void op_safe_closure_pp(s7_scheme *sc)    /* sc->code: (somefunc (call/cc (lambda (c1)... */
{
  check_stack_size(sc);
  push_stack(sc, OP_SAFE_CLOSURE_PP_1, opt1_lambda(sc->code), sc->code);
  sc->code = cadr(sc->code);
}

static void op_safe_closure_pp_1(s7_scheme *sc)  /* sc->code as above */
{
  push_stack(sc, OP_SAFE_CLOSURE_AP_1, sc->value, sc->args);
  sc->code = caddr(sc->code);
}

static void op_any_closure_3p(s7_scheme *sc)     /* sc->code: (g-1 (lambda (b c) (+ b c)) 2 3) */
{
  s7_pointer args = cdr(sc->code); /* sc->code: e.g. s7test (recompose 32 (lambda (a) (cons 1 a)) ()) */
  if (has_fx(args))
    {
      sc->args = fx_call(sc, args);
      args = cdr(args);
      if (has_fx(args))
	{
	  stack_end_code(sc) = opt1_lambda(sc->code); /* save func before arg evaluation: a recursive call can overwrite opt1 */
	  stack_end_args(sc) = sc->args; /* stack[args] == arg1 to closure) */
	  stack_end_op(sc) = (s7_pointer)(opcode_t)(OP_ANY_CLOSURE_3P_3);
	  sc->stack_end += 4;
	  set_stack_protected3(sc, fx_call(sc, args), OP_ANY_CLOSURE_3P_3); /* set stack_let */
	  /* (i.e. stack[curlet] == arg2 of closure), fx_call might push_stack gc_protect etc, so push_stack via +4 before it */
	  sc->code = cadr(args);
	}
      else
	{
	  push_stack_direct(sc, OP_ANY_CLOSURE_3P_2); /* arg1 == stack[args] */
	  sc->code = car(args);
	}}
  else
    {
      push_stack_no_args_direct(sc, OP_ANY_CLOSURE_3P_1);
      sc->code = car(args);
    }
}

static bool closure_3p_end(s7_scheme *sc, s7_pointer args) /* sc->code: (dpb (byte 4 5) (byte 6 7) (byte 8 9)) */
{
  if (has_fx(args))
    {
      const s7_pointer func = opt1_lambda(sc->code);
      gc_protect_2_via_stack(sc, sc->args, sc->value); /* sc->args == arg1, sc->value == arg2 */
      set_gc_protected3(sc, fx_call(sc, args));
      if (is_safe_closure(func))
	set_curlet(sc, update_let_with_three_slots(sc, closure_let(func), gc_protected1(sc), gc_protected2(sc), gc_protected3(sc)));
      else make_let_with_three_slots(sc, func, gc_protected1(sc), gc_protected2(sc), gc_protected3(sc));
      unstack_gc_protect(sc);
      sc->code = T_Pair(closure_body(func));
      return(true);
    }
  push_stack(sc, OP_ANY_CLOSURE_3P_3, sc->args, opt1_lambda(sc->code)); /* save func before arg evaluation */
  set_stack_protected3(sc, sc->value, OP_ANY_CLOSURE_3P_3); /* set stack_let, arg2 == curlet stack loc */
  sc->code = car(args);
  return(false);
}

static bool op_any_closure_3p_1(s7_scheme *sc) /* sc->code: as above */
{
  const s7_pointer args = cddr(sc->code);
  sc->args = sc->value; /* (arg1 of closure) sc->value can be clobbered by fx_call? */
  if (has_fx(args))
    {
      sc->value = fx_call(sc, args);
      return(closure_3p_end(sc, cdr(args)));
    }
  push_stack_direct(sc, OP_ANY_CLOSURE_3P_2);
  sc->code = car(args);
  return(false);
}

static bool op_any_closure_3p_2(s7_scheme *sc) {return(closure_3p_end(sc, cdddr(sc->code)));}

static void op_any_closure_3p_3(s7_scheme *sc) /* sc->code: as above */
{
  /* display(obj) will not work here because sc->curlet is being used as arg2 of the closure3 */
  const s7_pointer func = sc->code;  /* saved before arg evaluation; opt1 can be overwritten by a recursive call */
  if (is_safe_closure(func))
    set_curlet(sc, update_let_with_three_slots(sc, closure_let(func), sc->args, sc->curlet, sc->value));
  else make_let_with_three_slots(sc, func, sc->args, sc->curlet, sc->value);
  sc->code = T_Pair(closure_body(func));
}

static void op_any_closure_4p(s7_scheme *sc)  /* sc->code: (lpb -1 1 (byte 4 5) 3) */
{
  s7_pointer args = cdr(sc->code);
  check_stack_size(sc);
  if (has_fx(args))
    {
      gc_protect_via_stack(sc, fx_call(sc, args));
      args = cdr(args);
      if (has_fx(args))
	{
	  set_gc_protected2(sc, fx_call(sc, args));
	  args = cdr(args);
	  if (has_fx(args))
	    {
	      set_gc_protected3(sc, fx_call(sc, args));
	      push_stack(sc, OP_ANY_CLOSURE_4P_4, sc->unused, opt1_lambda(sc->code)); /* save func before arg evaluation */
	      sc->code = cadr(args);
	    }
	  else
	    {
	      push_stack_no_args_direct(sc, OP_ANY_CLOSURE_4P_3);
	      sc->code = car(args);
	    }}
      else
	{
	  stack_end_args(sc) = sc->unused; /* copy_stack dangling pair */
	  push_stack_no_args_direct(sc, OP_ANY_CLOSURE_4P_2);
	  sc->code = car(args);
	}}
  else
    {
      push_stack_no_args_direct(sc, OP_ANY_CLOSURE_4P_1);
      sc->code = car(args);
    }
}

static bool closure_4p_end(s7_scheme *sc, s7_pointer args) /* sc->code: as above */
{
  if (has_fx(args))
    {
      const s7_pointer func = opt1_lambda(sc->code);
      sc->args = fx_call(sc, args);
      if (is_safe_closure(func))
	set_curlet(sc, update_let_with_four_slots(sc, closure_let(func), gc_protected1(sc), gc_protected2(sc), gc_protected3(sc), sc->args));
      else make_let_with_four_slots(sc, func, gc_protected1(sc), gc_protected2(sc), gc_protected3(sc), sc->args);
      sc->code = T_Pair(closure_body(func));
      unstack_gc_protect(sc);
      return(true);
    }
  push_stack(sc, OP_ANY_CLOSURE_4P_4, sc->unused, opt1_lambda(sc->code)); /* save func before arg evaluation */
  sc->code = car(args);
  return(false);
}

static bool op_any_closure_4p_1(s7_scheme *sc) /* sc->code: as above */
{
  s7_pointer args = cddr(sc->code);
  gc_protect_via_stack(sc, sc->value);
  if (has_fx(args))
    {
      set_gc_protected2(sc, fx_call(sc, args));
      args = cdr(args);
      if (has_fx(args))
	{
	  set_gc_protected3(sc, fx_call(sc, args));
	  return(closure_4p_end(sc, cdr(args)));
	}
      push_stack_no_args_direct(sc, OP_ANY_CLOSURE_4P_3);
      sc->code = car(args);
    }
  else
    {
      push_stack_no_args_direct(sc, OP_ANY_CLOSURE_4P_2);
      sc->code = car(args);
    }
  return(false);
}

static bool op_any_closure_4p_2(s7_scheme *sc)         /* sc->code: as above */
{
  const s7_pointer args = cdddr(sc->code);
  set_gc_protected2(sc, sc->value);
  if (has_fx(args))
    {
      set_gc_protected3(sc, fx_call(sc, args));
      return(closure_4p_end(sc, cdr(args)));
    }
  push_stack_no_args_direct(sc, OP_ANY_CLOSURE_4P_3);
  sc->code = car(args);
  return(false);
}

static bool op_any_closure_4p_3(s7_scheme *sc)        /* sc->code: as above */
{
  set_gc_protected3(sc, sc->value);
  return(closure_4p_end(sc, cddddr(sc->code)));
}

static inline void op_any_closure_4p_4(s7_scheme *sc) /* sc->code: saved closure */
{
  const s7_pointer func = sc->code;  /* saved before arg evaluation; opt1 can be overwritten by a recursive call */
  if (is_safe_closure(func))
    set_curlet(sc, update_let_with_four_slots(sc, closure_let(func), gc_protected1(sc), gc_protected2(sc), gc_protected3(sc), sc->value));
  else make_let_with_four_slots(sc, func, gc_protected1(sc), gc_protected2(sc), gc_protected3(sc), sc->value);
  sc->code = T_Pair(closure_body(func));
  unstack_gc_protect(sc);
}

static void op_safe_closure_ss(s7_scheme *sc)        /* sc->code: (g x y) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, update_let_with_two_slots(sc, closure_let(func), lookup(sc, cadr(sc->code)), lookup(sc, opt2_sym(sc->code))));
  sc->code = T_Pair(closure_body(func));
  push_stack_no_args(sc, sc->begin_op, T_Pair(cdr(sc->code)));
  sc->code = car(sc->code);
}

static void op_safe_closure_ss_o(s7_scheme *sc)      /* sc->code: (_f_aq p e) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, update_let_with_two_slots(sc, closure_let(func), lookup(sc, cadr(sc->code)), lookup(sc, opt2_sym(sc->code))));
  sc->code = car(closure_body(func));
}

static inline void op_closure_ss(s7_scheme *sc)      /* sc->code: (A k B) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  check_stack_size(sc);
  set_curlet(sc, inline_make_let_with_two_slots(sc, closure_let(func),
					        car(closure_pars(func)), lookup(sc, cadr(sc->code)),
					        cadr(closure_pars(func)), lookup(sc, opt2_sym(sc->code))));
  sc->code = T_Pair(closure_body(func));
  push_stack_no_args(sc, sc->begin_op, T_Pair(cdr(sc->code)));
  sc->code = car(sc->code);
}

static inline void op_closure_ss_o(s7_scheme *sc)       /* sc->code: (c1 s i) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, inline_make_let_with_two_slots(sc, closure_let(func),
					        car(closure_pars(func)), lookup(sc, cadr(sc->code)),
					        cadr(closure_pars(func)), lookup(sc, opt2_sym(sc->code))));
  sc->code = car(closure_body(func));
}

static void op_safe_closure_sc(s7_scheme *sc)           /* sc->code: (close3 x 2) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, update_let_with_two_slots(sc, closure_let(func), lookup(sc, cadr(sc->code)), opt2_con(sc->code)));
  sc->code = T_Pair(closure_body(func));
  push_stack_no_args(sc, sc->begin_op, T_Pair(cdr(sc->code)));
  sc->code = car(sc->code);
}

static void op_safe_closure_sc_o(s7_scheme *sc)         /* sc->code: (tree-member? c d) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, update_let_with_two_slots(sc, closure_let(func), lookup(sc, cadr(sc->code)), opt2_con(sc->code)));
  sc->code = car(closure_body(func));
}

static void op_closure_sc(s7_scheme *sc)                /* sc->code: (read-in-radix str 32) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  check_stack_size(sc);
  set_curlet(sc, make_let_with_two_slots(sc, closure_let(func), car(closure_pars(func)), lookup(sc, cadr(sc->code)),
					 cadr(closure_pars(func)), opt2_con(sc->code)));
  sc->code = T_Pair(closure_body(func));
  push_stack_no_args(sc, sc->begin_op, T_Pair(cdr(sc->code)));
  sc->code = car(sc->code);
}

static inline void op_closure_sc_o(s7_scheme *sc)       /* sc->code: (f-1 abs 2) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  check_stack_size(sc);
  set_curlet(sc, inline_make_let_with_two_slots(sc, closure_let(func), car(closure_pars(func)), lookup(sc, cadr(sc->code)),
						cadr(closure_pars(func)), opt2_con(sc->code)));
  sc->code = car(closure_body(func));
}

static void op_closure_3s(s7_scheme *sc)                /* sc->code: (walk-rest caller form let) */
{
  s7_pointer args = cdr(sc->code);
  const s7_pointer arg1_val = lookup(sc, car(args));
  const s7_pointer func = opt1_lambda(sc->code);
  args = cdr(args);
  make_let_with_three_slots(sc, func, arg1_val, lookup(sc, car(args)), lookup(sc, cadr(args))); /* sets sc->curlet */
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin(sc);
}

static inline void op_closure_3s_o(s7_scheme *sc)       /* sc->code: (pretty-print-1 obj port column) */
{
  s7_pointer args = cdr(sc->code);
  const s7_pointer arg1_val = lookup(sc, car(args));
  const s7_pointer func = opt1_lambda(sc->code);
  args = cdr(args);
  make_let_with_three_slots(sc, func, arg1_val, lookup(sc, car(args)), lookup(sc, cadr(args))); /* sets sc->curlet */
  sc->code = car(closure_body(func));
}

static void op_closure_4s(s7_scheme *sc)               /* sc->code: (Cholesky:add-element P L i j) */
{
  s7_pointer args = cdr(sc->code);
  const s7_pointer arg1_val = lookup(sc, car(args)), arg2_val = lookup(sc, cadr(args));
  const s7_pointer func = opt1_lambda(sc->code);
  args = cddr(args);
  make_let_with_four_slots(sc, func, arg1_val, arg2_val, lookup(sc, car(args)), lookup(sc, cadr(args))); /* sets sc->curlet */
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin(sc);
}

static inline void op_closure_4s_o(s7_scheme *sc)           /* sc->code: (make-collector into oper tail head) */
{
  s7_pointer args = cdr(sc->code);
  const s7_pointer arg1_val = lookup(sc, car(args)), arg2_val = lookup(sc, cadr(args));
  const s7_pointer func = opt1_lambda(sc->code);
  args = cddr(args);
  make_let_with_four_slots(sc, func, arg1_val, arg2_val, lookup(sc, car(args)), lookup(sc, cadr(args))); /* sets sc->curlet */
  sc->code = car(closure_body(func));
}

static void op_closure_5s(s7_scheme *sc) /* .1 in lg but this is marginal -- adds two ops etc, sc->code: (key-parse-clause d mode args argn user) */
{
  s7_pointer args = cdr(sc->code);
  const s7_pointer arg1_val = lookup(sc, car(args)), arg2_val = lookup(sc, cadr(args));
  const s7_pointer func = opt1_lambda(sc->code);
  args = cddr(args);
  make_let_with_five_slots(sc, func, arg1_val, arg2_val, lookup(sc, car(args)), lookup(sc, cadr(args)), lookup(sc, caddr(args))); /* sets sc->curlet */
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin(sc);
}

static void op_safe_closure_aa(s7_scheme *sc)             /* sc->code: (close3 1 2) */
{
  s7_pointer args = cdr(sc->code), body;
  const s7_pointer func = opt1_lambda(sc->code);
  sc->code = fx_call(sc, cdr(args)); /* fx_call can affect sc->value, but not sc->code, I think */
  set_curlet(sc, update_let_with_two_slots(sc, closure_let(func), fx_call(sc, args), sc->code));
  body = T_Pair(closure_body(func));
  /* check_stack_size(sc); */ /* pretty-print if cycles=#f? */
  push_stack_no_args(sc, sc->begin_op, T_Pair(cdr(body)));
  sc->code = car(body);
}

static inline void op_safe_closure_aa_o(s7_scheme *sc)    /* sc->code: (tree-member? 1 '(2 3 (4 1) 5)) */
{
  const s7_pointer args = cdr(sc->code);
  const s7_pointer func = opt1_lambda(sc->code);
  sc->code = fx_call(sc, cdr(args));
  set_curlet(sc, update_let_with_two_slots(sc, closure_let(func), fx_call(sc, args), sc->code));
  sc->code = car(closure_body(func));
  /* (let values ((x 1) (y 2)) (values 1 2)): sc->code incoming is 0x7fffbf681c98 (values 1 2), car(closure_body) out is the same -> infinite loop! */
}

static void op_closure_aa(s7_scheme *sc)                 /* sc->code: (substring? "hiho" "test hih") */
{
  s7_pointer args = cdr(sc->code), body;
  const s7_pointer func = opt1_lambda(sc->code);
  sc->code = fx_call(sc, cdr(args));
  sc->value = fx_call(sc, args);
  set_curlet(sc, inline_make_let_with_two_slots(sc, closure_let(func), car(closure_pars(func)), sc->value, cadr(closure_pars(func)), sc->code));
  body = T_Pair(closure_body(func));
  check_stack_size(sc);
  push_stack_no_args(sc, sc->begin_op, T_Pair(cdr(body)));
  sc->code = car(body);
}

static Inline void inline_op_closure_aa_o(s7_scheme *sc) /* called once in eval, b cb left lg list, sc->code: (ack1 m (- n 1)) */
{
  const s7_pointer args = cdr(sc->code);
  const s7_pointer func = opt1_lambda(sc->code);
  sc->code = fx_call(sc, cdr(args));
  sc->value = fx_call(sc, args);
  set_curlet(sc, inline_make_let_with_two_slots(sc, closure_let(func), car(closure_pars(func)), sc->value, cadr(closure_pars(func)), sc->code));
  sc->code = car(closure_body(func));
}

static /* inline */ void op_closure_fa(s7_scheme *sc) /* "inline" matters perhaps in texit.scm, sc->code: (f8 (lambda (x) (+ x 1)) 1) */
{
  s7_pointer new_clo;
  const s7_pointer code = sc->code;
  const s7_pointer farg = opt2_pair(code);             /* cdadr(code), '((a . b) (cons a b)) for (lambda (a . b) (cons a b)) */
  const s7_pointer aarg = fx_call(sc, cddr(code));
  const s7_pointer func = opt1_lambda(code);           /* outer func */
  const s7_pointer func_pars = closure_pars(func);     /* outer func pars (not the arglist of the applied func) */
  sc->value = inline_make_let_with_two_slots(sc, closure_let(func), car(func_pars), sc->F, cadr(func_pars), aarg);
  new_clo = make_closure_unchecked(sc, car(farg), cdr(farg), T_CLOSURE | ((!s7_is_proper_list(sc, car(farg))) ? T_COPY_ARGS : 0), CLOSURE_ARITY_NOT_SET);
  /* this is checking the called closure arglist (see op_lambda), arity<0 probably not usable since "f" in "fa" is a parameter */
  slot_set_value(let_slots(sc->value), new_clo);       /* this order allows us to use make_closure_unchecked */
  set_curlet(sc, sc->value);
  sc->code = car(closure_body(func));
}

static void op_safe_closure_ns(s7_scheme *sc)          /* sc->code: (slot var expr env expr-env) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  const s7_pointer let = closure_let(func);
  const s7_int id = ++sc->let_number;
  let_set_id(let, id);
  for (s7_pointer args = cdr(sc->code), slot = let_slots(let); is_not_slot_end(slot); slot = next_slot(slot), args = cdr(args))
    {
      slot_set_value(slot, lookup(sc, car(args)));
      symbol_set_local_slot(slot_symbol(slot), id, slot);
    }
  set_curlet(sc, let);
  sc->code = closure_body(func);
  if_pair_set_up_begin_unchecked(sc);
}

static inline void op_safe_closure_3a(s7_scheme *sc)   /* sc->code: (f8 0 0 (list 1)) */
{
  const s7_pointer args = cdr(sc->code);
  const s7_pointer func = opt1_lambda(sc->code);
  sc->code = fx_call(sc, cdr(args));   /* fx_call can affect sc->value, but not sc->code, I think */
  sc->args = fx_call(sc, cddr(args));  /* is sc->args safe here? */
  set_curlet(sc, update_let_with_three_slots(sc, closure_let(func), fx_call(sc, args), sc->code, sc->args));
  sc->code = closure_body(func);
  if_pair_set_up_begin_unchecked(sc);
}

static void op_safe_closure_na(s7_scheme *sc)          /* sc->code: (hi 1 2 3 4) */
{
  s7_pointer let;
  s7_int id;
  sc->args = safe_list_if_possible(sc, opt3_arglen(cdr(sc->code)));
  for (s7_pointer args = cdr(sc->code), p = sc->args; is_pair(args); args = cdr(args), p = cdr(p))
    set_car(p, fx_call(sc, args));
  sc->code = opt1_lambda(sc->code);
  id = ++sc->let_number;
  let = closure_let(sc->code);
  let_set_id(let, id);
  for (s7_pointer slot = let_slots(let), vals = sc->args; is_not_slot_end(slot); slot = next_slot(slot), vals = cdr(vals))
    {
      slot_set_value(slot, car(vals));
      symbol_set_local_slot(slot_symbol(slot), id, slot);
    }
  if (!in_heap(sc->args)) clear_safe_list_in_use(sc, sc->args);
  set_curlet(sc, let);
  sc->code = closure_body(sc->code);
  if_pair_set_up_begin_unchecked(sc);
}

static /* inline */ void op_closure_ns(s7_scheme *sc) /* called once in eval, lg?, sc->code: (A k B x1 x2 x3 x4 x5) */
{
  /* in this case, we have just lambda (not lambda*), and no dotted arglist,
   *   and no accessed symbols in the arglist, and we know the arglist matches the parameter list.
   */
  s7_pointer args = cdr(sc->code), last_slot;
  const s7_pointer func = opt1_lambda(sc->code);
  const s7_pointer pars = closure_pars(func);
  const s7_pointer let = inline_make_let(sc, closure_let(func));
  const s7_int id = let_id(let);
  begin_temp(sc->y, let);
  add_slot_unchecked(sc, let, car(pars), lookup(sc, car(args)), id);
  last_slot = let_slots(let);
  args = cdr(args);
  for (s7_pointer p1 = cdr(pars); is_pair(p1); p1 = cdr(p1), args = cdr(args))
    last_slot = add_slot_at_end(sc, id, last_slot, car(p1), lookup(sc, car(args))); /* main such call in lt (fx_s is 1/2, this is 1/5 of all calls) */
  set_curlet(sc, let);
  end_temp(sc->y);
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin(sc);
}

static void op_closure_ass(s7_scheme *sc) /* possibly inline b, sc->code: (recompose 32 reverse x) */
{
  const s7_pointer args = cdr(sc->code);
  const s7_pointer func = opt1_lambda(sc->code);
  make_let_with_three_slots(sc, func, fx_call(sc, args), lookup(sc, cadr(args)), lookup(sc, caddr(args)));
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin(sc);
}

static void op_closure_aas(s7_scheme *sc) /* possibly inline b, sc->code: (recur-cond-a-a-a-a-opl3a-l3aq-23 (- x 1) (+ y 1) z) */
{
  const s7_pointer args = cdr(sc->code);
  const s7_pointer func = opt1_lambda(sc->code);
  sc->z = fx_call(sc, args);
  make_let_with_three_slots(sc, func, sc->z, fx_call(sc, cdr(args)), lookup(sc, caddr(args)));
  sc->z = sc->unused;
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin(sc);
}

static void op_closure_saa(s7_scheme *sc)              /* sc->code: (f h1 b1 :a) */
{
  const s7_pointer args = cdr(sc->code);
  const s7_pointer func = opt1_lambda(sc->code);
  sc->z = fx_call(sc, cdr(args));
  make_let_with_three_slots(sc, func, lookup(sc, car(args)), sc->z, fx_call(sc, cddr(args)));
  sc->z = sc->unused;
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin(sc);
}

static void op_closure_asa(s7_scheme *sc)              /* sc->code: (recompose 12 char-downcase #\A) */
{
  const s7_pointer args = cdr(sc->code);
  const s7_pointer func = opt1_lambda(sc->code);
  sc->z = fx_call(sc, args);
  make_let_with_three_slots(sc, func, sc->z, lookup(sc, cadr(args)), fx_call(sc, cddr(args)));
  sc->z = sc->unused;
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin(sc);
}

static void op_closure_sas(s7_scheme *sc)               /* sc->code: (parse-clauses forms () ops) */
{
  const s7_pointer args = cdr(sc->code);
  const s7_pointer func = opt1_lambda(sc->code);
  make_let_with_three_slots(sc, func, lookup(sc, car(args)), fx_call(sc, cdr(args)), lookup(sc, caddr(args)));
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin(sc);
}

static inline void op_closure_3a(s7_scheme *sc) /* if inlined, tlist -60, sc->code: (func (- a 1) (- b 1) (- c 1)) */
{
  const s7_pointer args = cdr(sc->code);
  const s7_pointer func = opt1_lambda(sc->code);
  gc_protect_2_via_stack(sc, fx_call(sc, args), fx_call(sc, cdr(args)));
  make_let_with_three_slots(sc, func, gc_protected1(sc), gc_protected2(sc), fx_call(sc, cddr(args)));
  unstack_gc_protect(sc);
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin(sc);
}

static void op_closure_4a(s7_scheme *sc)               /* sass, sc->code: (reinvert 12 vector->list... */
{
  s7_pointer args = cdr(sc->code);
  const s7_pointer func = opt1_lambda(sc->code);
  gc_protect_2_via_stack(sc, fx_call(sc, args), fx_call(sc, cddr(args)));
  args = cdr(args);
  set_gc_protected3(sc, fx_call(sc, args));
  make_let_with_four_slots(sc, func, gc_protected1(sc), gc_protected3(sc), gc_protected2(sc), fx_call(sc, cddr(args)));
  unstack_gc_protect(sc);
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin(sc);
}

static void op_closure_na(s7_scheme *sc)             /* sc->code: (f1 0 "a" L1 V1 S1 H1 E1) */
{
  const s7_pointer exprs = cdr(sc->code);         /* "n" = opt3_arglen(exprs), mostly 5 in lt, 6 in tlet */
  const s7_pointer func = opt1_lambda(sc->code);
  const s7_pointer pars = closure_pars(func);
  const s7_pointer let = inline_make_let(sc, closure_let(func));
  s7_pointer slot, last_slot;
  sc->z = let;
  sc->value = fx_call(sc, exprs);
  new_cell_unchecked(sc, last_slot, T_SLOT);
  slot_set_symbol_and_value(last_slot, car(pars), sc->value);
  slot_set_next(last_slot, let_slots(let));   /* i.e. slot_end */
  let_set_slots(let, last_slot);
  for (s7_pointer par = cdr(pars), expr = cdr(exprs); is_pair(par); par = cdr(par), expr = cdr(expr))
    {
      sc->value = fx_call(sc, expr);        /* before new_cell since it might call the GC */
      new_cell(sc, slot, T_SLOT);           /* args < GC_TRIGGER checked in optimizer, but we're calling fx_call? */
      slot_set_symbol_and_value(slot, car(par), sc->value);
      /* setting up the let might use unrelated-but-same-name symbols, so wait to set the symbol ids */
      slot_set_next(slot, slot_end);
      slot_set_next(last_slot, slot);
      last_slot = slot;
    }
  set_curlet(sc, let);
  sc->z = sc->unused;
  let_set_id(let, ++sc->let_number);
  for (s7_pointer slot1 = let_slots(let); is_not_slot_end(slot1); slot1 = next_slot(slot1))
    {
      symbol_set_local_slot(slot_symbol(slot1), let_id(let), slot1);
      set_local(slot_symbol(slot1));
    }
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin(sc);
}

static bool check_closure_sym(s7_scheme *sc, int32_t args)
{
  /* can't use closure_is_fine -- (lambda args 1) and (lambda (name . args) 1) are both arity -1 for the internal arity checkers! */
  if ((symbol_ctr(car(sc->code)) != 1) ||
      (local_value_unchecked(car(sc->code)) != opt1_lambda_unchecked(sc->code)))
    {
      const s7_pointer func = lookup_unexamined(sc, car(sc->code));
      if ((func != opt1_lambda_unchecked(sc->code)) &&
	  ((!func) ||
	   ((low_type_bits(func) & (TYPE_MASK | T_SAFE_CLOSURE)) != T_CLOSURE) ||
	   (((args == 1) && (!is_symbol(closure_pars(func)))) ||
	    ((args == 2) && ((!is_pair(closure_pars(func))) || (!is_symbol(cdr(closure_pars(func)))))))))
	{
	  sc->last_function = func;
	  return(false);
	}
      set_opt1_lambda(sc->code, func);
    }
  return(true);
}

static void op_any_closure_sym(s7_scheme *sc) /* for (lambda a ...) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  s7_pointer old_args = cdr(sc->code); /* args aren't evaluated yet */
  const s7_int num_args = opt3_arglen(old_args);

  if (num_args == 1)
    set_curlet(sc, inline_make_let_with_slot(sc, closure_let(func), closure_pars(func),
					     ((is_safe_closure(func)) && (!sc->debug_or_profile)) ?
					     set_plist_1(sc, fx_call(sc, old_args)) : list_1(sc, sc->value = fx_call(sc, old_args))));
  else
    if (num_args == 2)
      {
	gc_protect_via_stack(sc, fx_call(sc, old_args)); /* not sc->value as GC protection! -- fx_call below can clobber it */
	sc->args = fx_call(sc, cdr(old_args));
	set_curlet(sc, inline_make_let_with_slot(sc, closure_let(func), closure_pars(func),
					         ((is_safe_closure(func)) && (!sc->debug_or_profile)) ?
					         set_plist_2(sc, gc_protected1(sc), sc->args) : list_2(sc, gc_protected1(sc), sc->args)));
	unstack_gc_protect(sc);
      }
    else
      if (num_args == 0)
	set_curlet(sc, inline_make_let_with_slot(sc, closure_let(func), closure_pars(func), sc->nil));
      else
	{
	  sc->args = make_list(sc, num_args, sc->unused);
	  for (s7_pointer p = sc->args; is_pair(p); p = cdr(p), old_args = cdr(old_args))
	    set_car(p, fx_call(sc, old_args));
	  set_curlet(sc, make_let_with_slot(sc, closure_let(func), closure_pars(func), sc->args));
	}
  sc->code = T_Pair(closure_body(func));
}

static void op_any_closure_a_sym(s7_scheme *sc) /* for (lambda (a . b) ...) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  s7_pointer old_args = cdr(sc->code);
  const s7_int num_args = opt3_arglen(old_args);
  const s7_pointer func_pars = closure_pars(func);

  if (num_args == 1)
    set_curlet(sc, make_let_with_two_slots(sc, closure_let(func), car(func_pars), sc->value = fx_call(sc, old_args), cdr(func_pars), sc->nil));
  else
    {
      gc_protect_via_stack(sc, fx_call(sc, old_args)); /* not sc->value as GC protection! -- fx_call below can clobber it */
      if (num_args == 2)
	{
	  sc->args = fx_call(sc, cdr(old_args));
	  set_curlet(sc, inline_make_let_with_two_slots(sc, closure_let(func), car(func_pars), gc_protected1(sc), cdr(func_pars), list_1(sc, sc->args)));
	}
      else
	{
	  sc->args = make_list(sc, num_args - 1, sc->unused);
	  old_args = cdr(old_args);
	  for (s7_pointer p = sc->args; is_pair(p); p = cdr(p), old_args = cdr(old_args))
	    set_car(p, fx_call(sc, old_args));
	  set_curlet(sc, make_let_with_two_slots(sc, closure_let(func), car(func_pars), gc_protected1(sc), cdr(func_pars), sc->args));
	}
      unstack_gc_protect(sc);
    }
  sc->code = T_Pair(closure_body(func));
}


/* ---------------- tc/rec ---------------- */

#if S7_DEBUGGING
#define TC_REC_SIZE NUM_OPS
#define TC_REC_LOW_OP OP_TC_AND_A_OR_A_LA

static void init_tc_rec(s7_scheme *sc)
{
  sc->tc_rec_calls = (int *)Calloc(TC_REC_SIZE, sizeof(int));
  add_saved_pointer(sc, sc->tc_rec_calls);
}

static s7_pointer g_report_missed_calls(s7_scheme *sc, s7_pointer args)
{
  for (int32_t i = TC_REC_LOW_OP; i < NUM_OPS; i++)
    if (sc->tc_rec_calls[i] == 0)
      fprintf(stderr, "%s missed\n", op_names[i]);
  return(sc->F);
}

static void tick_tc(s7_scheme *sc, int32_t op)
{
  sc->tc_rec_calls[op]++;
}
#else
#define tick_tc(Sc, Op)
#endif

/* op_tc_case */
static bool op_tc_case_la(s7_scheme *sc, s7_pointer code, int vars)
{
  /* opt1_any(clause) = key, has_tc(arg) = is tc call, opt2_any(clause) = result: has_tc(la arg) has_fx(val) or ((...)...) */
  #define case_clause_key(p) opt1_any(p)
  #define case_clause_result(p) opt2_any(p)
  const s7_pointer clauses = cddr(code), la_slot = let_slots(sc->curlet), selp = cdr(code);
  s7_pointer endp;
  const s7_pointer l2a_slot = (vars == 1) ? NULL : next_slot(la_slot);
  const s7_pointer l3a_slot = (vars <= 2) ? NULL : next_slot(l2a_slot);
  const s7_int len = opt3_arglen(cdr(code));
  tick_tc(sc, (vars == 1) ? OP_TC_CASE_LA : ((vars == 2) ? OP_TC_CASE_L2A : OP_TC_CASE_L3A));

  if (len == 3)
    {
      while (true)
	{
	  const s7_pointer selector = fx_call(sc, selp);
	  if (selector == case_clause_key(clauses))
	    endp = case_clause_result(clauses);
	  else
	    {
	      s7_pointer p = cdr(clauses);
	      endp = (selector == case_clause_key(p)) ? case_clause_result(p) : case_clause_result(cdr(p)); /* there's always an else */
	    }
	  if (has_tc(endp))
	    {
	      slot_set_value(la_slot, fx_call(sc, cdr(endp)));
	      if (vars > 1) slot_set_value(l2a_slot, fx_call(sc, cddr(endp)));
	      if (vars > 2) slot_set_value(l3a_slot, fx_call(sc, cdddr(endp)));
	    }
	  else break;
	}}
  else
    while (true)
      {
	const s7_pointer selector = fx_call(sc, selp);
	s7_pointer p;
	for (p = clauses; is_pair(cdr(p)); p = cdr(p))
	  if (selector == case_clause_key(p)) {endp = case_clause_result(p); goto CASE_ALA_END;}
	endp = case_clause_result(p); /* else clause */
      CASE_ALA_END:
	if (has_tc(endp))
	  {
	    slot_set_value(la_slot, fx_call(sc, cdr(endp)));
	    if (vars > 1) slot_set_value(l2a_slot, fx_call(sc, cddr(endp)));
	    if (vars > 2) slot_set_value(l3a_slot, fx_call(sc, cdddr(endp)));
	  }
	else break;
      }
  if (has_fx(endp))
    {
      sc->value = fx_call(sc, endp);
      return(true); /* continue */
    }
  sc->code = endp;
  return(false);    /* goto BEGIN (not like op_tc_z below) */
}

s7_pointer fx_tc_case_la(s7_scheme *sc, s7_pointer arg)
{
  op_tc_case_la(sc, arg, 1);
  return(sc->value);
}

s7_pointer fx_tc_case_l2a(s7_scheme *sc, s7_pointer arg)
{
  op_tc_case_la(sc, arg, 2);
  return(sc->value);
}

s7_pointer fx_tc_case_l3a(s7_scheme *sc, s7_pointer arg)
{
  op_tc_case_la(sc, arg, 3);
  return(sc->value);
}


/* op_tc_when_la|l2a|l3a */
s7_pointer op_tc_when_la(s7_scheme *sc, s7_pointer code)
{
  const bool when_case = (!true_is_done(code));
  const s7_pointer if_test = cadr(code), body = cddr(code), la_slot = let_slots(sc->curlet);
  const s7_function tf = fx_proc(cdr(code));
  const s7_pointer la_call = opt3_pair(code);
  const s7_pointer la = cdar(la_call);
  tick_tc(sc, OP_TC_WHEN_LA);
  while ((tf(sc, if_test) != sc->F) == when_case)
    {
      for (s7_pointer p = body; p != la_call; p = cdr(p)) fx_call(sc, p);
      slot_set_value(la_slot, fx_call(sc, la));
    }
  return(sc->unspecified);
}

s7_pointer op_tc_when_l2a(s7_scheme *sc, s7_pointer code)
{
  const bool when_case = (!true_is_done(code));
  const s7_pointer if_test = cadr(code), body = cddr(code), la_slot = let_slots(sc->curlet);
  const s7_function tf = fx_proc(cdr(code));
  const s7_pointer la_call = opt3_pair(code);
  const s7_pointer la = cdar(la_call);
  const s7_pointer l2a = cdr(la);
  const s7_pointer l2a_slot = next_slot(la_slot);
  tick_tc(sc, OP_TC_WHEN_L2A);
  while ((tf(sc, if_test) != sc->F) == when_case)
    {
      for (s7_pointer p = body; p != la_call; p = cdr(p)) fx_call(sc, p);
      sc->rec_p1 = fx_call(sc, la);
      slot_set_value(l2a_slot, fx_call(sc, l2a));
      slot_set_value(la_slot, sc->rec_p1);
    }
  sc->rec_p1 = sc->unused;
  return(sc->unspecified);
}

s7_pointer op_tc_when_l3a(s7_scheme *sc, s7_pointer code)
{
  const bool when_case = (!true_is_done(code));
  const s7_pointer if_test = cadr(code), body = cddr(code), la_slot = let_slots(sc->curlet);
  const s7_function tf = fx_proc(cdr(code));
  const s7_pointer la_call = opt3_pair(code);
  const s7_pointer la = cdar(la_call);
  const s7_pointer l2a = cdr(la);
  const s7_pointer l3a = cdr(l2a);
  const s7_pointer l2a_slot = next_slot(la_slot);
  const s7_pointer l3a_slot = next_slot(l2a_slot);
  tick_tc(sc, OP_TC_WHEN_L3A);
  while ((tf(sc, if_test) != sc->F) == when_case)
    {
      for (s7_pointer p = body; p != la_call; p = cdr(p)) fx_call(sc, p);
      sc->rec_p1 = fx_call(sc, la);
      sc->rec_p2 = fx_call(sc, l2a);
      slot_set_value(l3a_slot, fx_call(sc, l3a));
      slot_set_value(l2a_slot, sc->rec_p2);
      slot_set_value(la_slot, sc->rec_p1);
    }
  sc->rec_p1 = sc->unused;
  return(sc->unspecified);
}


static bool op_tc_z(s7_scheme *sc, s7_pointer expr)
{
  if (has_fx(expr))
    {
      sc->value = fx_call(sc, expr);
      return(true);
    }
  sc->code = car(expr);
  return(false);
}

/* tc_if_a_z_la|la2|la3 */
static bool op_tc_if_a_z_la(s7_scheme *sc, s7_pointer code)
{
  const bool true_quits = true_is_done(code);
  const s7_pointer la_slot = let_slots(sc->curlet);
  const s7_pointer if_test = rec_test_clause(code);
  const s7_pointer if_done = rec_done_clause(code);
  const s7_pointer la = rec_call_clause(code);
  tick_tc(sc, OP_TC_IF_A_Z_LA);
  if (is_t_integer(slot_value(la_slot)))
    {
      sc->pc = 0;
      if (bool_optimize(sc, if_test))
	{
	  opt_info *o = sc->opts[0], *o1 = sc->opts[sc->pc];
	  if (int_optimize(sc, la))
	    {
	      s7_pointer val = make_mutable_integer(sc, integer(slot_value(la_slot)));
	      slot_set_value(la_slot, val);
	      while (q_call(o).fb(o) != true_quits) {set_integer(val, q_call(o1).fi(o1));}
	      return(op_tc_z(sc, if_done));
	    }}}
  if (fx_proc(la) == fx_cdr_t)
    while ((fx_call(sc, if_test) != sc->F) != true_quits)
      {
	if (!is_pair(slot_value(la_slot)))
	  sole_arg_wrong_type_error_nr(sc, sc->cdr_symbol, slot_value(la_slot), sc->type_names[T_PAIR]);
	slot_set_value(la_slot, cdr(slot_value(la_slot)));
      }
  else while ((fx_call(sc, if_test) != sc->F) != true_quits) {slot_set_value(la_slot, fx_call(sc, la));}
  return(op_tc_z(sc, if_done));
}

s7_pointer fx_tc_if_a_z_la(s7_scheme *sc, s7_pointer arg)
{
  op_tc_if_a_z_la(sc, arg);
  return(sc->value);
}

static bool op_tc_if_a_z_l2a(s7_scheme *sc, s7_pointer code)
{
  const bool true_quits = true_is_done(code);
  const s7_pointer la_slot = let_slots(sc->curlet);
  s7_function tf;
  s7_pointer if_test = rec_test_clause(code);
  const s7_pointer if_done = rec_done_clause(code);
  const s7_pointer la = rec_call_clause(code);
  const s7_pointer l2a = cdr(la);
  const s7_pointer l2a_slot = next_slot(la_slot);
  tick_tc(sc, OP_TC_IF_A_Z_L2A);
  if (!no_bool_opt(code))
    {
      sc->pc = 0;
      if (bool_optimize(sc, if_test))
	{
	  opt_info *o = sc->opts[0], *o1 = sc->opts[sc->pc], *o2;
	  const int32_t start_pc = sc->pc;
	  if ((is_t_integer(slot_value(la_slot))) &&
	      (is_t_integer(slot_value(l2a_slot))))
	    {
	      if (int_optimize(sc, la))
		{
		  o2 = sc->opts[sc->pc];
		  if (int_optimize(sc, l2a))
		    {
		      s7_int (*fi1)(opt_info *o) = q_call(o1).fi;
		      s7_int (*fi2)(opt_info *o) = q_call(o2).fi;
		      bool (*fb)(opt_info *o) = q_call(o).fb;
		      const s7_pointer val1 = make_mutable_integer(sc, integer(slot_value(la_slot)));
		      s7_pointer val2;
		      slot_set_value(la_slot, val1);
		      slot_set_value(l2a_slot, val2 = make_mutable_integer(sc, integer(slot_value(l2a_slot))));
		      if ((true_quits) &&
			  ((fb == opt_b_ii_sc_lt) || (fb == opt_b_ii_sc_lt_0)) &&
			  (fi1 == opt_i_ii_sc_sub))
			{ /* trclo: (if (< i 0) sum (loop (- i 1) (+ i sum))) */
			  s7_int lim = q_arg2(o).i, m = q_arg2(o1).i;
			  s7_pointer slot1 = q_arg1(o).p, slot2 = q_arg1(o1).p;
			  while (integer(slot_value(slot1)) >= lim)
			    {
			      s7_int i1 = integer(slot_value(slot2)) - m;
			      set_integer(val2, fi2(o2));
			      set_integer(val1, i1);
			    }}
		      else /* s7test: (let facter ((n n0) (result 1)) (if (= n 0) result (facter (- n 1) (* n result))) */
			while (fb(o) != true_quits)
			  {
			    s7_int i1 = fi1(o1);
			    set_integer(val2, fi2(o2));
			    set_integer(val1, i1);
			  }
		      return(op_tc_z(sc, if_done));
		    }}}

	  if ((is_t_real(slot_value(la_slot))) &&
	      (is_t_real(slot_value(l2a_slot))))
	    {
	      sc->pc = start_pc;
	      if (float_optimize(sc, la))
		{
		  o2 = sc->opts[sc->pc];
		  if (float_optimize(sc, l2a))
		    {
		      s7_double (*fd1)(opt_info *o) = q_call(o1).fd;
		      s7_double (*fd2)(opt_info *o) = q_call(o2).fd;
		      bool (*fb)(opt_info *o) = q_call(o).fb;
		      const s7_pointer val1 = make_mutable_real(sc, real(slot_value(la_slot)));
		      const s7_pointer val2 = make_mutable_real(sc, real(slot_value(l2a_slot)));
		      slot_set_value(la_slot, val1);
		      slot_set_value(l2a_slot, val2);
		      if ((true_quits) &&
			  (fb == opt_b_dd_sc_lt) &&
			  (fd1 == opt_d_dd_sc_sub))
			{ /* trclo: (if (< i 0.0) sum (loop (- i 1.0) (+ i sum))) */
			  s7_double lim = q_arg2(o).x;
			  s7_double m = q_arg2(o1).x;
			  s7_pointer slot1 = q_arg1(o).p;
			  s7_pointer slot2 = q_arg1(o1).p;
			  while (real(slot_value(slot1)) >= lim)
			    {
			      s7_double x1 = real(slot_value(slot2)) - m;
			      set_real(val2, fd2(o2));
			      set_real(val1, x1);
			    }}
		      else /* trclo: (if (>= i 0.0) (loop (- i 1.0) (+ i sum)) sum) */
			while (fb(o) != true_quits)
			  {
			    s7_double x1 = fd1(o1);
			    set_real(val2, fd2(o2));
			    set_real(val1, x1);
			  }
		      clear_mutable_number(val1);
		      clear_mutable_number(val2);
		      return(op_tc_z(sc, if_done));
		    }}}}
      set_no_bool_opt(code);
    }
  tf = fx_proc(if_test);
  if_test = car(if_test);
  if (true_quits)
    {
      if ((fx_proc(la) == fx_cdr_t) && (is_pair(slot_value(la_slot))))
	{
	  if ((fx_proc(l2a) == fx_subtract_u1) && (fn_proc(if_test) == g_num_eq_xi) &&  /* was also (fx_proc(if_test) == fx_num_eq_ui) but we cloberred if_test above */
	      (is_t_integer(slot_value(l2a_slot))))
	    { /* list-tail ferchrissake */
	      const s7_int end = integer(caddr(if_test));
	      s7_pointer lst = slot_value(la_slot);
	      for (s7_int start = integer(slot_value(l2a_slot)); start > end; start--)
		lst = cdr(lst);
	      slot_set_value(la_slot, lst);
	      return(op_tc_z(sc, if_done));
	    }
	  if (tf == fx_is_null_t)
	    {
	      do {
		s7_pointer p;
		if (is_pair(slot_value(la_slot))) /* needed if improper list passed here */
		  p = cdr(slot_value(la_slot));
		else sole_arg_wrong_type_error_nr(sc, sc->cdr_symbol, slot_value(la_slot), sc->type_names[T_PAIR]);
		slot_set_value(l2a_slot, fx_call(sc, l2a));
		slot_set_value(la_slot, p);
	      } while (!is_null(slot_value(la_slot)));
	      return(op_tc_z(sc, if_done));
	    }}
      while (tf(sc, if_test) == sc->F)
	{
	  sc->rec_p1 = fx_call(sc, la);
	  slot_set_value(l2a_slot, fx_call(sc, l2a));
	  slot_set_value(la_slot, sc->rec_p1);
	}}
  else
    {
      if ((tf == fx_is_pair_t) && (fx_proc(la) == fx_cdr_t) && (is_pair(slot_value(la_slot))))
	{
	  /* we need to save la new value before getting the new l2a value since l2a might refer to the current la value or vice versa */
	  do {
	    s7_pointer p = cdr(slot_value(la_slot));
	    slot_set_value(l2a_slot, fx_call(sc, l2a));
	    slot_set_value(la_slot, p);
	  } while (is_pair(slot_value(la_slot)));
	  return(op_tc_z(sc, if_done));
	}
      while (tf(sc, if_test) != sc->F)
	{
	  sc->rec_p1 = fx_call(sc, la);
	  slot_set_value(l2a_slot, fx_call(sc, l2a));
	  slot_set_value(la_slot, sc->rec_p1);
	}}
  return(op_tc_z(sc, if_done));
}

s7_pointer fx_tc_if_a_z_l2a(s7_scheme *sc, s7_pointer arg)
{
  op_tc_if_a_z_l2a(sc, arg);
  sc->rec_p1 = sc->unused;
  return(sc->value);
}

static bool op_tc_if_a_z_l3a(s7_scheme *sc, s7_pointer code)
{
  const bool true_quits = true_is_done(code);
  const s7_pointer la_slot = let_slots(sc->curlet);
  s7_pointer if_test = rec_test_clause(code);
  const s7_pointer if_done = rec_done_clause(code);
  const s7_pointer la = rec_call_clause(code);
  const s7_pointer l2a = cdr(la);
  const s7_pointer l3a = cdr(l2a);
  const s7_pointer l2a_slot = next_slot(la_slot);
  const s7_pointer l3a_slot = next_slot(l2a_slot);
  const s7_function tf = fx_proc(if_test);
  tick_tc(sc, OP_TC_IF_A_Z_L3A);
  if_test = car(if_test);
  while ((tf(sc, if_test) != sc->F) != true_quits)
    {
      sc->rec_p1 = fx_call(sc, la);
      sc->rec_p2 = fx_call(sc, l2a);
      slot_set_value(l3a_slot, fx_call(sc, l3a));
      slot_set_value(l2a_slot, sc->rec_p2);
      slot_set_value(la_slot, sc->rec_p1);
    }
  return(op_tc_z(sc, if_done));
}

s7_pointer fx_tc_if_a_z_l3a(s7_scheme *sc, s7_pointer arg)
{
  op_tc_if_a_z_l3a(sc, arg);
  sc->rec_p1 = sc->unused;
  sc->rec_p2 = sc->unused;
  return(sc->value);
}


s7_pointer op_tc_and_a_or_a_la(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer fx_and = cdr(code), la_slot = let_slots(sc->curlet);
  const s7_pointer fx_or = cdadr(fx_and);
  const s7_pointer fx_la = cdadr(fx_or);
  tick_tc(sc, OP_TC_AND_A_OR_A_LA);  /* cell_optimize here is slower! */
  while (true)
    {
      s7_pointer p;
      if (fx_call(sc, fx_and) == sc->F) return(sc->F);
      p = fx_call(sc, fx_or);
      if (p != sc->F) return(p);
      slot_set_value(la_slot, fx_call(sc, fx_la));
    }
  return(sc->F);
}

s7_pointer op_tc_or_a_and_a_la(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer fx_or = cdr(code), la_slot = let_slots(sc->curlet);
  const s7_pointer fx_and = cdadr(fx_or);
  const s7_pointer fx_la = cdadr(fx_and);
  tick_tc(sc, OP_TC_OR_A_AND_A_LA);
  while (true)
    {
      s7_pointer result = fx_call(sc, fx_or);
      if (result != sc->F) return(result);
      if (fx_call(sc, fx_and) == sc->F) return(sc->F);
      slot_set_value(la_slot, fx_call(sc, fx_la));
    }
  return(sc->F);
}

s7_pointer op_tc_and_a_or_a_a_la(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer fx_and = cdr(code), la_slot = let_slots(sc->curlet);
  const s7_pointer fx_or1 = cdadr(fx_and);
  const s7_pointer fx_or2 = cdr(fx_or1);
  const s7_pointer fx_la = cdadr(fx_or2);
  tick_tc(sc, OP_TC_AND_A_OR_A_A_LA);
  while (true)
    {
      s7_pointer p;
      if (fx_call(sc, fx_and) == sc->F) return(sc->F);
      p = fx_call(sc, fx_or1);
      if (p != sc->F) return(p);
      p = fx_call(sc, fx_or2);
      if (p != sc->F) return(p);
      slot_set_value(la_slot, fx_call(sc, fx_la));
    }
  return(sc->F);
}

s7_pointer op_tc_or_a_and_a_a_la(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer fx_or = cdr(code), la_slot = let_slots(sc->curlet);
  const s7_pointer fx_and1 = cdadr(fx_or);
  const s7_pointer fx_and2 = cdr(fx_and1);
  const s7_pointer fx_la = cdadr(fx_and2);
  tick_tc(sc, OP_TC_OR_A_AND_A_A_LA);
  while (true)
    {
      s7_pointer result = fx_call(sc, fx_or);
      if (result != sc->F) return(result);
      if ((fx_call(sc, fx_and1) == sc->F) ||
	  (fx_call(sc, fx_and2) == sc->F))
	return(sc->F);
      slot_set_value(la_slot, fx_call(sc, fx_la));
    }
  return(sc->F);
}

s7_pointer op_tc_or_a_a_and_a_a_la(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer fx_or1 = cdr(code), la_slot = let_slots(sc->curlet);
  const s7_pointer fx_or2 = cdr(fx_or1);
  const s7_pointer fx_and1 = cdadr(fx_or2);
  const s7_pointer fx_and2 = cdr(fx_and1);
  const s7_pointer fx_la = cdadr(fx_and2);
  tick_tc(sc, OP_TC_OR_A_A_AND_A_A_LA);
  while (true)
    {
      s7_pointer result = fx_call(sc, fx_or1);
      if (result != sc->F) return(result);
      result = fx_call(sc, fx_or2);
      if (result != sc->F) return(result);
      if (fx_call(sc, fx_and1) == sc->F) return(sc->F);
      if (fx_call(sc, fx_and2) == sc->F) return(sc->F);
      slot_set_value(la_slot, fx_call(sc, fx_la));
    }
  return(sc->F);
}

s7_pointer op_tc_and_a_or_a_l2a(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer fx_and = cdr(code), la_slot = let_slots(sc->curlet);
  const s7_pointer fx_or = cdadr(fx_and);
  const s7_pointer fx_la = cdadr(fx_or);
  const s7_pointer fx_l2a = cdr(fx_la);
  const s7_pointer l2a_slot = next_slot(la_slot);
  tick_tc(sc, OP_TC_AND_A_OR_A_L2A);

  if ((fx_proc(fx_and) == fx_not_is_null_u) && (fx_proc(fx_or) == fx_is_null_t) &&
      (fx_proc(fx_la) == fx_cdr_t) && (fx_proc(fx_l2a) == fx_cdr_u))
    {
      s7_pointer la_val = slot_value(la_slot), l2a_val = slot_value(l2a_slot);
      while (true)
	{
	  if (is_null(l2a_val)) return(sc->F);
	  if (is_null(la_val)) return(sc->T);
	  if (!is_pair(l2a_val)) sole_arg_wrong_type_error_nr(sc, sc->cdr_symbol, l2a_val, sc->type_names[T_PAIR]);
	  if (!is_pair(la_val)) sole_arg_wrong_type_error_nr(sc, sc->cdr_symbol, la_val, sc->type_names[T_PAIR]);
	  la_val = cdr(la_val);
	  l2a_val = cdr(l2a_val);
	}}
  while (true)
    {
      s7_pointer p;
      if (fx_call(sc, fx_and) == sc->F) return(sc->F);
      p = fx_call(sc, fx_or);
      if (p != sc->F) return(p);
      sc->rec_p1 = fx_call(sc, fx_la);
      slot_set_value(l2a_slot, fx_call(sc, fx_l2a));
      slot_set_value(la_slot, sc->rec_p1);
    }
  return(sc->F);
}

s7_pointer op_tc_or_a_and_a_l2a(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer fx_or = cdr(code), la_slot = let_slots(sc->curlet);
  const s7_pointer fx_and = cdadr(fx_or);
  const s7_pointer fx_la = cdadr(fx_and);
  const s7_pointer fx_l2a = cdr(fx_la);
  const s7_pointer l2a_slot = next_slot(la_slot);
  tick_tc(sc, OP_TC_OR_A_AND_A_L2A);
  while (true)
    {
      s7_pointer result = fx_call(sc, fx_or);
      if (result != sc->F) return(result);
      if (fx_call(sc, fx_and) == sc->F) return(sc->F);
      sc->rec_p1 = fx_call(sc, fx_la);
      slot_set_value(l2a_slot, fx_call(sc, fx_l2a));
      slot_set_value(la_slot, sc->rec_p1);
    }
  return(sc->F);
}

s7_pointer op_tc_and_a_or_a_l3a(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer fx_and = cdr(code), la_slot = let_slots(sc->curlet);
  const s7_pointer fx_or = cdadr(fx_and);
  const s7_pointer fx_la = cdadr(fx_or);
  const s7_pointer fx_l2a = cdr(fx_la);
  const s7_pointer fx_l3a = cdr(fx_l2a);
  const s7_pointer l2a_slot = next_slot(la_slot);
  const s7_pointer l3a_slot = next_slot(l2a_slot);
  tick_tc(sc, OP_TC_AND_A_OR_A_L3A);
  while (true)
    {
      s7_pointer p;
      if (fx_call(sc, fx_and) == sc->F) return(sc->F);
      p = fx_call(sc, fx_or);
      if (p != sc->F) return(p);
      sc->rec_p1 = fx_call(sc, fx_la);
      sc->rec_p2 = fx_call(sc, fx_l2a);
      slot_set_value(l3a_slot, fx_call(sc, fx_l3a));
      slot_set_value(l2a_slot, sc->rec_p2);
      slot_set_value(la_slot, sc->rec_p1);
    }
  return(sc->F);
}

s7_pointer op_tc_or_a_and_a_l3a(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer fx_or = cdr(code), la_slot = let_slots(sc->curlet);
  const s7_pointer fx_and = cdadr(fx_or);
  const s7_pointer fx_la = cdadr(fx_and);
  const s7_pointer fx_l2a = cdr(fx_la);
  const s7_pointer fx_l3a = cdr(fx_l2a);
  const s7_pointer l2a_slot = next_slot(la_slot);
  const s7_pointer l3a_slot = next_slot(l2a_slot);
  tick_tc(sc, OP_TC_OR_A_AND_A_L3A);
  while (true)
    {
      s7_pointer result = fx_call(sc, fx_or);
      if (result != sc->F) return(result);
      if (fx_call(sc, fx_and) == sc->F) return(sc->F);
      sc->rec_p1 = fx_call(sc, fx_la);
      sc->rec_p2 = fx_call(sc, fx_l2a);
      slot_set_value(l3a_slot, fx_call(sc, fx_l3a));
      slot_set_value(l2a_slot, sc->rec_p2);
      slot_set_value(la_slot, sc->rec_p1);
    }
  return(sc->F);
}

s7_pointer op_tc_or_a_and_a_a_l3a(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer fx_or = cdr(code), la_slot = let_slots(sc->curlet);
  s7_pointer fx_and1 = opt3_pair(fx_or); /* (or_case) ? cdadr(fx_or) : cdaddr(fx_or); */
  s7_pointer fx_and2 = cdr(fx_and1);
  const s7_pointer fx_la = cdadr(fx_and2);
  const s7_pointer fx_l2a = cdr(fx_la);
  const s7_pointer l2a_slot = next_slot(la_slot);
  const s7_pointer fx_l3a = cdr(fx_l2a);
  const s7_pointer l3a_slot = next_slot(l2a_slot);
  tick_tc(sc, OP_TC_OR_A_AND_A_A_L3A);
  if ((fx_proc(fx_and1) == fx_not_a) && (fx_proc(fx_and2) == fx_not_a))
    {
      fx_and1 = cdar(fx_and1);
      fx_and2 = cdar(fx_and2);
      while (true)
	{
	  s7_pointer result = fx_call(sc, fx_or);
	  if (result != sc->F) return(result);
	  if ((fx_call(sc, fx_and1) != sc->F) || (fx_call(sc, fx_and2) != sc->F)) return(sc->F);
	  sc->rec_p1 = fx_call(sc, fx_la);
	  sc->rec_p2 = fx_call(sc, fx_l2a);
	  slot_set_value(l3a_slot, fx_call(sc, fx_l3a));
	  slot_set_value(la_slot, sc->rec_p1);
	  slot_set_value(l2a_slot, sc->rec_p2);
	}}
  while (true)
    {
      s7_pointer result = fx_call(sc, fx_or);
      if (result != sc->F) return(result);
      if ((fx_call(sc, fx_and1) == sc->F) || (fx_call(sc, fx_and2) == sc->F)) return(sc->F);
      sc->rec_p1 = fx_call(sc, fx_la);
      sc->rec_p2 = fx_call(sc, fx_l2a);
      slot_set_value(l3a_slot, fx_call(sc, fx_l3a));
      slot_set_value(la_slot, sc->rec_p1);
      slot_set_value(l2a_slot, sc->rec_p2);
    }
  return(sc->F);
}

static bool op_tc_if_a_z_if_a_z_la(s7_scheme *sc, s7_pointer code, bool z_first)
{
  s7_pointer if1_test, if1_true, if1_false, if2_test, if2_z, la, endp, la_slot = let_slots(sc->curlet);
  bool tc_and = (car(code) == sc->and_symbol);
  bool tc_cond = (car(code) == sc->cond_symbol);
  tick_tc(sc, OP_TC_IF_A_Z_IF_A_Z_LA);
  if (!tc_cond)                 /* code: (if a1 z1 (if a2 z2 la) or (and a1 (if a2 z la))? */
    {
      if1_test = cdr(code);
      if1_true = (!tc_and) ? cdr(if1_test) : sc->F;
      if1_false = (!tc_and) ? cadr(if1_true) : cadr(if1_test);
      if2_test = cdr(if1_false);
      if2_z = (z_first) ? cdr(if2_test) : cddr(if2_test);
      la = (z_first) ? cdaddr(if2_test) : cdadr(if2_test);
    }
  else
    {
      if1_test = cadr(code);    /* code: (cond (a1 z1) (a2 z2|la) (else la|z3)) */
      if1_true = cdr(if1_test);
      if1_false = caddr(code);  /* (a2 z2|la) */
      if2_test = if1_false;
      if2_z = (z_first) ? cdr(if2_test) : cdr(cadddr(code));
      la = (z_first) ? cdadr(cadddr(code)) : cdadr(caddr(code));
    }
  if (is_t_integer(slot_value(la_slot)))
    {
      opt_info *o = sc->opts[0];
      sc->pc = 0;
      if (bool_optimize_nw(sc, if1_test))
 	{
	  opt_info *o1 = sc->opts[sc->pc];
  	  if (bool_optimize_nw(sc, if2_test))
  	    {
  	      opt_info *o2 = sc->opts[sc->pc];
  	      if (int_optimize(sc, la))
  		{
  		  s7_pointer val = make_mutable_integer(sc, integer(slot_value(la_slot)));
  		  slot_set_value(la_slot, val);
  		  if (tc_and)
  		    while (true)
  		      {
 			if (!q_call(o).fb(o)) {sc->value = sc->F; return(true);}
 			if (q_call(o1).fb(o1) == z_first) {endp = if2_z; break;}
 			set_integer(val, q_call(o2).fi(o2));
 		      }
  		  else
  		    while (true)
  		      {
 			if (q_call(o).fb(o)) {endp = if1_true; break;}
 			if (q_call(o1).fb(o1) == z_first) {endp = if2_z; break;}
 			set_integer(val, q_call(o2).fi(o2));
 		      }
  		  return(op_tc_z(sc, endp));
  		}}}}
  while (true)
    {
      if ((fx_call(sc, if1_test) == sc->F) == tc_and) {if (tc_and) {sc->value = sc->F; return(true);} else {endp = if1_true; break;}}
      if ((fx_call(sc, if2_test) == sc->F) != z_first) {endp = if2_z; break;}
      slot_set_value(la_slot, fx_call(sc, la));
    }
  return(op_tc_z(sc, endp));
}

s7_pointer fx_tc_if_a_z_if_a_z_la(s7_scheme *sc, s7_pointer arg)
{
  op_tc_if_a_z_if_a_z_la(sc, arg, true);
  return(sc->value);
}

s7_pointer fx_tc_if_a_z_if_a_la_z(s7_scheme *sc, s7_pointer arg)
{
  tick_tc(sc, OP_TC_IF_A_Z_IF_A_LA_Z);
  op_tc_if_a_z_if_a_z_la(sc, arg, false);
  return(sc->value);
}

s7_pointer fx_tc_and_a_if_a_z_la(s7_scheme *sc, s7_pointer arg)
{
  tick_tc(sc, OP_TC_AND_A_IF_A_Z_LA);
  op_tc_if_a_z_if_a_z_la(sc, arg, true);
  return(sc->value);
}

s7_pointer fx_tc_and_a_if_a_la_z(s7_scheme *sc, s7_pointer arg)
{
  tick_tc(sc, OP_TC_AND_A_IF_A_LA_Z);
  op_tc_if_a_z_if_a_z_la(sc, arg, false);
  return(sc->value);
}

static bool op_tc_if_a_z_if_a_z_l2a(s7_scheme *sc, s7_pointer code)
{
  const bool cond = (car(code) == sc->cond_symbol);
  s7_pointer if2_test, if2_true, la, l2a, l2a_slot, endp, slot1;
  const s7_pointer la_slot = let_slots(sc->curlet);
  const s7_pointer if1_test = (cond) ? cadr(code) : cdr(code);
  const s7_pointer if1_true = cdr(if1_test);
  tick_tc(sc, OP_TC_IF_A_Z_IF_A_Z_L2A);
  if2_test = (cond) ? caddr(code) : cdadr(if1_true);
  if2_true = cdr(if2_test);
  la = (cond) ? opt3_pair(code) : cdadr(if2_true);  /* cdadr(cadddr(code)) */
  l2a = cdr(la);
  l2a_slot = next_slot(la_slot);
  slot1 = (fx_proc(if1_test) == fx_is_null_t) ? la_slot : ((fx_proc(if1_test) == fx_is_null_u) ? l2a_slot : NULL);
  if (slot1)
    {
      if ((slot1 == l2a_slot) && (fx_proc(if2_test) == fx_is_null_t) && (fx_proc(la) == fx_cdr_t) && (fx_proc(l2a) == fx_cdr_u) &&
	  (is_boolean(car(if1_true))) && (is_boolean(car(if2_true))))
	{ /* ugly... */
	  s7_pointer la_val = slot_value(la_slot), l2a_val = slot_value(l2a_slot);
	  while (true)
	    {
	      if (is_null(l2a_val)) {sc->value = car(if1_true); return(true);}
	      if (is_null(la_val)) {sc->value = car(if2_true); return(true);}
	      if (!is_pair(l2a_val)) sole_arg_wrong_type_error_nr(sc, sc->cdr_symbol, l2a_val, sc->type_names[T_PAIR]);
	      if (!is_pair(la_val)) sole_arg_wrong_type_error_nr(sc, sc->cdr_symbol, la_val, sc->type_names[T_PAIR]);
	      la_val = cdr(la_val);
	      l2a_val = cdr(l2a_val);
	    }}
      while (true)
	{
	  if (is_null(slot_value(slot1))) {endp = if1_true; break;}
	  if (fx_call(sc, if2_test) != sc->F) {endp = if2_true; break;}
	  sc->rec_p1 = fx_call(sc, la);
	  slot_set_value(l2a_slot, fx_call(sc, l2a));
	  slot_set_value(la_slot, sc->rec_p1);
	}}
  else
    while (true)
      {
	if (fx_call(sc, if1_test) != sc->F) {endp = if1_true; break;}
	if (fx_call(sc, if2_test) != sc->F) {endp = if2_true; break;}
	sc->rec_p1 = fx_call(sc, la);
	slot_set_value(l2a_slot, fx_call(sc, l2a));
	slot_set_value(la_slot, sc->rec_p1);
      }
  return(op_tc_z(sc, endp));
}

s7_pointer fx_tc_if_a_z_if_a_z_l2a(s7_scheme *sc, s7_pointer arg)
{
  op_tc_if_a_z_if_a_z_l2a(sc, arg);
  sc->rec_p1 = sc->unused;
  return(sc->value);
}

static bool op_tc_if_a_z_if_a_l2a_z(s7_scheme *sc, s7_pointer code)
{
  bool cond = car(code) == sc->cond_symbol;
  s7_pointer if2_test, if2_true, if2_false, la, l2a, l2a_slot, endp;
  const s7_pointer la_slot = let_slots(sc->curlet);
  const s7_pointer if1_test = (cond) ? cadr(code) : cdr(code);
  const s7_pointer if1_true = cdr(if1_test);
  if2_test = (cond) ? caddr(code) : cdadr(if1_true);
  if2_true = cdr(if2_test);
  if2_false = (cond) ? cdr(cadddr(code)) : cdr(if2_true);
  la = (cond) ? opt3_pair(code) : cdar(if2_true); /* cdadr(caddr(code)) */
  l2a = cdr(la);
  l2a_slot = next_slot(la_slot);
  while (true)
    {
      if (fx_call(sc, if1_test) != sc->F) {endp = if1_true; break;}
      if (fx_call(sc, if2_test) == sc->F) {endp = if2_false; break;}
      sc->rec_p1 = fx_call(sc, la);
      slot_set_value(l2a_slot, fx_call(sc, l2a));
      slot_set_value(la_slot, sc->rec_p1);
    }
  return(op_tc_z(sc, endp));
}

s7_pointer fx_tc_if_a_z_if_a_l2a_z(s7_scheme *sc, s7_pointer arg)
{
  tick_tc(sc, OP_TC_IF_A_Z_IF_A_L2A_Z);
  op_tc_if_a_z_if_a_l2a_z(sc, arg);
  sc->rec_p1 = sc->unused;
  return(sc->value);
}

static bool op_tc_if_a_z_if_a_l3a_l3a(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer if1_test = cdr(code);
  s7_pointer endp;
  const s7_pointer la_slot = let_slots(sc->curlet);
  const s7_pointer if1_true = cdr(if1_test);
  const s7_pointer if1_false = cadr(if1_true);
  const s7_pointer if2_test = cdr(if1_false);
  const s7_pointer if2_true = cdr(if2_test);
  const s7_pointer if2_false = cdr(if2_true);
  const s7_pointer la1 = cdar(if2_true);
  const s7_pointer la2 = cdar(if2_false);
  const s7_pointer l2a1 = cdr(la1);
  const s7_pointer l2a2 = cdr(la2);
  const s7_pointer l2a_slot = next_slot(la_slot);
  const s7_pointer l3a1 = cdr(l2a1);
  const s7_pointer l3a2 = cdr(l2a2);
  const s7_pointer l3a_slot = next_slot(l2a_slot);
  tick_tc(sc, OP_TC_IF_A_Z_IF_A_L3A_L3A);
  while (true)
    {
      if (fx_call(sc, if1_test) != sc->F) {endp = if1_true; break;}
      if (fx_call(sc, if2_test) != sc->F)
	{
	  sc->rec_p1 = fx_call(sc, la1);
	  sc->rec_p2 = fx_call(sc, l2a1);
	  slot_set_value(l3a_slot, fx_call(sc, l3a1));
	}
      else
	{
	  sc->rec_p1 = fx_call(sc, la2);
	  sc->rec_p2 = fx_call(sc, l2a2);
	  slot_set_value(l3a_slot, fx_call(sc, l3a2));
	}
      slot_set_value(l2a_slot, sc->rec_p2);
      slot_set_value(la_slot, sc->rec_p1);
    }
  return(op_tc_z(sc, endp));
}

s7_pointer fx_tc_if_a_z_if_a_l3a_l3a(s7_scheme *sc, s7_pointer arg)
{
  op_tc_if_a_z_if_a_l3a_l3a(sc, arg);
  sc->rec_p1 = sc->unused;
  sc->rec_p2 = sc->unused;
  return(sc->value);
}

static bool op_tc_if_a_z_if_a_z_l3a(s7_scheme *sc, s7_pointer code, bool zfirst) /* zfirst: z_l3a rather than l3a_z */
{
  const s7_pointer if1_test = cdr(code);
  s7_pointer endp;
  const s7_pointer la_slot = let_slots(sc->curlet);
  const s7_pointer l2a_slot = next_slot(la_slot);
  const s7_pointer l3a_slot = next_slot(l2a_slot);
  const s7_pointer if1_true = cdr(if1_test);
  const s7_pointer if1_false = cadr(if1_true);
  const s7_pointer if2_test = cdr(if1_false);
  const s7_pointer if2_true = cdr(if2_test);
  const s7_pointer if2_false = cdr(if2_true);
  const s7_pointer zendp = (zfirst) ? if2_true : if2_false;
  const s7_pointer la2 = (zfirst) ? cdar(if2_false) : cdar(if2_true);
  const s7_pointer l2a2 = cdr(la2);
  const s7_pointer l3a2 = cdr(l2a2);
  tick_tc(sc, (zfirst) ? OP_TC_IF_A_Z_IF_A_Z_L3A : OP_TC_IF_A_Z_IF_A_L3A_Z);

  while (true)
    {
      if (fx_call(sc, if1_test) != sc->F) {endp = if1_true; break;}
      if ((fx_call(sc, if2_test) != sc->F) == zfirst) {endp = zendp; break;}
      sc->rec_p1 = fx_call(sc, la2);
      sc->rec_p2 = fx_call(sc, l2a2);
      slot_set_value(l3a_slot, fx_call(sc, l3a2));
      slot_set_value(l2a_slot, sc->rec_p2);
      slot_set_value(la_slot, sc->rec_p1);
    }
  return(op_tc_z(sc, endp));
}

s7_pointer fx_tc_if_a_z_if_a_z_l3a(s7_scheme *sc, s7_pointer arg)
{
  op_tc_if_a_z_if_a_z_l3a(sc, arg, true);
  sc->rec_p1 = sc->unused;
  sc->rec_p2 = sc->unused;
  return(sc->value);
}

s7_pointer fx_tc_if_a_z_if_a_l3a_z(s7_scheme *sc, s7_pointer arg)
{
  op_tc_if_a_z_if_a_z_l3a(sc, arg, false);
  sc->rec_p1 = sc->unused;
  sc->rec_p2 = sc->unused;
  return(sc->value);
}

static bool op_tc_let_if_a_z_la(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer body = caddr(code);
  const s7_pointer outer_let = sc->curlet;
  const s7_pointer la_slot = let_slots(outer_let);
  const s7_pointer if_test = cdr(body);
  const s7_pointer if_true = cddr(body);
  const bool wrappable = has_fx(if_true);
  const s7_pointer if_false = cadddr(body);
  const s7_pointer la = cdr(if_false);
  s7_pointer let_var = caadr(code);
  const s7_pointer inner_let = (wrappable) ? wrap_let_with_slot(sc, sc->curlet, car(let_var), fx_call(sc, cdr(let_var))) :
                                       make_let_with_slot(sc, sc->curlet, car(let_var), fx_call(sc, cdr(let_var)));
  const s7_pointer let_slot = let_slots(inner_let);
  tick_tc(sc, OP_TC_LET_IF_A_Z_LA);
  set_curlet(sc, inner_let);
  if (!wrappable) gc_protect_via_stack(sc, inner_let);
  let_var = cdr(let_var);

  while (fx_call(sc, if_test) == sc->F)
    {
      slot_set_value(la_slot, fx_call(sc, la));
      set_curlet(sc, outer_let);
      slot_set_value(let_slot, fx_call(sc, let_var));
      set_curlet(sc, inner_let);
    }
  if (!wrappable) unstack_gc_protect(sc);
  if (!op_tc_z(sc, if_true)) return(false);
  let_set_slots(inner_let, slot_end);
  return(true);
}

s7_pointer fx_tc_let_if_a_z_la(s7_scheme *sc, s7_pointer arg)
{
  op_tc_let_if_a_z_la(sc, arg);
  return(sc->value);
}

static bool op_tc_let_if_a_z_l2a(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer body = caddr(code);
  const s7_pointer outer_let = sc->curlet;
  const s7_pointer la_slot = let_slots(outer_let);
  const s7_pointer l2a_slot = next_slot(la_slot);
  const s7_pointer if_test = cdr(body);
  const s7_pointer if_true = cddr(body);
  const bool wrappable = has_fx(if_true);
  const s7_pointer if_false = cadddr(body);
  const s7_pointer la = cdr(if_false);
  const s7_pointer l2a = cddr(if_false);
  s7_pointer let_var = caadr(code);
  s7_pointer inner_let = (wrappable) ? wrap_let_with_slot(sc, sc->curlet, car(let_var), fx_call(sc, cdr(let_var))) :
                                       make_let_with_slot(sc, sc->curlet, car(let_var), fx_call(sc, cdr(let_var)));
  const s7_pointer let_slot = let_slots(inner_let);
  tick_tc(sc, OP_TC_LET_IF_A_Z_L2A);
  set_curlet(sc, inner_let);
  if (!wrappable) gc_protect_via_stack(sc, inner_let);
  let_var = cdr(let_var);
  if (!no_bool_opt(code))
    {
      sc->pc = 0;
      if (bool_optimize(sc, if_test))
	{
	  opt_info *o = sc->opts[0];
	  opt_info *o1 = sc->opts[sc->pc], *o2, *o3;
	  if ((is_t_integer(slot_value(la_slot))) &&
	      (is_t_integer(slot_value(l2a_slot))))
	    {
	      if (int_optimize(sc, la))
		{
		  o2 = sc->opts[sc->pc];
		  if (int_optimize(sc, l2a))
		    {
		      o3 = sc->opts[sc->pc];
		      set_curlet(sc, outer_let);
		      if (int_optimize(sc, let_var))
			{
			  s7_pointer val1 = make_mutable_integer(sc, integer(slot_value(la_slot)));
			  s7_pointer val2 = make_mutable_integer(sc, integer(slot_value(l2a_slot)));
			  s7_pointer val3 = make_mutable_integer(sc, integer(slot_value(let_slot)));
			  set_curlet(sc, inner_let);
			  slot_set_value(la_slot, val1);
			  slot_set_value(l2a_slot, val2);
			  slot_set_value(let_slot, val3);
			  while (!(q_call(o).fb(o)))
			    {
			      s7_int i1 = q_call(o1).fi(o1);
			      set_integer(val2, q_call(o2).fi(o2));
			      set_integer(val1, i1);
			      set_integer(val3, q_call(o3).fi(o3));
			    }
			  if (!wrappable) unstack_gc_protect(sc);
			  if (!op_tc_z(sc, if_true)) return(false);
			  let_set_slots(inner_let, slot_end);
			  return(true);
			}}}}}
      set_no_bool_opt(code);
    }
  while (fx_call(sc, if_test) == sc->F)
    {
      sc->rec_p1 = fx_call(sc, la);
      slot_set_value(l2a_slot, fx_call(sc, l2a));
      slot_set_value(la_slot, sc->rec_p1);
      set_curlet(sc, outer_let);
      slot_set_value(let_slot, fx_call(sc, let_var));
      set_curlet(sc, inner_let);
    }
  if (!wrappable) unstack_gc_protect(sc);
  if (!op_tc_z(sc, if_true)) return(false);
  let_set_slots(inner_let, slot_end);
  return(true);
}

s7_pointer fx_tc_let_if_a_z_l2a(s7_scheme *sc, s7_pointer arg)
{
  op_tc_let_if_a_z_l2a(sc, arg);
  sc->rec_p1 = sc->unused;
  return(sc->value);
}

s7_pointer op_tc_let_when_l2a(s7_scheme *sc, s7_pointer code)
{
  s7_pointer p, la, l2a, let_var = caadr(code);
  const s7_pointer body = caddr(code), outer_let = sc->curlet;
  const bool when = (car(body) != sc->unless_symbol); /* can also be when or if */
  const s7_pointer if_test = cdr(body);
  const s7_pointer if_true = cddr(body);
  s7_pointer inner_let = wrap_let_with_slot(sc, sc->curlet, car(let_var), fx_call(sc, cdr(let_var)));
  s7_pointer let_slot = let_slots(inner_let);
  tick_tc(sc, OP_TC_LET_WHEN_L2A);

  set_curlet(sc, inner_let);
  let_var = cdr(let_var);
  for (p = if_true; is_pair(cdr(p)); p = cdr(p));
  la = cdar(p);
  l2a = cddar(p);
  if ((car(la) == slot_symbol(let_slots(outer_let))) &&
      (car(l2a) == slot_symbol(next_slot(let_slots(outer_let)))))
    {
      if ((cdr(if_true) == p) && (!when))
	{
	  s7_pointer a1 = slot_value(let_slots(outer_let));
	  s7_pointer a2 = slot_value(next_slot(let_slots(outer_let)));
	  if ((is_input_port(a1)) && (is_output_port(a2)) && (is_string_port(a1)) && (is_file_port(a2)) &&
	      (!port_is_closed(a1)) && (!port_is_closed(a2)) && (fx_proc(if_true) == fx_c_tU_direct) &&
	      (fx_proc(let_var) == fx_c_t_direct) && (((s7_p_pp_t)opt3_direct(cdar(if_true))) == write_char_p_pp) &&
	      (((s7_p_p_t)opt2_direct(cdar(let_var))) == read_char_p_p) && (fx_proc(if_test) == fx_is_eof_t))
	    {
	      int32_t c = (int32_t)s7_character(slot_value(let_slots(inner_let)));
	      a1 = slot_value(let_slots(outer_let));
	      a2 = slot_value(next_slot(let_slots(outer_let)));
	      while (c != EOF)
		{
		  inline_file_write_char(sc, (uint8_t)c, a2);
		  c = string_read_char(sc, a1);
		}}
	  else
	    while (fx_call(sc, if_test) == sc->F)
	      {
		fx_call(sc, if_true);
		set_curlet(sc, outer_let);
		slot_set_value(let_slot, fx_call(sc, let_var));
		set_curlet(sc, inner_let);
	      }}
      else
	while (true)
	  {
	    s7_pointer p2 = fx_call(sc, if_test);
	    if (when) {if (p2 == sc->F) break;} else {if (p2 != sc->F) break;}
	    for (s7_pointer p1 = if_true; is_pair(cdr(p1)); p1 = cdr(p1))
	      fx_call(sc, p1);
	    set_curlet(sc, outer_let);
	    slot_set_value(let_slot, fx_call(sc, let_var));
	    set_curlet(sc, inner_let);
	  }}
  else
    {
      s7_pointer la_slot = let_slots(outer_let);
      s7_pointer l2a_slot = next_slot(la_slot);
      while (true)
	{
	  s7_pointer p2 = fx_call(sc, if_test);
	  if (when) {if (p2 == sc->F) break;} else {if (p2 != sc->F) break;}
	  for (s7_pointer p1 = if_true; is_pair(cdr(p1)); p1 = cdr(p1))
	    fx_call(sc, p1);
	  sc->rec_p1 = fx_call(sc, la);
	  slot_set_value(l2a_slot, fx_call(sc, l2a));
	  slot_set_value(la_slot, sc->rec_p1);
	  set_curlet(sc, outer_let);
	  slot_set_value(let_slot, fx_call(sc, let_var));
	  set_curlet(sc, inner_let);
	}}
  return(sc->unspecified);
}

static bool op_tc_if_a_z_let_if_a_z_l2a(s7_scheme *sc, s7_pointer code)
{
  s7_pointer endp, slot;
  const s7_pointer if1_test = cdr(code), outer_let = sc->curlet, la_slot = let_slots(sc->curlet);
  const s7_pointer if1_true = cdr(if1_test);  /*   cddr(code) */
  const s7_pointer let_expr = cadr(if1_true); /* cadddr(code) */
  const s7_pointer let_vars = cadr(let_expr);
  const s7_pointer if2 = caddr(let_expr);
  const s7_pointer if2_test = cdr(if2);
  const s7_pointer if2_true = cdr(if2_test);  /*       cddr(if2) */
  const s7_pointer la = cdadr(if2_true);      /* cdr(cadddr(if2)) */
  const s7_pointer l2a = cdr(la);
  const s7_pointer l2a_slot = next_slot(la_slot);
  const s7_pointer inner_let = inline_make_let(sc, sc->curlet);
  tick_tc(sc, OP_TC_IF_A_Z_LET_IF_A_Z_L2A);

  gc_protect_via_stack(sc, inner_let);
  slot = make_slot(sc, caar(let_vars), sc->F);
  slot_set_next(slot, slot_end);
  let_set_slots(inner_let, slot);
  symbol_set_local_slot_unincremented(caar(let_vars), let_id(inner_let), slot);
  for (s7_pointer var = cdr(let_vars); is_pair(var); var = cdr(var))
    slot = add_slot_at_end(sc, let_id(inner_let), slot, caar(var), sc->F);

  while (true)
    {
      if (fx_call(sc, if1_test) != sc->F) {endp = if1_true; break;}
      slot = let_slots(inner_let);
      slot_set_value(slot, fx_call(sc, cdar(let_vars)));
      set_curlet(sc, inner_let);
      for (s7_pointer var = cdr(let_vars), slot1 = next_slot(slot); is_pair(var); var = cdr(var), slot1 = next_slot(slot1))
	slot_set_value(slot1, fx_call(sc, cdar(var)));

      if (fx_call(sc, if2_test) != sc->F) {endp = if2_true; break;}
      sc->rec_p1 = fx_call(sc, la);
      slot_set_value(l2a_slot, fx_call(sc, l2a));
      slot_set_value(la_slot, sc->rec_p1);
      set_curlet(sc, outer_let);
    }
  sc->rec_p1 = sc->unused;
  unstack_gc_protect(sc);
  return(op_tc_z(sc, endp)); /* might refer to inner_let slots */
}

static bool op_tc_let_cond(s7_scheme *sc, s7_pointer code)
{
  const s7_int args = opt3_arglen(cdr(code));
  s7_pointer result;
  const s7_pointer outer_let = sc->curlet;
  const s7_pointer slots = let_slots(outer_let);
  const s7_pointer cond_body = cdaddr(code);  /* code here == body in check_tc */
  s7_pointer let_var = caadr(code);
  s7_function letf = fx_proc(cdr(let_var));
  const s7_pointer inner_let = make_let_with_slot(sc, sc->curlet, car(let_var), fx_call(sc, cdr(let_var)));
  const s7_pointer let_slot = let_slots(inner_let);
  tick_tc(sc, OP_TC_LET_COND);

  set_curlet(sc, inner_let);
  gc_protect_via_stack(sc, inner_let);
  let_var = cadr(let_var);
  if ((letf == fx_c_s_direct) &&
      (symbol_id(cadr(let_var)) != let_id(outer_let))) /* i.e. not an argument to the recursive function, and not set! (safe closure body) */
    {
      letf = (s7_p_p_t)opt2_direct(cdr(let_var));
      let_var = lookup(sc, cadr(let_var));
    }
  /* in the named let no-var case slots may contain the let name (it's the funclet) */
  if (args < 2)
    while (true)
      for (s7_pointer p = cond_body; is_pair(p); p = cdr(p))
	if (fx_call(sc, car(p)) != sc->F)
	  {
	    result = cdar(p);
	    if (!has_tc(result))
	      goto TC_LET_COND_DONE;
	    if (args == 1)
	      slot_set_value(slots, fx_call(sc, cdar(result))); /* arg to recursion */
	    set_curlet(sc, outer_let);
	    slot_set_value(let_slot, letf(sc, let_var));   /* inner let var */
	    set_curlet(sc, inner_let);
	    break;
	  }
  let_set_has_pending_value(outer_let);
  {
    bool read_case = ((letf == read_char_p_p) && (is_input_port(let_var)) && (is_string_port(let_var)) && (!port_is_closed(let_var)));
    while (true)
      for (s7_pointer p = cond_body; is_pair(p); p = cdr(p))
	if (fx_call(sc, car(p)) != sc->F)
	  {
	    result = cdar(p);
	    if (!has_tc(result))
	      goto TC_LET_COND_DONE;
	    for (s7_pointer slot = slots, arg = cdar(result); is_pair(arg); slot = next_slot(slot), arg = cdr(arg))
	      slot_simply_set_pending_value(slot, fx_call(sc, arg));
	    for (s7_pointer slot = slots; is_not_slot_end(slot); slot = next_slot(slot)) /* using two swapping lets instead is slightly slower */
	      slot_set_value(slot, slot_pending_value(slot));
	    if (read_case)
	      slot_set_value(let_slot, chars[string_read_char(sc, let_var)]);
	    else
	      {
		set_curlet(sc, outer_let);
		slot_set_value(let_slot, letf(sc, let_var));
		set_curlet(sc, inner_let);
	      }
	    break;
	  }}
  let_clear_has_pending_value(sc, outer_let);

 TC_LET_COND_DONE:
  unstack_gc_protect(sc);
  if (has_fx(result))
    {
      sc->value = fx_call(sc, result);
      return(true);
    }
  sc->code = car(result);
  return(false);
}

s7_pointer fx_tc_let_cond(s7_scheme *sc, s7_pointer arg)
{
  op_tc_let_cond(sc, arg);
  return(sc->value);
}

static bool op_tc_cond_a_z_a_l2a_l2a(s7_scheme *sc, s7_pointer code)
{
  s7_pointer c1 = cadr(code);
  const s7_pointer c2 = caddr(code), la_slot = let_slots(sc->curlet);
  const s7_pointer la1 = cdadr(c2);
  const s7_pointer l2a1 = cddadr(c2);
  const s7_pointer c3 = opt3_pair(code);  /* cadr(cadddr(code)) = cadr(else_clause) */
  const s7_pointer la2 = cdr(c3);
  const s7_pointer l2a2 = cddr(c3);
  const s7_pointer l2a_slot = next_slot(la_slot);
  tick_tc(sc, OP_TC_COND_A_Z_A_L2A_L2A);
  while (true)
    {
      if (fx_call(sc, c1) != sc->F) {c1 = cdr(c1); break;}
      if (fx_call(sc, c2) != sc->F)
	{
	  sc->rec_p1 = fx_call(sc, la1);
	  slot_set_value(l2a_slot, fx_call(sc, l2a1));
	}
      else
	{
	  sc->rec_p1 = fx_call(sc, la2);
	  slot_set_value(l2a_slot, fx_call(sc, l2a2));
	}
      slot_set_value(la_slot, sc->rec_p1);
    }
  return(op_tc_z(sc, c1));
}

s7_pointer fx_tc_cond_a_z_a_l2a_l2a(s7_scheme *sc, s7_pointer arg)
{
  op_tc_cond_a_z_a_l2a_l2a(sc, arg);
  sc->rec_p1 = sc->unused;
  return(sc->value);
}

static bool op_tc_cond_n(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer let = sc->curlet;
  const s7_pointer slots = let_slots(let);
  const s7_int args = opt3_arglen(cdr(code));
  const s7_pointer cond_body = cdr(code);
  s7_pointer result = sc->unspecified;
  tick_tc(sc, OP_TC_COND_N);

  if (args < 2)
    while (true)
      for (s7_pointer p = cond_body; is_pair(p); p = cdr(p))
	if (fx_call(sc, car(p)) != sc->F) /* we got true car(clause) */
	  {
	    result = cdar(p);
	    if (!has_tc(result))
	      goto TC_COND_N_DONE;
	    if (args == 1)
	      slot_set_value(slots, fx_call(sc, cdar(result))); /* arg to recursion */
	    break; /* tc call */
	  }
  let_set_has_pending_value(let);
  while (true)
    for (s7_pointer p = cond_body; is_pair(p); p = cdr(p))
      if (fx_call(sc, car(p)) != sc->F)
	{
	  result = cdar(p);
	  if (!has_tc(result))
	    goto TC_COND_N_DONE;
	  for (s7_pointer slot = slots, arg = cdar(result); is_pair(arg); slot = next_slot(slot), arg = cdr(arg))
	    slot_simply_set_pending_value(slot, fx_call(sc, arg));
	  for (s7_pointer slot = slots; is_not_slot_end(slot); slot = next_slot(slot)) /* using two swapping lets instead is slightly slower */
	    slot_set_value(slot, slot_pending_value(slot));
	  break;
	}
  let_clear_has_pending_value(sc, let);

 TC_COND_N_DONE:
  if (has_fx(result))
    {
      sc->value = fx_call(sc, result);
      return(true);
    }
  sc->code = car(result);
  return(false);
}

s7_pointer fx_tc_cond_n(s7_scheme *sc, s7_pointer arg)
{
  op_tc_cond_n(sc, arg);
  return(sc->value);
}

/* -------- rec -------- */

#ifndef INITIAL_RECUR_STACK_SIZE
  #define INITIAL_RECUR_STACK_SIZE 1024  /* stack max size 39 in s7test.scm, 1001 trec, 513 c, 100 b */
#endif

static void recur_resize(s7_scheme *sc)
{
  const s7_pointer stack = sc->rec_stack;
  block_t *old_b, *new_b;
  if ((sc->rec_len / 2) > sc->max_stack_size) /* /2 not *2 because the stack size refers to the 4-frame main stack */
#if S7_DEBUGGING
    {
      fprintf(stderr, "%s%s[%d]: rec stack will be too big after resize, %" ld64 " > %u%s\n", bold_text, __func__, __LINE__, sc->rec_len / 2, sc->max_stack_size, unbold_text);
      if (sc->stop_at_error) abort();
    }
#else
    error_nr(sc, make_symbol(sc, "stack-too-big", 13),
	     set_elist_1(sc, wrap_string(sc, "rec stack has grown past (*s7* 'max-stack-size)", 47)));
#endif
  vector_length(stack) = sc->rec_len * 2;
  old_b = vector_block(stack);
  new_b = reallocate(sc, old_b, vector_length(stack) * sizeof(s7_pointer));
  block_info(new_b) = NULL;
  vector_block(stack) = new_b;
  vector_elements(stack) = (s7_pointer *)block_data(new_b); /* GC looks only at elements within sc->rec_loc */
  sc->rec_len = vector_length(stack);
  sc->rec_els = vector_elements(stack);
}

static inline void recur_push(s7_scheme *sc, s7_pointer value)
{
  if (sc->rec_loc == sc->rec_len)
    recur_resize(sc);
  sc->rec_els[sc->rec_loc] = value;
  sc->rec_loc++;
}

static inline void recur_push_unchecked(s7_scheme *sc, s7_pointer value)
{
  if ((S7_DEBUGGING) && (sc->rec_loc == sc->rec_len)) fprintf(stderr, "%s[%d]: recur stack resize skipped\n", __func__, __LINE__);
  sc->rec_els[sc->rec_loc++] = value;
}

static s7_pointer recur_pop(s7_scheme *sc) {return(sc->rec_els[--sc->rec_loc]);} /* macro is not faster */
static s7_pointer recur_ref(s7_scheme *sc, s7_int loc) {return(sc->rec_els[sc->rec_loc - loc]);}

static s7_pointer recur_pop2(s7_scheme *sc)
{
  sc->rec_loc -= 2;
  return(sc->rec_els[sc->rec_loc + 1]);
}

static s7_pointer recur_swap(s7_scheme *sc, s7_pointer value)
{
  s7_pointer result = sc->rec_els[sc->rec_loc - 1];
  sc->rec_els[sc->rec_loc - 1] = value;
  return(result);
}

void initialize_recur_stack(s7_scheme *sc)
{
  sc->rec_stack = make_simple_vector(sc, INITIAL_RECUR_STACK_SIZE);
  sc->rec_els = vector_elements(sc->rec_stack);
  sc->rec_len = INITIAL_RECUR_STACK_SIZE;
  sc->rec_loc = 0;
}

static void rec_set_test(s7_scheme *sc, s7_pointer p) {sc->rec_testf = fx_proc(p); sc->rec_testp = car(p);}
static void rec_set_res(s7_scheme *sc, s7_pointer p)  {sc->rec_resf = fx_proc(p);  sc->rec_resp = car(p);}
static void rec_set_f1(s7_scheme *sc, s7_pointer p)   {sc->rec_f1f = fx_proc(p);   sc->rec_f1p = car(p);}
static void rec_set_f2(s7_scheme *sc, s7_pointer p)   {sc->rec_f2f = fx_proc(p);   sc->rec_f2p = car(p);}
static void rec_set_f3(s7_scheme *sc, s7_pointer p)   {sc->rec_f3f = fx_proc(p);   sc->rec_f3p = car(p);}
static void rec_set_f4(s7_scheme *sc, s7_pointer p)   {sc->rec_f4f = fx_proc(p);   sc->rec_f4p = car(p);}
static void rec_set_f5(s7_scheme *sc, s7_pointer p)   {sc->rec_f5f = fx_proc(p);   sc->rec_f5p = car(p);}
static void rec_set_f6(s7_scheme *sc, s7_pointer p)   {sc->rec_f6f = fx_proc(p);   sc->rec_f6p = car(p);}
static void rec_set_f7(s7_scheme *sc, s7_pointer p)   {sc->rec_f7f = fx_proc(p);   sc->rec_f7p = car(p);}
static void rec_set_f8(s7_scheme *sc, s7_pointer p)   {sc->rec_f8f = fx_proc(p);   sc->rec_f8p = car(p);}



/* -------- if_a_a_opla_laq and if_a_opla_laq_a -------- */


static s7_int oprec_i_if_a_a_opla_laq(s7_scheme *sc)
{
  s7_int i1, i2;
  if (q_call(sc->rec_test_o).fb(sc->rec_test_o))                   /* if_(A) */
    return(q_call(sc->rec_result_o).fi(sc->rec_result_o));         /* if_a_(A) */
  i1 = q_call(sc->rec_a1_o).fi(sc->rec_a1_o);                      /* save a1 */
  set_integer(sc->rec_val1, q_call(sc->rec_a2_o).fi(sc->rec_a2_o));/* slot1 = a2 */
  i2 = oprec_i_if_a_a_opla_laq(sc);                                /* save la2 */
  set_integer(sc->rec_val1, i1);                                   /* slot1 = a1 */
  return(sc->rec_i_ii_f(oprec_i_if_a_a_opla_laq(sc), i2));         /* call op(la1, la2) */
}

static s7_int oprec_i_if_a_a_opla_laq_0(s7_scheme *sc)
{
  s7_int i1, i2;
  if (sc->rec_fb1(sc->rec_test_o)) return(sc->rec_fi1(sc->rec_result_o));
  i1 = sc->rec_fi2(sc->rec_a1_o);
  set_integer(sc->rec_val1, sc->rec_fi3(sc->rec_a2_o));
  if (sc->rec_fb1(sc->rec_test_o))
    i2 = sc->rec_fi1(sc->rec_result_o);
  else
    {
      s7_int i3;
      i2 = sc->rec_fi2(sc->rec_a1_o);
      set_integer(sc->rec_val1, sc->rec_fi3(sc->rec_a2_o));
      i3 = oprec_i_if_a_a_opla_laq_0(sc);
      set_integer(sc->rec_val1, i2);
      i2 = sc->rec_i_ii_f(oprec_i_if_a_a_opla_laq_0(sc), i3);
    }
  set_integer(sc->rec_val1, i1);
  return(sc->rec_i_ii_f(oprec_i_if_a_a_opla_laq_0(sc), i2));
}

static s7_double oprec_d_if_a_a_opla_laq(s7_scheme *sc)
{
  s7_double x1, x2;
  if (q_call(sc->rec_test_o).fb(sc->rec_test_o)) return(q_call(sc->rec_result_o).fd(sc->rec_result_o));
  x1 = q_call(sc->rec_a1_o).fd(sc->rec_a1_o);
  set_real(sc->rec_val1, q_call(sc->rec_a2_o).fd(sc->rec_a2_o));
  if (q_call(sc->rec_test_o).fb(sc->rec_test_o))
    x2 = q_call(sc->rec_result_o).fd(sc->rec_result_o);
  else
    {
      s7_double x3;
      x2 = q_call(sc->rec_a1_o).fd(sc->rec_a1_o);
      set_real(sc->rec_val1, q_call(sc->rec_a2_o).fd(sc->rec_a2_o));
      x3 = oprec_d_if_a_a_opla_laq(sc);
      set_real(sc->rec_val1, x2);
      x2 = sc->rec_d_dd_f(oprec_d_if_a_a_opla_laq(sc), x3);
    }
  set_real(sc->rec_val1, x1);
  return(sc->rec_d_dd_f(oprec_d_if_a_a_opla_laq(sc), x2));
}

static s7_pointer oprec_if_a_a_opla_laq(s7_scheme *sc)
{
  if (sc->rec_testf(sc, sc->rec_testp) != sc->F) return(sc->rec_resf(sc, sc->rec_resp));
  recur_push(sc, sc->rec_f1f(sc, sc->rec_f1p));
  slot_set_value(sc->rec_slot1, sc->rec_f2f(sc, sc->rec_f2p));
  slot_set_value(sc->rec_slot1, recur_swap(sc, oprec_if_a_a_opla_laq(sc)));
  set_car(sc->t2_1, oprec_if_a_a_opla_laq(sc));
  set_car(sc->t2_2, recur_pop(sc));
  return(sc->rec_fn(sc, sc->t2_1));
}

static s7_int oprec_i_if_a_opla_laq_a(s7_scheme *sc)
{
  s7_int i1, i2;
  if (!(q_call(sc->rec_test_o).fb(sc->rec_test_o))) return(q_call(sc->rec_result_o).fi(sc->rec_result_o));
  i1 = q_call(sc->rec_a1_o).fi(sc->rec_a1_o);
  set_integer(sc->rec_val1, q_call(sc->rec_a2_o).fi(sc->rec_a2_o));
  i2 = oprec_i_if_a_opla_laq_a(sc);
  set_integer(sc->rec_val1, i1);
  return(sc->rec_i_ii_f(oprec_i_if_a_opla_laq_a(sc), i2));
}

static s7_int oprec_i_if_a_opla_laq_a_0(s7_scheme *sc)
{
  s7_int i1, i2;
  if (!sc->rec_fb1(sc->rec_test_o)) return(sc->rec_fi1(sc->rec_result_o));
  i1 = sc->rec_fi2(sc->rec_a1_o);
  set_integer(sc->rec_val1, sc->rec_fi3(sc->rec_a2_o));
  if (!sc->rec_fb1(sc->rec_test_o))
    i2 = sc->rec_fi1(sc->rec_result_o);
  else
    {
      s7_int i3;
      i2 = sc->rec_fi2(sc->rec_a1_o);
      set_integer(sc->rec_val1, sc->rec_fi3(sc->rec_a2_o));
      i3 = oprec_i_if_a_opla_laq_a_0(sc);
      set_integer(sc->rec_val1, i2);
      i2 = sc->rec_i_ii_f(oprec_i_if_a_opla_laq_a_0(sc), i3);
    }
  set_integer(sc->rec_val1, i1);
  return(sc->rec_i_ii_f(oprec_i_if_a_opla_laq_a_0(sc), i2));
}

static s7_double oprec_d_if_a_opla_laq_a(s7_scheme *sc)
{
  s7_double x1, x2;
  if (!(q_call(sc->rec_test_o).fb(sc->rec_test_o))) return(q_call(sc->rec_result_o).fd(sc->rec_result_o));
  x1 = q_call(sc->rec_a1_o).fd(sc->rec_a1_o);
  set_real(sc->rec_val1, q_call(sc->rec_a2_o).fd(sc->rec_a2_o));
  x2 = oprec_d_if_a_opla_laq_a(sc);
  set_real(sc->rec_val1, x1);
  return(sc->rec_d_dd_f(oprec_d_if_a_opla_laq_a(sc), x2));
}

static s7_pointer oprec_if_a_opla_laq_a(s7_scheme *sc)
{
  if (sc->rec_testf(sc, sc->rec_testp) == sc->F) return(sc->rec_resf(sc, sc->rec_resp));
  recur_push(sc, sc->rec_f1f(sc, sc->rec_f1p));
  slot_set_value(sc->rec_slot1, sc->rec_f2f(sc, sc->rec_f2p));
  slot_set_value(sc->rec_slot1, recur_swap(sc, oprec_if_a_opla_laq_a(sc)));
  set_car(sc->t2_1, oprec_if_a_opla_laq_a(sc));
  set_car(sc->t2_2, recur_pop(sc));
  return(sc->rec_fn(sc, sc->t2_1));
}

s7_pointer op_recur_if_a_a_opla_laq(s7_scheme *sc, s7_pointer code)
{
  const opt_pid_t choice = opinit_if_a_a_opla_laq(sc, code);
  const bool a_op = true_is_done(code);
  tick_tc(sc, OP_RECUR_IF_A_A_opLA_LAq);
  if ((choice == opt_int) || (choice == opt_int_0))
    {
      if (choice == opt_int_0)
	return(make_integer(sc, (a_op) ? oprec_i_if_a_a_opla_laq_0(sc) : oprec_i_if_a_opla_laq_a_0(sc)));
      return(make_integer(sc, (a_op) ? oprec_i_if_a_a_opla_laq(sc) : oprec_i_if_a_opla_laq_a(sc)));
    }
  if (choice == opt_ptr)
    return((a_op) ? oprec_if_a_a_opla_laq(sc) : oprec_if_a_opla_laq_a(sc));
  return(make_real(sc, (a_op) ? oprec_d_if_a_a_opla_laq(sc) : oprec_d_if_a_opla_laq_a(sc)));
}


/* -------- if_a_a_opl2a_l2aq -------- */


static s7_pointer oprec_if_a_a_opl2a_l2aq(s7_scheme *sc)
{
  if ((sc->rec_testf(sc, sc->rec_testp) != sc->F) == sc->rec_bool) return(sc->rec_resf(sc, sc->rec_resp));
  recur_push(sc, sc->rec_f1f(sc, sc->rec_f1p));
  recur_push(sc, sc->rec_f2f(sc, sc->rec_f2p));
  recur_push(sc, sc->rec_f3f(sc, sc->rec_f3p));
  slot_set_value(sc->rec_slot2, sc->rec_f4f(sc, sc->rec_f4p));
  slot_set_value(sc->rec_slot1, recur_pop(sc));
  sc->value = oprec_if_a_a_opl2a_l2aq(sc);
  slot_set_value(sc->rec_slot2, recur_pop(sc));
  slot_set_value(sc->rec_slot1, recur_pop(sc));
  recur_push_unchecked(sc, sc->value);
  set_car(sc->t2_1, oprec_if_a_a_opl2a_l2aq(sc));
  set_car(sc->t2_2, recur_pop(sc));
  return(sc->rec_fn(sc, sc->t2_1));
}

s7_pointer op_recur_if_a_a_opl2a_l2aq(s7_scheme *sc, s7_pointer code)
{
  opinit_if_a_a_opl2a_l2aq(sc, code);
  return(oprec_if_a_a_opl2a_l2aq(sc));
}


/* -------- if_a_a_opl3a_l3aq -------- */


static s7_pointer oprec_if_a_a_opl3a_l3aq(s7_scheme *sc)
{
  if ((sc->rec_testf(sc, sc->rec_testp) != sc->F) == sc->rec_bool) return(sc->rec_resf(sc, sc->rec_resp));
  recur_push(sc, sc->rec_f1f(sc, sc->rec_f1p));
  recur_push(sc, sc->rec_f2f(sc, sc->rec_f2p));
  recur_push(sc, sc->rec_f3f(sc, sc->rec_f3p));
  recur_push(sc, sc->rec_f4f(sc, sc->rec_f4p));
  recur_push(sc, sc->rec_f5f(sc, sc->rec_f5p));
  slot_set_value(sc->rec_slot3, sc->rec_f6f(sc, sc->rec_f6p));
  slot_set_value(sc->rec_slot2, recur_pop(sc));
  slot_set_value(sc->rec_slot1, recur_pop(sc));
  sc->value = oprec_if_a_a_opl3a_l3aq(sc);
  slot_set_value(sc->rec_slot3, recur_pop(sc));
  slot_set_value(sc->rec_slot2, recur_pop(sc));
  slot_set_value(sc->rec_slot1, recur_pop(sc));
  recur_push_unchecked(sc, sc->value);
  set_car(sc->t2_1, oprec_if_a_a_opl3a_l3aq(sc));
  set_car(sc->t2_2, recur_pop(sc));
  return(sc->rec_fn(sc, sc->t2_1));
}

s7_pointer op_recur_if_a_a_opl3a_l3aq(s7_scheme *sc, s7_pointer code)
{
  opinit_if_a_a_opl3a_l3aq(sc, code);
  return(oprec_if_a_a_opl3a_l3aq(sc));
}


/* -------- if_a_a_if_a_a_opla_laq -------- */

static inline s7_pointer oprec_if_a_a_if_a_a_opla_laq(s7_scheme *sc) /* inline = 27 in trec */
{
  if (sc->rec_testf(sc, sc->rec_testp) != sc->F) return(sc->rec_resf(sc, sc->rec_resp));
  if (sc->rec_f1f(sc, sc->rec_f1p) != sc->F) return(sc->rec_f2f(sc, sc->rec_f2p));
  recur_push(sc, sc->rec_f3f(sc, sc->rec_f3p));
  slot_set_value(sc->rec_slot1, sc->rec_f4f(sc, sc->rec_f4p));
  slot_set_value(sc->rec_slot1, recur_swap(sc, oprec_if_a_a_if_a_a_opla_laq(sc)));
  set_car(sc->t2_1, oprec_if_a_a_if_a_a_opla_laq(sc));
  set_car(sc->t2_2, recur_pop(sc));
  return(sc->rec_fn(sc, sc->t2_1));
}

s7_pointer op_recur_if_a_a_if_a_a_opla_laq(s7_scheme *sc, s7_pointer code)
{
  opinit_if_a_a_if_a_a_opla_laq(sc, code);
  return(oprec_if_a_a_if_a_a_opla_laq(sc));
}


/* -------- if_a_a_if_a_a_opl2a_l2aq -------- */

static s7_pointer oprec_if_a_a_if_a_a_opl2a_l2aq(s7_scheme *sc)
{
  if (sc->rec_testf(sc, sc->rec_testp) != sc->F) return(sc->rec_resf(sc, sc->rec_resp));
  if (sc->rec_f1f(sc, sc->rec_f1p) != sc->F) return(sc->rec_f2f(sc, sc->rec_f2p));
  recur_push(sc, sc->rec_f3f(sc, sc->rec_f3p));
  recur_push(sc, sc->rec_f4f(sc, sc->rec_f4p));
  recur_push(sc, sc->rec_f5f(sc, sc->rec_f5p));
  slot_set_value(sc->rec_slot2, sc->rec_f6f(sc, sc->rec_f6p));
  slot_set_value(sc->rec_slot1, recur_pop(sc));
  sc->value = oprec_if_a_a_if_a_a_opl2a_l2aq(sc);        /* second l2a arg */
  slot_set_value(sc->rec_slot2, recur_pop(sc));
  slot_set_value(sc->rec_slot1, recur_pop(sc));
  recur_push_unchecked(sc, sc->value);
  set_car(sc->t2_1, oprec_if_a_a_if_a_a_opl2a_l2aq(sc)); /* first l2a arg */
  set_car(sc->t2_2, recur_pop(sc));
  return(sc->rec_fn(sc, sc->t2_1));
}

s7_pointer op_recur_if_a_a_if_a_a_opl2a_l2aq(s7_scheme *sc, s7_pointer code)
{
  opinit_if_a_a_if_a_a_opl2a_l2aq(sc, code);
  return(oprec_if_a_a_if_a_a_opl2a_l2aq(sc));
}


/* -------- if_a_a_if_a_a_opl3a_l3aq -------- */

static s7_pointer oprec_if_a_a_if_a_a_opl3a_l3aq(s7_scheme *sc)
{
  if (sc->rec_testf(sc, sc->rec_testp) != sc->F) return(sc->rec_resf(sc, sc->rec_resp));
  if (sc->rec_f1f(sc, sc->rec_f1p) != sc->F) return(sc->rec_f2f(sc, sc->rec_f2p));
  recur_push(sc, sc->rec_f3f(sc, sc->rec_f3p));
  recur_push(sc, sc->rec_f4f(sc, sc->rec_f4p));
  recur_push(sc, sc->rec_f5f(sc, sc->rec_f5p));
  recur_push(sc, sc->rec_f6f(sc, sc->rec_f6p));
  recur_push(sc, sc->rec_f7f(sc, sc->rec_f7p));
  slot_set_value(sc->rec_slot3, sc->rec_f8f(sc, sc->rec_f8p));
  slot_set_value(sc->rec_slot2, recur_pop(sc));
  slot_set_value(sc->rec_slot1, recur_pop(sc));
  sc->value = oprec_if_a_a_if_a_a_opl3a_l3aq(sc);        /* second l3a */
  slot_set_value(sc->rec_slot3, recur_pop(sc));
  slot_set_value(sc->rec_slot2, recur_pop(sc));
  slot_set_value(sc->rec_slot1, recur_pop(sc));
  recur_push_unchecked(sc, sc->value);
  set_car(sc->t2_1, oprec_if_a_a_if_a_a_opl3a_l3aq(sc)); /* first l3a */
  set_car(sc->t2_2, recur_pop(sc));
  return(sc->rec_fn(sc, sc->t2_1));
}

s7_pointer op_recur_if_a_a_if_a_a_opl3a_l3aq(s7_scheme *sc, s7_pointer code)
{
  opinit_if_a_a_if_a_a_opl3a_l3aq(sc, code);
  return(oprec_if_a_a_if_a_a_opl3a_l3aq(sc));
}


/* -------- if_a_a_opa_laq and if_a_opa_laq_a -------- */

static s7_int oprec_i_if_a_a_opa_laq(s7_scheme *sc)
{
  s7_int i1;
  if (q_call(sc->rec_test_o).fb(sc->rec_test_o)) return(q_call(sc->rec_result_o).fi(sc->rec_result_o));
  i1 = q_call(sc->rec_a1_o).fi(sc->rec_a1_o);
  set_integer(sc->rec_val1, q_call(sc->rec_a2_o).fi(sc->rec_a2_o));
  return(sc->rec_i_ii_f(i1, oprec_i_if_a_a_opa_laq(sc)));
}

static s7_int oprec_i_if_a_opa_laq_a(s7_scheme *sc)
{
  s7_int i1;
  if (!q_call(sc->rec_test_o).fb(sc->rec_test_o)) return(q_call(sc->rec_result_o).fi(sc->rec_result_o));
  i1 = q_call(sc->rec_a1_o).fi(sc->rec_a1_o);
  set_integer(sc->rec_val1, q_call(sc->rec_a2_o).fi(sc->rec_a2_o));
  return(sc->rec_i_ii_f(i1, oprec_i_if_a_opa_laq_a(sc)));
}

static s7_pointer oprec_if_a_a_opa_laq(s7_scheme *sc)
{
  if (sc->rec_testf(sc, sc->rec_testp) != sc->F) return(sc->rec_resf(sc, sc->rec_resp));
  recur_push(sc, sc->rec_f1f(sc, sc->rec_f1p));
  slot_set_value(sc->rec_slot1, sc->rec_f2f(sc, sc->rec_f2p));
  if (sc->rec_testf(sc, sc->rec_testp) != sc->F)
    set_car(sc->t2_2, sc->rec_resf(sc, sc->rec_resp));
  else
    {
      recur_push(sc, sc->rec_f1f(sc, sc->rec_f1p));
      slot_set_value(sc->rec_slot1, sc->rec_f2f(sc, sc->rec_f2p));
      set_car(sc->t2_2, oprec_if_a_a_opa_laq(sc));
      set_car(sc->t2_1, recur_pop(sc));
      set_car(sc->t2_2, sc->rec_fn(sc, sc->t2_1));
    }
  set_car(sc->t2_1, recur_pop(sc));
  return(sc->rec_fn(sc, sc->t2_1));
}

static s7_pointer oprec_if_a_a_opla_aq(s7_scheme *sc)
{
  if (sc->rec_testf(sc, sc->rec_testp) != sc->F) return(sc->rec_resf(sc, sc->rec_resp));
  recur_push(sc, sc->rec_f1f(sc, sc->rec_f1p));
  slot_set_value(sc->rec_slot1, sc->rec_f2f(sc, sc->rec_f2p));
  set_car(sc->t2_1, oprec_if_a_a_opla_aq(sc));
  set_car(sc->t2_2, recur_pop(sc));
  return(sc->rec_fn(sc, sc->t2_1));
}

static s7_pointer oprec_if_a_opa_laq_a(s7_scheme *sc)
{
  if (sc->rec_testf(sc, sc->rec_testp) == sc->F) return(sc->rec_resf(sc, sc->rec_resp));
  recur_push(sc, sc->rec_f1f(sc, sc->rec_f1p));
  slot_set_value(sc->rec_slot1, sc->rec_f2f(sc, sc->rec_f2p));
  if (sc->rec_testf(sc, sc->rec_testp) == sc->F)
    set_car(sc->t2_2, sc->rec_resf(sc, sc->rec_resp));
  else
    {
      recur_push(sc, sc->rec_f1f(sc, sc->rec_f1p));
      slot_set_value(sc->rec_slot1, sc->rec_f2f(sc, sc->rec_f2p));
      set_car(sc->t2_2, oprec_if_a_opa_laq_a(sc));
      set_car(sc->t2_1, recur_pop(sc));
      set_car(sc->t2_2, sc->rec_fn(sc, sc->t2_1));
    }
  set_car(sc->t2_1, recur_pop(sc));
  return(sc->rec_fn(sc, sc->t2_1));
}

static s7_pointer oprec_if_a_opla_aq_a(s7_scheme *sc)
{
  if (sc->rec_testf(sc, sc->rec_testp) == sc->F) return(sc->rec_resf(sc, sc->rec_resp));
  recur_push(sc, sc->rec_f1f(sc, sc->rec_f1p));
  slot_set_value(sc->rec_slot1, sc->rec_f2f(sc, sc->rec_f2p));
  set_car(sc->t2_1, oprec_if_a_opla_aq_a(sc));
  set_car(sc->t2_2, recur_pop(sc));
  return(sc->rec_fn(sc, sc->t2_1));
}

s7_pointer op_recur_if_a_a_opa_laq(s7_scheme *sc, s7_pointer code)
{
  const bool a_op = true_is_done(code);
  const bool la_op = a_is_cadr(rec_call_clause(code));
  opt_pid_t choice = opinit_if_a_a_opa_laq(sc, code);
  tick_tc(sc, OP_RECUR_IF_A_A_opA_LAq);
  if (choice == opt_int)
    return(make_integer(sc, (a_op) ? oprec_i_if_a_a_opa_laq(sc) : oprec_i_if_a_opa_laq_a(sc)));
  if (a_op)
    return((la_op) ? oprec_if_a_a_opa_laq(sc) : oprec_if_a_a_opla_aq(sc));
  return((la_op) ? oprec_if_a_opa_laq_a(sc) : oprec_if_a_opla_aq_a(sc));
}


/* -------- if_a_a_opa_l2aq -------- */

static s7_pointer oprec_if_a_a_opa_l2aq(s7_scheme *sc)
{
  if ((sc->rec_testf(sc, sc->rec_testp) != sc->F) == sc->rec_bool) return(sc->rec_resf(sc, sc->rec_resp));
  recur_push(sc, sc->rec_f1f(sc, sc->rec_f1p));
  recur_push(sc, sc->rec_f2f(sc, sc->rec_f2p));
  slot_set_value(sc->rec_slot2, sc->rec_f3f(sc, sc->rec_f3p));
  slot_set_value(sc->rec_slot1, recur_pop(sc));
  if ((sc->rec_testf(sc, sc->rec_testp) != sc->F) == sc->rec_bool)
    set_car(sc->rec_p2, sc->rec_resf(sc, sc->rec_resp));
  else
    {
      recur_push_unchecked(sc, sc->rec_f1f(sc, sc->rec_f1p));
      recur_push(sc, sc->rec_f2f(sc, sc->rec_f2p));
      slot_set_value(sc->rec_slot2, sc->rec_f3f(sc, sc->rec_f3p));
      slot_set_value(sc->rec_slot1, recur_pop(sc));
      set_car(sc->rec_p2, oprec_if_a_a_opa_l2aq(sc));
      set_car(sc->rec_p1, recur_pop(sc));
      set_car(sc->rec_p2, sc->rec_fn(sc, sc->t2_1));
    }
  set_car(sc->rec_p1, recur_pop(sc));
  return(sc->rec_fn(sc, sc->t2_1));
}

s7_pointer op_recur_if_a_a_opa_l2aq(s7_scheme *sc, s7_pointer code)
{
  opinit_if_a_a_opa_l2aq(sc, code);
  return(oprec_if_a_a_opa_l2aq(sc));
}


/* -------- if_a_a_opa_l3aq -------- */

static s7_pointer oprec_if_a_a_opa_l3aq(s7_scheme *sc)
{
  if ((sc->rec_testf(sc, sc->rec_testp) != sc->F) == sc->rec_bool) return(sc->rec_resf(sc, sc->rec_resp));
  recur_push(sc, sc->rec_f1f(sc, sc->rec_f1p));
  recur_push(sc, sc->rec_f2f(sc, sc->rec_f2p));
  recur_push(sc, sc->rec_f3f(sc, sc->rec_f3p));
  slot_set_value(sc->rec_slot3, sc->rec_f4f(sc, sc->rec_f4p));
  slot_set_value(sc->rec_slot2, recur_pop(sc));
  slot_set_value(sc->rec_slot1, recur_pop(sc));
  if ((sc->rec_testf(sc, sc->rec_testp) != sc->F) == sc->rec_bool)
    set_car(sc->rec_p2, sc->rec_resf(sc, sc->rec_resp));
  else
    {
      recur_push_unchecked(sc, sc->rec_f1f(sc, sc->rec_f1p));
      recur_push_unchecked(sc, sc->rec_f2f(sc, sc->rec_f2p));
      recur_push(sc, sc->rec_f3f(sc, sc->rec_f3p));
      slot_set_value(sc->rec_slot3, sc->rec_f4f(sc, sc->rec_f4p));
      slot_set_value(sc->rec_slot2, recur_pop(sc));
      slot_set_value(sc->rec_slot1, recur_pop(sc));
      set_car(sc->rec_p2, oprec_if_a_a_opa_l3aq(sc));
      set_car(sc->rec_p1, recur_pop(sc));
      set_car(sc->rec_p2, sc->rec_fn(sc, sc->t2_1));
    }
  set_car(sc->rec_p1, recur_pop(sc));
  return(sc->rec_fn(sc, sc->t2_1));
}

s7_pointer op_recur_if_a_a_opa_l3aq(s7_scheme *sc, s7_pointer code)
{
  opinit_if_a_a_opa_l3aq(sc, code);
  return(oprec_if_a_a_opa_l3aq(sc));
}


/* -------- if_a_a_opa_la_laq -------- */

static s7_pointer oprec_if_a_a_opa_la_laq(s7_scheme *sc)
{
  if ((sc->rec_testf(sc, sc->rec_testp) != sc->F) == sc->rec_bool) return(sc->rec_resf(sc, sc->rec_resp));
  recur_push(sc, sc->rec_f1f(sc, sc->rec_f1p));
  recur_push(sc, sc->rec_f2f(sc, sc->rec_f2p));
  slot_set_value(sc->rec_slot1, sc->rec_f3f(sc, sc->rec_f3p));
  slot_set_value(sc->rec_slot1, recur_swap(sc, oprec_if_a_a_opa_la_laq(sc)));
  set_car(sc->t3_2, oprec_if_a_a_opa_la_laq(sc));
  set_car(sc->t3_3, recur_pop(sc));
  set_car(sc->t3_1, recur_pop(sc));
  return(sc->rec_fn(sc, sc->t3_1));
}

s7_pointer op_recur_if_a_a_opa_la_laq(s7_scheme *sc, s7_pointer code)
{
  opinit_if_a_a_opa_la_laq(sc, code);
  return(oprec_if_a_a_opa_la_laq(sc));
}


/* -------- if_a_a_opla_la_laq -------- */

static s7_pointer oprec_if_a_a_opla_la_laq(s7_scheme *sc)
{
  if ((sc->rec_testf(sc, sc->rec_testp) != sc->F) == sc->rec_bool) return(sc->rec_resf(sc, sc->rec_resp));
  recur_push(sc, sc->rec_f1f(sc, sc->rec_f1p));
  recur_push(sc, sc->rec_f2f(sc, sc->rec_f2p));
  slot_set_value(sc->rec_slot1, sc->rec_f3f(sc, sc->rec_f3p));
  slot_set_value(sc->rec_slot1, recur_swap(sc, oprec_if_a_a_opla_la_laq(sc)));
  recur_push(sc, oprec_if_a_a_opla_la_laq(sc));
  slot_set_value(sc->rec_slot1, recur_ref(sc, 3));
  set_car(sc->t3_1, oprec_if_a_a_opla_la_laq(sc));
  set_car(sc->t3_2, recur_pop(sc));
  set_car(sc->t3_3, recur_pop2(sc));
  return(sc->rec_fn(sc, sc->t3_1));
}

s7_pointer op_recur_if_a_a_opla_la_laq(s7_scheme *sc, s7_pointer code)
{
  opinit_if_a_a_opla_la_laq(sc, code);
  return(oprec_if_a_a_opla_la_laq(sc));
}

/* -------- if_a_a_and_a_l2a_l2a -------- */

static s7_pointer oprec_if_a_a_and_a_l2a_l2a(s7_scheme *sc)
{
  if (sc->rec_testf(sc, sc->rec_testp) != sc->F) return(sc->rec_resf(sc, sc->rec_resp));
  if (sc->rec_f1f(sc, sc->rec_f1p) == sc->F) return(sc->F);
  recur_push(sc, slot_value(sc->rec_slot1));
  recur_push(sc, slot_value(sc->rec_slot2));
  recur_push(sc, sc->rec_f2f(sc, sc->rec_f2p));
  slot_set_value(sc->rec_slot2, sc->rec_f3f(sc, sc->rec_f3p));
  slot_set_value(sc->rec_slot1, recur_pop(sc));
  if (oprec_if_a_a_and_a_l2a_l2a(sc) == sc->F)
    {
      sc->rec_loc -= 2;
      return(sc->F);
    }
  slot_set_value(sc->rec_slot2, recur_pop(sc));
  slot_set_value(sc->rec_slot1, recur_pop(sc));
  recur_push_unchecked(sc, sc->rec_f4f(sc, sc->rec_f4p));
  slot_set_value(sc->rec_slot2, sc->rec_f5f(sc, sc->rec_f5p));
  slot_set_value(sc->rec_slot1, recur_pop(sc));
  return(oprec_if_a_a_and_a_l2a_l2a(sc));
}

s7_pointer op_recur_if_a_a_and_a_l2a_l2a(s7_scheme *sc, s7_pointer code)
{
  opinit_if_a_a_and_a_l2a_l2a(sc, code);
  return(oprec_if_a_a_and_a_l2a_l2a(sc));
}


/* -------- cond_a_a_a_a_opa_l2aq -------- */

static s7_pointer oprec_cond_a_a_a_a_opa_l2aq(s7_scheme *sc)
{
  if (sc->rec_testf(sc, sc->rec_testp) != sc->F) return(sc->rec_resf(sc, sc->rec_resp));
  if (sc->rec_f1f(sc, sc->rec_f1p) != sc->F) return(sc->rec_f2f(sc, sc->rec_f2p));
  recur_push(sc, sc->rec_f3f(sc, sc->rec_f3p));
  recur_push(sc, sc->rec_f4f(sc, sc->rec_f4p));
  slot_set_value(sc->rec_slot2, sc->rec_f5f(sc, sc->rec_f5p));
  slot_set_value(sc->rec_slot1, recur_pop(sc));
  set_car(sc->t2_2, oprec_cond_a_a_a_a_opa_l2aq(sc));
  set_car(sc->t2_1, recur_pop(sc));
  return(sc->rec_fn(sc, sc->t2_1));
}

s7_pointer op_recur_cond_a_a_a_a_opa_l2aq(s7_scheme *sc, s7_pointer code)
{
  opinit_cond_a_a_a_a_opa_l2aq(sc, code);
  return(oprec_cond_a_a_a_a_opa_l2aq(sc));
}


/* -------- cond_a_a_a_l2a_opa_l2aq -------- */

static s7_pointer oprec_cond_a_a_a_l2a_opa_l2aq(s7_scheme *sc)
{
  if (sc->rec_testf(sc, sc->rec_testp) != sc->F) return(sc->rec_resf(sc, sc->rec_resp));
  if (sc->rec_f1f(sc, sc->rec_f1p) != sc->F)
    {
      recur_push(sc, sc->rec_f2f(sc, sc->rec_f2p));
      slot_set_value(sc->rec_slot2, sc->rec_f3f(sc, sc->rec_f3p));
      slot_set_value(sc->rec_slot1, recur_pop(sc));
      return(oprec_cond_a_a_a_l2a_opa_l2aq(sc)); /* first l2a above */
    }
  recur_push(sc, sc->rec_f4f(sc, sc->rec_f4p));
  recur_push(sc, sc->rec_f5f(sc, sc->rec_f5p));
  slot_set_value(sc->rec_slot2, sc->rec_f6f(sc, sc->rec_f6p));
  slot_set_value(sc->rec_slot1, recur_pop(sc));
  if (sc->rec_testf(sc, sc->rec_testp) != sc->F)
    set_car(sc->t2_2, sc->rec_resf(sc, sc->rec_resp));
  else
    if (sc->rec_f1f(sc, sc->rec_f1p) != sc->F)
      {
	recur_push_unchecked(sc, sc->rec_f2f(sc, sc->rec_f2p));
	slot_set_value(sc->rec_slot2, sc->rec_f3f(sc, sc->rec_f3p));
	slot_set_value(sc->rec_slot1, recur_pop(sc));
	set_car(sc->t2_2, oprec_cond_a_a_a_l2a_opa_l2aq(sc)); /* first l2a above */
      }
    else
      {
	recur_push_unchecked(sc, sc->rec_f4f(sc, sc->rec_f4p));
	recur_push(sc, sc->rec_f5f(sc, sc->rec_f5p));
	slot_set_value(sc->rec_slot2, sc->rec_f6f(sc, sc->rec_f6p));
	slot_set_value(sc->rec_slot1, recur_pop(sc));
	set_car(sc->t2_2, oprec_cond_a_a_a_l2a_opa_l2aq(sc));
	set_car(sc->t2_1, recur_pop(sc));
	set_car(sc->t2_2, sc->rec_fn(sc, sc->t2_1));
      }
  set_car(sc->t2_1, recur_pop(sc));
  return(sc->rec_fn(sc, sc->t2_1));
}

s7_pointer op_recur_if_a_a_if_a_l2a_opa_l2aq(s7_scheme *sc, s7_pointer code) /* if version, same logic as cond above */
{
  opinit_cond_a_a_a_l2a_opa_l2aq(sc, code);
  return(oprec_cond_a_a_a_l2a_opa_l2aq(sc));
}

/* -------- cond_a_a_a_l2a_lopa_l2aq -------- */


static s7_int oprec_i_cond_a_a_a_l2a_lopa_l2aq(s7_scheme *sc)
{
  s7_int i1, i2;
  if (q_call(sc->rec_test_o).fb(sc->rec_test_o)) return(q_call(sc->rec_result_o).fi(sc->rec_result_o));
  if (q_call(sc->rec_a1_o).fb(sc->rec_a1_o))
    {
      i1 = q_call(sc->rec_a2_o).fi(sc->rec_a2_o);
      set_integer(sc->rec_val2, q_call(sc->rec_a3_o).fi(sc->rec_a3_o));
      set_integer(sc->rec_val1, i1);
      return(oprec_i_cond_a_a_a_l2a_lopa_l2aq(sc));
    }
  i1 = q_call(sc->rec_a4_o).fi(sc->rec_a4_o);
  i2 = q_call(sc->rec_a5_o).fi(sc->rec_a5_o);
  set_integer(sc->rec_val2, q_call(sc->rec_a6_o).fi(sc->rec_a6_o));
  set_integer(sc->rec_val1, i2);
  set_integer(sc->rec_val2, oprec_i_cond_a_a_a_l2a_lopa_l2aq(sc));
  set_integer(sc->rec_val1, i1);
  return(oprec_i_cond_a_a_a_l2a_lopa_l2aq(sc));
}

static s7_int oprec_i_cond_a_a_a_l2a_lopa_l2aq_0(s7_scheme *sc)
{
  s7_int i1, i2;
  if (sc->rec_fb1(sc->rec_test_o)) return(sc->rec_fi1(sc->rec_result_o));
  if (sc->rec_fb2(sc->rec_a1_o))
    {
      i1 = sc->rec_fi2(sc->rec_a2_o);
      set_integer(sc->rec_val2, sc->rec_fi3(sc->rec_a3_o));
      set_integer(sc->rec_val1, i1);
      return(oprec_i_cond_a_a_a_l2a_lopa_l2aq_0(sc));
    }
  i1 = sc->rec_fi4(sc->rec_a4_o);
  i2 = sc->rec_fi5(sc->rec_a5_o);
  set_integer(sc->rec_val2, sc->rec_fi6(sc->rec_a6_o));
  set_integer(sc->rec_val1, i2);
  set_integer(sc->rec_val2, oprec_i_cond_a_a_a_l2a_lopa_l2aq_0(sc));
  set_integer(sc->rec_val1, i1);
  return(oprec_i_cond_a_a_a_l2a_lopa_l2aq_0(sc));
}

static s7_pointer oprec_cond_a_a_a_l2a_lopa_l2aq(s7_scheme *sc)
{
  if (sc->rec_testf(sc, sc->rec_testp) != sc->F) return(sc->rec_resf(sc, sc->rec_resp));
  if (sc->rec_f1f(sc, sc->rec_f1p) != sc->F)
    {
      recur_push(sc, sc->rec_f2f(sc, sc->rec_f2p));
      slot_set_value(sc->rec_slot2, sc->rec_f3f(sc, sc->rec_f3p));
      slot_set_value(sc->rec_slot1, recur_pop(sc));
      return(oprec_cond_a_a_a_l2a_lopa_l2aq(sc));
    }
  recur_push(sc, sc->rec_f4f(sc, sc->rec_f4p));
  recur_push(sc, sc->rec_f5f(sc, sc->rec_f5p));
  slot_set_value(sc->rec_slot2, sc->rec_f6f(sc, sc->rec_f6p));
  slot_set_value(sc->rec_slot1, recur_pop(sc));
  slot_set_value(sc->rec_slot2, oprec_cond_a_a_a_l2a_lopa_l2aq(sc));
  slot_set_value(sc->rec_slot1, recur_pop(sc));
  return(oprec_cond_a_a_a_l2a_lopa_l2aq(sc));
}

s7_pointer op_recur_cond_a_a_a_l2a_lopa_l2aq(s7_scheme *sc, s7_pointer code)
{
  opt_pid_t choice = opinit_cond_a_a_a_l2a_lopa_l2aq(sc, code);
  tick_tc(sc, OP_RECUR_COND_A_A_A_L2A_LopA_L2Aq);
  if (choice != opt_ptr)
    return(make_integer(sc, (choice == opt_int) ? oprec_i_cond_a_a_a_l2a_lopa_l2aq(sc) : oprec_i_cond_a_a_a_l2a_lopa_l2aq_0(sc)));
  return(oprec_cond_a_a_a_l2a_lopa_l2aq(sc));
}

/* -------- and_a_or_a_l2a_l2a -------- */

static s7_pointer oprec_and_a_or_a_l2a_l2a(s7_scheme *sc)
{
  s7_pointer result;
  if (sc->rec_testf(sc, sc->rec_testp) == sc->F) return(sc->F);
  result = sc->rec_resf(sc, sc->rec_resp);
  if (result != sc->F) return(result);
  recur_push(sc, slot_value(sc->rec_slot1));
  recur_push(sc, slot_value(sc->rec_slot2));
  recur_push(sc, sc->rec_f1f(sc, sc->rec_f1p));
  slot_set_value(sc->rec_slot2, sc->rec_f2f(sc, sc->rec_f2p));
  slot_set_value(sc->rec_slot1, recur_pop(sc));
  result = oprec_and_a_or_a_l2a_l2a(sc);
  if (result != sc->F)
    {
      sc->rec_loc -= 2;
      return(result);
    }
  slot_set_value(sc->rec_slot2, recur_pop(sc));
  slot_set_value(sc->rec_slot1, recur_pop(sc));
  recur_push_unchecked(sc, sc->rec_f3f(sc, sc->rec_f3p));
  slot_set_value(sc->rec_slot2, sc->rec_f4f(sc, sc->rec_f4p));
  slot_set_value(sc->rec_slot1, recur_pop(sc));
  return(oprec_and_a_or_a_l2a_l2a(sc));
}

s7_pointer op_recur_and_a_or_a_l2a_l2a(s7_scheme *sc, s7_pointer code)
{
  opinit_and_a_or_a_l2a_l2a(sc, code);
  return(oprec_and_a_or_a_l2a_l2a(sc));
}


/* -------------------------------- */
static void op_safe_c_p(s7_scheme *sc)
{
  check_stack_size(sc);
  push_stack_no_args_direct(sc, OP_SAFE_C_P_1);
  sc->code = T_Pair(cadr(sc->code));
}

static void op_safe_c_p_1(s7_scheme *sc) {sc->value = fn_proc(sc->code)(sc, with_list_t1(sc, sc->value));}

static void op_safe_c_ssp(s7_scheme *sc)
{
  check_stack_size(sc);
  push_stack_no_args_direct(sc, OP_SAFE_C_SSP_1);
  sc->code = opt3_pair(sc->code);
}

static void op_safe_c_ssp_1(s7_scheme *sc)
{
  set_car(sc->t3_3, sc->value);
  set_car(sc->t3_1, lookup(sc, cadr(sc->code)));
  set_car(sc->t3_2, lookup(sc, caddr(sc->code)));
  sc->value = fn_proc(sc->code)(sc, sc->t3_1);
}

static void op_s(s7_scheme *sc)
{
  sc->code = lookup(sc, car(sc->code));
  if (!is_applicable(sc->code))
    apply_error_nr(sc, sc->code, sc->nil);
  sc->args = sc->nil; /* op_s -> apply, so we'll apply sc->code to sc->args */
}

static bool op_s_g(s7_scheme *sc)
{
  const s7_pointer code = sc->code;
  sc->code = lookup_checked(sc, car(code));
  if ((is_c_function(sc->code)) &&
      (c_function_min_args(sc->code) == 1) &&
      (!needs_copied_args(sc->code)))
    {
      sc->value = c_function_call(sc->code)(sc, with_list_t1(sc, (is_symbol(cadr(code))) ? lookup_checked(sc, cadr(code)) : cadr(code)));
      return(true); /* continue */
    }
  if (!is_applicable(sc->code))
    apply_error_nr(sc, sc->code, cdr(code));
  if (dont_eval_args(sc->code))
    sc->args = cdr(code);
  else
    {
      const s7_pointer val = (is_symbol(cadr(code))) ? lookup_checked(sc, cadr(code)) : cadr(code);
      sc->args = (needs_copied_args(sc->code)) ? list_1(sc, val) : set_plist_1(sc, val);
    }
  return(false);
}

static bool op_x_a(s7_scheme *sc, s7_pointer func)
{
  if ((((type(func) == T_C_FUNCTION) && (c_function_is_aritable(func, 1))) ||
       ((type(func) == T_C_RST_NO_REQ_FUNCTION) && (!has_even_args(func)))) &&
      (!needs_copied_args(func)))
    {
      sc->value = c_function_call(func)(sc, with_list_t1(sc, fx_call(sc, cdr(sc->code))));
      return(true);
    }
  if (is_any_vector(func))
    {
      sc->args = set_plist_1(sc, fx_call(sc, cdr(sc->code)));
      sc->code = func;
      apply_vector(sc);
      return(true);
    }
  if (!is_applicable(func))
    apply_error_nr(sc, func, cdr(sc->code));
  if (dont_eval_args(func))
    sc->args = cdr(sc->code); /* list_1(sc, cadr(sc->code)); */
  else
    if (!needs_copied_args(func))
      sc->args = set_plist_1(sc, fx_call(sc, cdr(sc->code)));
    else
      {
	sc->args = fx_call(sc, cdr(sc->code));
	sc->args = list_1(sc, sc->args);
      }
  sc->code = func;
  return(false); /* goto APPLY */
}

static bool op_x_sc(s7_scheme *sc, s7_pointer func)
{
  const s7_pointer code = sc->code;
  if (((type(func) == T_C_FUNCTION) && (c_function_is_aritable(func, 2))) ||
      (type(func) == T_C_RST_NO_REQ_FUNCTION)) /* ((L 'abs) x 0.0001) where 'abs is '* in timp.scm */
    {
      if (!needs_copied_args(func))
	{
	  sc->value = c_function_call(func)(sc, set_plist_2(sc, lookup_checked(sc, cadr(code)), caddr(code)));
	  return(true);
	}
      sc->args = list_2(sc, lookup_checked(sc, cadr(code)), caddr(code));
      sc->value = c_function_call(func)(sc, sc->args);
      return(true);
    }
  if (!is_applicable(func))
    apply_error_nr(sc, func, cdr(code));
  if (dont_eval_args(func))
    sc->args = list_2(sc, cadr(code), caddr(code));
  else
    if (!needs_copied_args(func))
      sc->args = set_plist_2(sc, lookup_checked(sc, cadr(code)), caddr(code));
    else sc->args = list_2(sc, lookup_checked(sc, cadr(code)), caddr(code));
  sc->code = func;
  return(false); /* goto APPLY */
}

static bool op_x_aa(s7_scheme *sc, s7_pointer func)
{
  const s7_pointer code = sc->code;
  if (((type(func) == T_C_FUNCTION) && (c_function_is_aritable(func, 2))) ||
      (type(func) == T_C_RST_NO_REQ_FUNCTION))
    {
      if (!needs_copied_args(func))
	{
	  set_car(sc->elist_7, fx_call(sc, cdr(code))); /* heh heh... (I'm going to regret this someday) */
	  sc->value = fx_call(sc, cddr(code));
	  sc->value = c_function_call(func)(sc, with_list_t2(sc, car(sc->elist_7), sc->value));
	  set_car(sc->elist_7, sc->F);
	  return(true);
	}
      sc->args = fx_call(sc, cddr(code));
      sc->args = list_2(sc, sc->value = fx_call(sc, cdr(code)), sc->args);
      sc->value = c_function_call(func)(sc, sc->args);
      return(true);
    }
  if (!is_applicable(func))
    apply_error_nr(sc, func, cdr(code));
  if (dont_eval_args(func))
    sc->args = list_2(sc, cadr(code), caddr(code));
  else
    {
      sc->args = fx_call(sc, cddr(code));
      if (!needs_copied_args(func))
	sc->args = set_plist_2(sc, fx_call(sc, cdr(code)), sc->args);
      else sc->args = list_2(sc, sc->value = fx_call(sc, cdr(code)), sc->args);
    }
  sc->code = func;
  return(false); /* goto APPLY */
}

static void op_p_s_1(s7_scheme *sc)
{
  /* we get multiple values here (from op calc = "p" not "s") but don't need to handle it ourselves:
   *   let v be #(#_abs), so ((v 0) -2), (v 0 -2), ((values v 0) -2), and (((values v 0)) -2) are all 2
   *      or: (define (f1) (values vector-ref (vector 1 2 3))) (define arg 1) (define (f2) ((f1) arg)) (f2) (f2)
   *   so apply calls apply_pair which handles multiple values explicitly.
   */
  if (dont_eval_args(sc->value))
    sc->args = cdr(sc->code);
  else
    {
      sc->args = lookup_checked(sc, cadr(sc->code));
      sc->args = (needs_copied_args(sc->value)) ? list_1(sc, sc->args) : set_plist_1(sc, sc->args);
    }
  sc->code = sc->value; /* goto APPLY */
}

static void op_safe_c_star_na(s7_scheme *sc)
{
  sc->args = safe_list_if_possible(sc, opt3_arglen(cdr(sc->code)));
  for (s7_pointer args = cdr(sc->code), p = sc->args; is_pair(args); args = cdr(args), p = cdr(p))
    set_car(p, fx_call(sc, args));
  sc->code = opt1_cfunc(sc->code);
  apply_c_function_star(sc);
  if (!in_heap(sc->args)) clear_safe_list_in_use(sc, sc->args);
}

static void op_safe_c_star(s7_scheme *sc)
{
  sc->code = opt1_cfunc(sc->code);
  apply_c_function_star_fill_defaults(sc, 0);
}

static void op_safe_c_star_a(s7_scheme *sc)
{
  sc->args = fx_call(sc, cdr(sc->code));
  if (is_symbol_and_keyword(sc->args))               /* (blocks3 (car (list :asdf))) */
    error_nr(sc, sc->syntax_error_symbol,
	     set_elist_4(sc, wrap_string(sc, "~A: keyword ~S, but no value: ~S", 32), car(sc->code), sc->args, sc->code));
  /* scheme-level define* here also gives "not a parameter name" */
  sc->args = list_1(sc, sc->args);
  sc->code = opt1_cfunc(sc->code);
  /* one arg, so it's not a keyword; all we need to do is fill in the defaults */
  apply_c_function_star_fill_defaults(sc, 1);
}

static void op_safe_c_star_aa(s7_scheme *sc)
{
  sc->args = fx_call(sc, cdr(sc->code));
  set_car(sc->t2_2, fx_call(sc, cddr(sc->code)));
  set_car(sc->t2_1, sc->args);
  sc->args = sc->t2_1;
  sc->code = opt1_cfunc(sc->code);
  apply_c_function_star(sc);
}


static void op_safe_c_ps(s7_scheme *sc)
{
  push_stack_no_args_direct(sc, OP_SAFE_C_PS_1); /* got to wait in this case */
  sc->code = cadr(sc->code);
}

static void op_safe_c_ps_1(s7_scheme *sc)
{
  set_car(sc->t2_2, lookup(sc, caddr(sc->code)));
  set_car(sc->t2_1, sc->value);
  sc->value = fn_proc(sc->code)(sc, sc->t2_1);
}

static void op_safe_c_sp(s7_scheme *sc)
{
  s7_pointer args = cdr(sc->code);
  check_stack_size(sc);
  push_stack(sc, (opcode_t)T_Op(opt1_any(args)), lookup(sc, car(args)), sc->code);
  sc->code = cadr(args);
}

static void op_safe_c_sp_1(s7_scheme *sc)
{
  /* we get here from many places (op_safe_c_sp for example), but all are safe */
  sc->value = fn_proc(sc->code)(sc, with_list_t2(sc, sc->args, sc->value));
}

static void op_safe_add_sp_1(s7_scheme *sc)
{
  if ((is_t_integer(sc->args)) && (is_t_integer(sc->value)))
    sc->value = add_if_overflow_to_real_or_big_integer(sc, integer(sc->args), integer(sc->value));
  else sc->value = add_p_pp(sc, sc->args, sc->value);
}

static void op_safe_multiply_sp_1(s7_scheme *sc)
{
  if ((is_t_real(sc->args)) && (is_t_real(sc->value)))
    sc->value = make_real(sc, real(sc->args) * real(sc->value));
  else sc->value = multiply_p_pp(sc, sc->args, sc->value);
}

static void op_safe_c_pc(s7_scheme *sc)
{
  s7_pointer args = cdr(sc->code);
  check_stack_size(sc); /* b dyn */
  push_stack(sc, OP_SAFE_C_PC_1, opt3_con(args), sc->code);
  sc->code = car(args);
}

static void op_safe_c_pc_1(s7_scheme *sc) {sc->value = fn_proc(sc->code)(sc, with_list_t2(sc, sc->value, sc->args));}

static void op_safe_c_cp(s7_scheme *sc)
{
  s7_pointer args = cdr(sc->code);
  /* it's possible in a case like this to overflow the stack -- s7test has a deeply
   *   nested expression involving (+ c (+ c (+ ... ))) all opt'd as safe_c_cp -- if we're close
   *   to the stack end at the start, it runs off the end.  Normally the stack increase in
   *   the reader protects us, but a call/cc can replace the original stack with a much smaller one.
   */
  check_stack_size(sc);
  push_stack(sc, (opcode_t)T_Op(opt1_any(args)), opt3_any(args), sc->code); /* to safe_add_sp_1 for example */
  sc->code = cadr(args);
}

static Inline void inline_op_safe_c_s(s7_scheme *sc) /* called twice in eval c/cl_s many hits */
{
  sc->value = fn_proc(sc->code)(sc, with_list_t1(sc, lookup(sc, cadr(sc->code))));
}
/* if op_safe_c_t added and set in fx_tree_in, we get a few hits, but nothing significant.
 *   if that had worked, it would be interesting to set opt1(cdr) to the fx_tree fx_proc, (init to fx_c_s), then call that here.
 *   opt1(cdr) is not used here, opt3_byte happens a few times, but opt2_direct clobbers opt2_fx sometimes
 *   (also need fx_annotate cdr(expr) in optimize_c_function_one_arg)
 */

static Inline void inline_op_safe_c_ss(s7_scheme *sc) /* called twice in eval c/cl_ss many hits */
{
  sc->value = fn_proc(sc->code)(sc, with_list_t2(sc, lookup(sc, cadr(sc->code)), lookup(sc, opt1_sym(cdr(sc->code)))));
}

static void op_safe_c_sc(s7_scheme *sc)
{
  sc->value = fn_proc(sc->code)(sc, with_list_t2(sc, lookup(sc, cadr(sc->code)), opt1_con(cdr(sc->code))));
}

static void op_cl_a(s7_scheme *sc) {sc->value = fn_proc(sc->code)(sc, with_list_t1(sc, fx_call(sc, cdr(sc->code))));}

static inline void op_cl_aa(s7_scheme *sc)
{
  gc_protect_via_stack(sc, fx_call(sc, cdr(sc->code)));
  set_car(sc->t2_2, fx_call(sc, cddr(sc->code)));
  set_car(sc->t2_1, T_Ext(gc_protected1(sc)));
  unstack_gc_protect(sc);
  sc->value = fn_proc(sc->code)(sc, sc->t2_1);
}

static void op_cl_fa(s7_scheme *sc)
{
  const s7_pointer code = cdadr(sc->code);
  set_car(sc->t2_2, fx_call(sc, cddr(sc->code)));
  set_car(sc->t2_1, make_closure_gc_checked(sc, car(code), cdr(code), T_CLOSURE | ((!s7_is_proper_list(sc, car(sc->code))) ? T_COPY_ARGS : 0), CLOSURE_ARITY_NOT_SET));
  /* arg1 lambda can be any arity, but it must be applicable to one arg (the "a" above) */
  /* was checking is_symbol(car(sc->code) i.e. is arglist a symbol, but we need T_COPY_ARGS if arglist is '(a . b) as well (can this happen here?) */
  sc->value = fn_proc(sc->code)(sc, sc->t2_1);
}

static inline void op_map_for_each_fa(s7_scheme *sc)
{
  const s7_pointer code = sc->code;
  sc->value = fx_call(sc, cddr(code));
  if (is_null(sc->value))
    sc->value = (fn_proc_unchecked(code)) ? sc->unspecified : sc->nil;
  else
    {
      sc->code = opt3_pair(code); /* cdadr(code); */
      sc->temp8 = make_closure_gc_checked(sc, car(sc->code), cdr(sc->code), T_CLOSURE, 1); /* arity=1 checked in optimizer */
      sc->value = (fn_proc_unchecked(code)) ? g_for_each_closure(sc, sc->temp8, sc->value) : g_map_closure(sc, sc->temp8, sc->value);
      sc->temp8 = sc->unused;
    }
}

static void op_map_for_each_faa(s7_scheme *sc)
{
  const s7_pointer arg2p = cddr(sc->code), code = sc->code;
  sc->value = fx_call(sc, arg2p);
  sc->args = fx_call(sc, cdr(arg2p));
  if ((is_null(sc->value)) || (is_null(sc->args)))
    sc->value = (fn_proc_unchecked(code)) ? sc->unspecified : sc->nil;
  else
    {
      sc->code = opt3_pair(code); /* cdadr(code); */
      sc->temp8 = make_closure_gc_checked(sc, car(sc->code), cdr(sc->code), T_CLOSURE, 2); /* arity=2 checked in optimizer */
      sc->value = (fn_proc_unchecked(code)) ? g_for_each_closure_2(sc, sc->temp8, sc->value, sc->args) : g_map_closure_2(sc, sc->temp8, sc->value, sc->args);
      sc->temp8 = sc->unused;
    }
}

static void op_cl_na(s7_scheme *sc)
{
  const s7_pointer val = safe_list_if_possible(sc, opt3_arglen(cdr(sc->code)));
  if (in_heap(val)) gc_protect_via_stack(sc, val);
  for (s7_pointer args = cdr(sc->code), p = val; is_pair(args); args = cdr(args), p = cdr(p))
    set_car(p, fx_call(sc, args));
  sc->value = fn_proc(sc->code)(sc, val);
  if (!in_heap(val))
    clear_safe_list_in_use(sc, val);
  else
    /* the fn_proc call might push its own op (e.g. for-each/map) so we have to check for that */
    if (stack_top_op(sc) == OP_GC_PROTECT) unstack_gc_protect(sc);
}

static void op_cl_sas(s7_scheme *sc)
{
  set_car(sc->t3_2, fx_call(sc, cddr(sc->code)));
  set_car(sc->t3_1, lookup(sc, cadr(sc->code)));
  set_car(sc->t3_3, lookup(sc, cadddr(sc->code)));
  sc->value = fn_proc(sc->code)(sc, sc->t3_1);
}

static inline void op_safe_c_pp(s7_scheme *sc)
{
  s7_pointer args = cdr(sc->code);
  check_stack_size(sc);
  push_stack_no_args_direct(sc, OP_SAFE_C_PP_1); /* first arg = p, if mv -> op_safe_c_pp_3 */
  sc->code = car(args);
}

static void op_safe_c_pp_1(s7_scheme *sc)
{
  push_stack(sc, (opcode_t)T_Op(opt1_any(cdr(sc->code))), sc->value, sc->code); /* args[i.e. sc->value] = first value, func(args, value) if no mv */
  sc->code = caddr(sc->code);
}

static void op_safe_c_pp_3_mv(s7_scheme *sc)
{
  /* we get here if the first arg returned multiple values */
  push_stack(sc, OP_SAFE_C_PP_5, copy_proper_list(sc, sc->value), sc->code); /* copy is needed here */
  sc->code = caddr(sc->code);
}

static void op_safe_c_pp_5(s7_scheme *sc)
{
  /* 1 mv, 2 normal (else mv->6), sc->args was copied above (and this is a safe c function so its args are in no danger) */
  if (is_null(sc->args))
    sc->args = list_1(sc, sc->value); /* plist here and below, but this is almost never called */
  else
    {
      s7_pointer p;
      for (p = sc->args; is_pair(cdr(p)); p = cdr(p));
      set_cdr(p, list_1(sc, sc->value));
    }
  sc->code = c_function_base(opt1_cfunc(sc->code));
  if (type(sc->code) == T_C_FUNCTION)
    sc->value = apply_c_function_unopt(sc, sc->code, sc->args);
  else apply_c_rst_no_req_function(sc);
}

static void op_safe_c_3p(s7_scheme *sc)
{
  check_stack_size(sc);
  push_stack_no_args_direct(sc, OP_SAFE_C_3P_1);
  sc->code = cadr(sc->code);
}

static void op_safe_c_3p_1(s7_scheme *sc)
{
  sc->args = sc->value;                      /* possibly fx/gx? and below */
  push_stack_direct(sc, OP_SAFE_C_3P_2);
  sc->code = caddr(sc->code);
}

static void op_safe_c_3p_1_mv(s7_scheme *sc) /* here only if sc->value is mv */
{
  sc->args = sc->value;
  push_stack_direct(sc, OP_SAFE_C_3P_2_MV);
  sc->code = caddr(sc->code);
}

static void op_safe_c_3p_2(s7_scheme *sc)
{
  gc_protect_via_stack(sc, sc->value);
  check_stack_size(sc);
  push_stack_direct(sc, OP_SAFE_C_3P_3);
  sc->code = cadddr(sc->code);
}

static void op_safe_c_3p_2_mv(s7_scheme *sc) /* here from 1 + 2mv, or 1_mv with 2 or 2mv */
{
  gc_protect_via_stack(sc, sc->value);
  push_stack_direct(sc, OP_SAFE_C_3P_3_MV);
  sc->code = cadddr(sc->code);
}

static void op_safe_c_3p_3(s7_scheme *sc)
{
  set_car(sc->t3_3, sc->value);
  set_car(sc->t3_1, sc->args);
  set_car(sc->t3_2, gc_protected1(sc));
  unstack_gc_protect(sc);
  sc->value = fn_proc(sc->code)(sc, sc->t3_1);
}

static void op_safe_c_3p_3_mv(s7_scheme *sc)
{
  s7_pointer p;
  const s7_pointer p1 = ((is_pair(sc->args)) && (car(sc->args) == sc->unused)) ? cdr(sc->args) : list_1(sc, sc->args);
  const s7_pointer ps1 = gc_protected1(sc);
  const s7_pointer p2 = ((is_pair(ps1)) && (car(ps1) == sc->unused)) ? cdr(ps1) : list_1(sc, ps1);
  const s7_pointer p3 = ((is_pair(sc->value)) && (car(sc->value) == sc->unused)) ? cdr(sc->value) : list_1(sc, sc->value);
  unstack_gc_protect(sc);
  for (p = p1; is_pair(cdr(p)); p = cdr(p));
  set_cdr(p, p2);
  for (p = cdr(p); is_pair(cdr(p)); p = cdr(p));
  set_cdr(p, p3);
  sc->args = p1;
  sc->code = c_function_base(opt1_cfunc(sc->code));
  if (type(sc->code) == T_C_FUNCTION)
    sc->value = apply_c_function_unopt(sc, sc->code, sc->args);
  else apply_c_rst_no_req_function(sc);
}

static Inline bool inline_collect_np_args(s7_scheme *sc, opcode_t op, s7_pointer args) /* called (all hits:)op_any_c_np_1/mv and eval, tlet (cb/set) */
{
  sc->args = args;
  for (s7_pointer p = sc->code; is_pair(p); p = cdr(p))
    if (has_fx(p))
      sc->args = cons(sc, sc->value = fx_call(sc, p), sc->args); /* reversed before apply in OP_ANY_C_NP_1 */
    else
      {
	push_stack(sc, op, sc->args, cdr(p));
	sc->code = T_Pair(car(p));
	return(true);
      }
  return(false);
}

static bool collect_np_args(s7_scheme *sc, opcode_t op, s7_pointer args) {return(inline_collect_np_args(sc, op, args));}

static /* inline */ bool op_any_c_np(s7_scheme *sc) /* code: (func . args) where at least one arg is not fxable */
{
  sc->args = sc->nil;
  for (s7_pointer args = cdr(sc->code); is_pair(args); args = cdr(args))
    if (has_fx(args))
      sc->args = cons(sc, sc->value = fx_call(sc, args), sc->args); /* reversed before apply in OP_ANY_C_NP_1 */
    else
      {
	if (sc->op_stack_now >= sc->op_stack_end)
	  resize_op_stack(sc);
	push_op_stack(sc, sc->code);
	check_stack_size(sc);
	push_stack(sc, ((intptr_t)((is_pair(cdr(args))) ? OP_ANY_C_NP_1 : OP_ANY_C_NP_2)), sc->args, cdr(args));
	sc->code = T_Pair(car(args));
	return(true); /* goto EVAL */
      }
  sc->args = proper_list_reverse_in_place(sc, sc->args);
  sc->value = fn_proc(sc->code)(sc, sc->args);
  return(false); /* continue */
}

static Inline bool inline_op_any_c_np_1(s7_scheme *sc) /* called once in eval, tlet (cb/set) */
{
  /* in-coming sc->value has the current arg value, sc->args is all previous args, sc->code is on op-stack */
  if (inline_collect_np_args(sc, OP_ANY_C_NP_1, cons(sc, sc->value, sc->args)))
    return(true);  /* goto EVAL */
  sc->args = proper_list_reverse_in_place(sc, sc->args);
  sc->code = pop_op_stack(sc);
  sc->value = fn_proc(sc->code)(sc, sc->args);
  return(false);  /* continue?? */
}

static void op_any_c_np_2(s7_scheme *sc)
{
  sc->args = proper_list_reverse_in_place(sc, sc->args = cons(sc, sc->value, sc->args));
  sc->code = pop_op_stack(sc);
  sc->value = fn_proc(sc->code)(sc, sc->args);
  /* continue */
}

static bool op_any_c_np_mv(s7_scheme *sc)
{
  /* we're looping through fp cases here, so sc->value can be non-mv after the first */
  if (collect_np_args(sc, OP_ANY_C_NP_MV, (is_multiple_value(sc->value)) ? revappend(sc, sc->value, sc->args) : cons(sc, sc->value, sc->args)))
    return(true); /* goto EVAL */
  sc->args = proper_list_reverse_in_place(sc, sc->args);
  sc->code = c_function_base(opt1_cfunc(pop_op_stack(sc)));
  return(false); /* goto APPLY */
}

static void op_any_closure_np(s7_scheme *sc)
{
  s7_pointer args = cdr(sc->code);
  check_stack_size(sc);
  if (sc->op_stack_end - sc->op_stack_now < 2)
    resize_op_stack(sc);
  push_op_stack(sc, sc->code);
  push_op_stack(sc, opt1_lambda(sc->code)); /* save func before arg evaluation: a recursive call can overwrite opt1 */
  if (has_fx(args))
    {
      sc->args = fx_call(sc, args);
      sc->args = list_1(sc, sc->args);
      for (args = cdr(args); (is_pair(args)) && (has_fx(args)); args = cdr(args))
	sc->args = cons_unchecked(sc, fx_call(sc, args), sc->args);
    }
  else sc->args = sc->nil;
  push_stack(sc, ((intptr_t)((is_pair(cdr(args))) ? OP_ANY_CLOSURE_NP_1 : OP_ANY_CLOSURE_NP_2)), sc->args, cdr(args));
  sc->code = T_Pair(car(args));
}

static void op_any_closure_np_end(s7_scheme *sc)
{
  s7_pointer args, func;
  sc->args = proper_list_reverse_in_place(sc, sc->args); /* needed in either case -- closure_pars(func) is not reversed */
  func = pop_op_stack(sc);       /* saved before arg evaluation; opt1 can be overwritten by a recursive call */
  sc->code = pop_op_stack(sc);
  if (is_safe_closure(func))
    {
      s7_pointer slot;
      const s7_int id = ++sc->let_number;
      set_curlet(sc, closure_let(func));
      let_set_id(sc->curlet, id);
      for (slot = let_slots(sc->curlet), args = sc->args; is_not_slot_end(slot); slot = next_slot(slot), args = cdr(args))
	{
	  slot_set_value(slot, car(args));
	  symbol_set_local_slot(slot_symbol(slot), id, slot);
	  /* don't free sc->args -- it might be needed in the error below */
	}
      if (is_not_slot_end(slot))
	error_nr(sc, sc->wrong_number_of_args_symbol, set_elist_3(sc, not_enough_arguments_string, sc->code, sc->args));
    }
  else
    {
      s7_pointer pars = closure_pars(func), last_slot;
      const s7_pointer let = inline_make_let(sc, closure_let(func));
      const s7_int id = let_id(let);

      begin_temp(sc->y, let);
      last_slot = make_slot(sc, car(pars), car(sc->args));
      slot_set_next(last_slot, slot_end);
      let_set_slots(let, last_slot);
      symbol_set_local_slot(car(pars), id, last_slot);
      for (pars = cdr(pars), args = cdr(sc->args); is_pair(pars); pars = cdr(pars), args = cdr(args))
	last_slot = add_slot_at_end(sc, id, last_slot, car(pars), car(args)); /* sets last_slot, don't free sc->args -- used below */
      set_curlet(sc, let);
      end_temp(sc->y);
#if S7_DEBUGGING
      if ((is_pair(pars)) || (is_pair(args)))
	fprintf(stderr, "%s[%d]: p: %s, args: %s\n", __func__, __LINE__, display(pars), display(args));
      if (is_pair(pars))
	error_nr(sc, sc->wrong_number_of_args_symbol, set_elist_3(sc, not_enough_arguments_string, sc->code, sc->args));
#endif
    }
  if (is_pair(args))  /* these checks are needed because multiple-values might evade earlier arg num checks */
    error_nr(sc, sc->wrong_number_of_args_symbol, set_elist_3(sc, too_many_arguments_string, sc->code, sc->args));
  sc->code = closure_body(func);
  if_pair_set_up_begin(sc);
}

static void op_safe_c_ap(s7_scheme *sc)
{
  const s7_pointer code = cdr(sc->code);
  const s7_pointer val = cdr(code);
  check_stack_size(sc);
  sc->args = fx_call(sc, code);
  push_stack_direct(sc, (opcode_t)T_Op(opt1_any(code))); /* safe_c_sp cases, mv->safe_c_sp_mv */
  sc->code = car(val);
}

static void op_safe_c_pa(s7_scheme *sc)
{
  const s7_pointer args = cdr(sc->code);
  check_stack_size(sc);
  push_stack_no_args_direct(sc, OP_SAFE_C_PA_1);
  sc->code = car(args);
}

static void op_safe_c_pa_1(s7_scheme *sc)
{
  sc->args = sc->value;                                /* fx* might change sc->value */
  set_car(sc->t2_2, fx_call(sc, cddr(sc->code)));
  set_car(sc->t2_1, sc->args);
  sc->value = fn_proc(sc->code)(sc, sc->t2_1);
}

static void op_c_nc(s7_scheme *sc)
{
  if (car(sc->code) != sc->values_symbol) /* (define (f) (let ((val (catch #t (lambda () (error 1 2 3)) (lambda args (list 2 3 4))))) val)) (f) */
    {
      const s7_pointer new_args = make_list(sc, opt3_arglen(cdr(sc->code)), sc->unused);
      for (s7_pointer args = cdr(sc->code), p = new_args; is_pair(args); args = cdr(args), p = cdr(p)) set_car(p, car(args));
      sc->temp3 = new_args; /* desperation? */
      sc->value = fn_proc(sc->code)(sc, new_args);
      sc->temp3 = sc->unused;
    }
  else
    { /* opt2 = splice_in_values */
      set_needs_copied_args(cdr(sc->code)); /* needed, see s7test, set_multiple_value which currently aborts if not a heap pointer */
      sc->value = splice_in_values(sc, cdr(sc->code));
    }
}

static void op_c_na(s7_scheme *sc)  /* (set-cdr! lst ()) */
{
  const s7_pointer new_args = make_list(sc, opt3_arglen(cdr(sc->code)), sc->unused);
  gc_protect_via_stack(sc, new_args);
  for (s7_pointer args = cdr(sc->code), p = new_args; is_pair(args); args = cdr(args), p = cdr(p))
    set_car(p, fx_call(sc, args));
  unstack_gc_protect(sc);
  sc->temp3 = new_args; /* desperation? */
  sc->value = fn_proc(sc->code)(sc, new_args);
  sc->temp3 = sc->unused;
}

static void op_c_a(s7_scheme *sc)
{
  sc->value = fx_call(sc, cdr(sc->code)); /* gc protect result before list_1 */
  sc->args = list_1(sc, sc->value);
  sc->value = fn_proc(sc->code)(sc, sc->args);
}

static void op_c_p(s7_scheme *sc)
{
  push_stack_no_args_direct(sc, OP_C_P_1);
  sc->code = T_Pair(cadr(sc->code));
}

static inline void op_c_ss(s7_scheme *sc)
{
  sc->args = list_2(sc, lookup(sc, cadr(sc->code)), lookup(sc, caddr(sc->code)));
  sc->value = fn_proc(sc->code)(sc, sc->args);
}

static void op_c_sc(s7_scheme *sc)
{
  sc->args = list_2(sc, lookup(sc, cadr(sc->code)), opt3_con(cdr(sc->code))); /* caddr(sc->code)) */
  sc->value = fn_proc(sc->code)(sc, sc->args);
}

static void op_c_ap(s7_scheme *sc)
{
  sc->args = fx_call(sc, cdr(sc->code));
  push_stack_direct(sc, OP_C_AP_1);                   /* op_c_ap_1 sends us to apply which calls check_stack_size I think */
  sc->code = caddr(sc->code);
}

static void op_c_aa(s7_scheme *sc)
{
  gc_protect_via_stack(sc, fx_call(sc, cdr(sc->code)));
  set_gc_protected2(sc, fx_call(sc, cddr(sc->code)));
  sc->value = list_2(sc, gc_protected1(sc), gc_protected2(sc));
  unstack_gc_protect(sc);                             /* fn_proc here is unsafe so clear stack first */
  sc->value = fn_proc(sc->code)(sc, sc->value);
}

static inline void op_c_s(s7_scheme *sc)
{
  sc->args = list_1(sc, lookup_checked(sc, cadr(sc->code)));
  sc->value = fn_proc(sc->code)(sc, sc->args);
}

static Inline void inline_op_apply_ss(s7_scheme *sc)  /* called once in eval, sg: all time spent in proper_list check */
{
  sc->args = lookup(sc, opt2_sym(sc->code));
  if (!s7_is_proper_list(sc, sc->args))
    error_nr(sc, sc->syntax_error_symbol, set_elist_2(sc, wrap_string(sc, "apply: improper list of arguments: ~S", 37), sc->args));
  sc->code = lookup(sc, cadr(sc->code));              /* global search here was slower (e.g. tauto) */
  if (needs_copied_args(sc->code))
    sc->args = copy_proper_list(sc, sc->args);
}

static void op_apply_sa(s7_scheme *sc)
{
  const s7_pointer args = cdr(sc->code);
  sc->args = fx_call(sc, cdr(args));
  if (!s7_is_proper_list(sc, sc->args))
    error_nr(sc, sc->syntax_error_symbol, set_elist_2(sc, wrap_string(sc, "apply: improper list of arguments: ~S", 37), sc->args));
  sc->code = lookup_global(sc, car(args));
  if (needs_copied_args(sc->code))
    sc->args = copy_proper_list(sc, sc->args);
}

static void op_apply_sl(s7_scheme *sc)
{
  s7_pointer args = cdr(sc->code);
  sc->args = fx_call(sc, cdr(args));
  sc->code = lookup_global(sc, car(args));
}

static bool op_pair_pair(s7_scheme *sc)
{
  if (!is_pair(car(sc->code))) /* (for-each (macro* (a . b) `(cons ,a ,b)) #(0 1) (list '(values +) -1)) sc->code is (-1) */
    {
      clear_optimize_op(sc->code);
      return(false);
    }
  if (sc->stack_end >= sc->stack_resize_trigger - 8) /* -8 so the next two push_stacks don't hit the resize_trigger before we can check for cyclic code */
    check_for_cyclic_code(sc, sc->code);             /* calls resize_stack */
  push_stack_no_args_direct(sc, OP_EVAL_ARGS);       /* eval args goes immediately to cdr(sc->code) */
  /* don't put check_stack_size here! */
  push_stack_no_args(sc, OP_EVAL_ARGS, car(sc->code));
  sc->code = caar(sc->code);
  return(true);
}

static bool op_pair_sym(s7_scheme *sc)
{
  if (!is_symbol(car(sc->code)))  /* (for-each (macro* (a . b) `(cons ,a ,b)) #(0 1) (list `+ -1)) ! sc->code is (-1) */
    {
      clear_optimize_op(sc->code);
      return(false);
    }
  sc->value = lookup_global(sc, car(sc->code));
  return(true);
}

static void op_eval_set3(s7_scheme *sc)
{
  push_stack(sc, is_null(cdr(sc->code)) ? OP_EVAL_SET3_NO_MV : OP_EVAL_SET3, sc->args, cdr(sc->code));
  sc->code = car(sc->code);
  sc->cur_op = optimize_op(sc->code);
}

static void op_eval_set3_no_mv(s7_scheme *sc)
{
  sc->args = pair_append(sc, sc->args, list_1(sc, sc->value));
  sc->code = pop_op_stack(sc);    /* args = (ind... val), code = setter */
}

static void op_eval_args1(s7_scheme *sc)
{
  /* implicit_iterator and implicit_c_object, sc->code is ignored, so we can skip to apply in eval */
  sc->code = pop_op_stack(sc);
  sc->args = cons(sc, sc->value, sc->args);
  sc->args = proper_list_reverse_in_place(sc, sc->args);
}

static void op_eval_args2(s7_scheme *sc)
{
  sc->code = pop_op_stack(sc);
  sc->args = (is_null(sc->args)) ? list_1(sc, sc->value) : proper_list_reverse_in_place(sc, cons(sc, sc->value, sc->args));
  /* there's only one push of eval_args2; we could check sc->args==sc->nil there and push eval_args6, timp mv misc ? but we have to check somewhere */
}

static void op_eval_args3(s7_scheme *sc)
{
  s7_pointer val = sc->code;
  if (is_symbol(val))
    val = lookup_checked(sc, val);
  sc->args = proper_list_reverse_in_place(sc, cons_unchecked(sc, val, cons(sc, sc->value, sc->args)));
  sc->code = pop_op_stack(sc);
}

static void op_eval_args5(s7_scheme *sc)      /* sc->value is the last arg, sc->code is the previous */
{
  sc->args = proper_list_reverse_in_place(sc, cons_unchecked(sc, sc->value, cons(sc, sc->code, sc->args)));
  sc->code = pop_op_stack(sc);
}

static bool eval_args_no_eval_args(s7_scheme *sc)
{
  if (is_any_macro(sc->value))
    {
      if (!s7_is_proper_list(sc, cdr(sc->code)))
	error_nr(sc, sc->syntax_error_symbol, set_elist_2(sc, wrap_string(sc, "improper list of arguments: ~S", 30), sc->code));
      sc->args = cdr(sc->code);
      if (is_symbol(car(sc->code))) /* not ((f p) args...) where (f p) has returned a macro, op_macro_d assumes car is a symbol */
	{
	  if (is_macro(sc->value))
	    set_optimize_op(sc->code, fixup_macro_d(sc, OP_MACRO_D, sc->value));
	  else
	    if (is_macro_star(sc->value))
	      set_optimize_op(sc->code, fixup_macro_d(sc, OP_MACRO_STAR_D, sc->value));
	}
      sc->code = sc->value;
      return(true);
    }
  if (is_syntactic_pair(sc->code)) /* (define progn begin) (progn (display "hi") (+ 1 23)) */
    sc->cur_op = optimize_op(sc->code);
  else
    {
      sc->cur_op = syntax_opcode(sc->value);
      if ((is_symbol(car(sc->code))) &&  /* don't opt pair to syntax op if sc->value is actually an arg not the op! ((write and)) should not be op_and */
	  ((car(sc->code) == syntax_symbol(sc->value)) || (lookup_global(sc, car(sc->code)) == sc->value)))
	pair_set_syntax_op(sc->code, sc->cur_op);
      /* weird that sc->cur_op setting above seems ok, but OP_PAIR_PAIR hangs?? */
    }
  return(false);
}

static s7_pointer unbound_last_arg(s7_scheme *sc, s7_pointer head)
{
  /* save call-state before autoload/error-hook invocations */
  const s7_int loc = port_location(current_input_port(sc));
  const s7_pointer ops = op_stack_entry(sc);
  const s7_pointer args = sc->args; /* maybe GC protect? */
  const s7_pointer val = check_autoload_and_error_hook(sc, head);
  if (val == sc->undefined)
    {
      const bool probably_in_repl = ((location_to_line(loc) == 0) || (safe_strcmp("*stdin*", string_value(sc->file_names[location_to_file(loc)]))));
      sc->w = (is_null(sc->args)) ? list_1(sc, head) : proper_list_reverse_in_place(sc, cons(sc, head, args));
      sc->w = cons_unchecked(sc, ops, sc->w);
      error_nr(sc, sc->unbound_variable_symbol,
	       (probably_in_repl) ?
	       set_elist_3(sc, wrap_string(sc, "'~S is unbound in ~S", 20), head, sc->w) :
	       set_elist_5(sc, wrap_string(sc, "'~S is unbound in ~S (~A[~D])", 29), head, sc->w,
			   sc->file_names[location_to_file(loc)],
			   wrap_integer(sc, location_to_line(loc))));
    }
  return(val);
}

static inline void eval_last_arg(s7_scheme *sc, s7_pointer head) /* one call, eval 91557 */
{
  /* here we've reached the last arg, it is not a pair */
  if (!is_null(cdr(sc->code)))
    improper_arglist_error_nr(sc);
  if (is_symbol(head))
    {
      s7_pointer val = lookup_unexamined(sc, head);
      sc->code = (val) ? val : unbound_last_arg(sc, head);
    }
  else sc->code = head;
  sc->args = (is_null(sc->args)) ? list_1(sc, sc->code) : proper_list_reverse_in_place(sc, cons(sc, sc->code, sc->args));
  sc->code = pop_op_stack(sc);
}

static s7_pointer unbound_args_last_arg(s7_scheme *sc, s7_pointer head)
{
  /* save call-state before autoload/error-hook invocations */
  const s7_int loc = port_location(current_input_port(sc));
  const s7_pointer ops = op_stack_entry(sc);
  const s7_pointer args = sc->args; /* maybe GC protect? */
  const s7_pointer value = sc->value;
  const s7_pointer val = check_autoload_and_error_hook(sc, head);
  if (val == sc->undefined)
    {
      const bool probably_in_repl = ((location_to_line(loc) == 0) || (safe_strcmp("*stdin*", string_value(sc->file_names[location_to_file(loc)]))));
      sc->w = cons(sc, value, args); /* GC protect this info */
      sc->w = cons_unchecked(sc, head, sc->w);
      sc->w = cons_unchecked(sc, ops, proper_list_reverse_in_place(sc, sc->w));
      error_nr(sc, sc->unbound_variable_symbol,
	       (probably_in_repl) ?
	       set_elist_3(sc, wrap_string(sc, "'~S is unbound in ~S", 20), head, sc->w) :
	       set_elist_5(sc, wrap_string(sc, "'~S is unbound in ~S (~A[~D])", 29), head, sc->w,
			   sc->file_names[location_to_file(loc)], wrap_integer(sc, location_to_line(loc))));
    }
  return(val);
}


static /* inline */ bool eval_args_last_arg(s7_scheme *sc) /* inline: no diff tmisc, small diff tmac (3) */
{
  const s7_pointer head = car(sc->code);  /* we're at the last arg, sc->value is the previous one, not yet saved in the args list */
  if (is_pair(head))
    {
      if (sc->stack_end >= sc->stack_resize_trigger)
	check_for_cyclic_code(sc, sc->code);
      push_stack(sc, OP_EVAL_ARGS5, sc->args, sc->value);
      sc->code = head;
      return(true);
    }
  /* get the last arg */
  if (is_symbol(head))
    {
      s7_pointer val = lookup_unexamined(sc, head);
      sc->code = (val) ? val : unbound_args_last_arg(sc, head);
    }
  else sc->code = head;
  /* get the current arg, which is not a list */
  sc->args = proper_list_reverse_in_place(sc, cons_unchecked(sc, sc->code, cons(sc, sc->value, sc->args)));
  sc->code = pop_op_stack(sc);
  return(false);
}

static inline void eval_args_pair_car(s7_scheme *sc)
{
  const s7_pointer code = cdr(sc->code);
  if (sc->stack_end >= sc->stack_resize_trigger)
    check_for_cyclic_code(sc, sc->code); /* calls resize_stack */
  if (is_null(code))
    push_stack_no_code(sc, OP_EVAL_ARGS2, sc->args);
  else
    {
      if (!is_pair(code))            /* (= 0 '(1 . 2) . 3) */
	improper_arglist_error_nr(sc);
      if ((is_null(cdr(code))) &&
	  (!is_pair(car(code))))
	push_stack(sc, OP_EVAL_ARGS3, sc->args, car(code));
      else push_stack(sc, OP_EVAL_ARGS4, sc->args, code);
    }
  sc->code = car(sc->code);
}

static bool eval_car_pair(s7_scheme *sc)
{
  const s7_pointer code = sc->code, head = car(sc->code);

  /* evaluate the inner list but that list can be circular: head: #1=(#1# #1#)! and the cycle can be well-hidden -- #1=((#1 2) . 2) and other such stuff */
  if (sc->stack_end >= sc->stack_resize_trigger)
    check_for_cyclic_code(sc, code);

  if (is_symbol_and_syntactic(car(head)))
    /* was checking for is_syntactic (pair or symbol) here but that can be confused by successive optimizer passes: (define (hi) (((lambda () list)) 1 2 3)) etc */
    {
      if (!no_int_opt(code))
	{
	  /* lambda */
	  if ((car(head) == sc->lambda_symbol) &&           /* ((lambda ...) expr) */
	      (is_pair(cddr(head))) && (s7_is_proper_list(sc, cddr(head)))) /* not dotted! */
	    {
	      const s7_pointer args = cadr(head);
	      set_opt3_pair(code, cddr(head));              /* lambda body */
	      if ((is_null(args)) && (is_null(cdr(code))))
		{
		  set_optimize_op(code, OP_F);    	    /* ((lambda () ...)) */
		  return(false);
		}
	      if (is_pair(args))
		{
		  if ((is_normal_symbol(car(args))) && (!is_constant(sc, car(args))) &&
		      (is_pair(cdr(code))) && (is_fxable(sc, cadr(code))))
		    {
		      set_opt3_sym(cdr(code), car(args));   /* new curlet symbol #1 (first arg of lambda) */
		      if ((is_null(cdr(args))) && (is_null(cddr(code))))
			{
			  fx_annotate_args(sc, cdr(code), sc->curlet); /* ((lambda (x) ...) expr) */
			  set_optimize_op(code, OP_F_A);
			  return(false);
			}
		      if ((is_pair(cdr(args))) && (is_pair(cddr(code))) && (is_fxable(sc, caddr(code))) &&
			  (is_null(cddr(args))) && (is_null(cdddr(code))) &&
			  (is_normal_symbol(cadr(args))) && (!is_constant(sc, cadr(args))) && (car(args) != cadr(args)))
			{
			  fx_annotate_args(sc, cdr(code), sc->curlet);
			  set_optimize_op(code, OP_F_AA);              /* ((lambda (x y) ...) expr expr) */
			  return(false);
			}}
		  set_optimize_op(code, OP_F_NP);
		}}
	  set_no_int_opt(code);
	}
      /* ((if op1 op2) args...) is another somewhat common case */
      push_stack_no_args(sc, OP_EVAL_ARGS, code);
      sc->code = head;
      if (!no_cell_opt(head))
	{
	  /* if */
	  if ((car(head) == sc->if_symbol) &&
	      (is_pair(cdr(code))) &&       /* check that we got one or two args */
	      ((is_null(cddr(code))) ||
	       ((is_pair(cddr(code))) && (is_null(cdddr(code))))))
	    {
	      check_if(sc, head);
	      if ((fx_function[optimize_op(head)]) &&
		  (is_fxable(sc, cadr(code))) &&
		  ((is_null(cddr(code))) || (is_fxable(sc, caddr(code))))) /* checked cdddr above */
		{
		  fx_annotate_args(sc, cdr(code), sc->curlet);
		  set_fx_direct(code, fx_function[optimize_op(head)]);
		  if (is_null(cddr(code)))
		    set_optimize_op(code, OP_A_A);
		  else set_optimize_op(code, ((is_symbol(cadr(code))) && (!is_pair(caddr(code))) && (!is_normal_symbol(caddr(code)))) ? OP_A_SC : OP_A_AA);
		  return(false);  /* goto eval in trailers */
		}}
	  set_no_cell_opt(head);
	}
      sc->cur_op = (opcode_t)symbol_syntax_op_checked(sc->code);
      pair_set_syntax_op(sc->code, sc->cur_op);
      return(true);
    }
  push_stack_no_args(sc, OP_EVAL_ARGS, code);
  if ((is_pair(cdr(code))) && (is_optimized(head)))
    {
      if ((fx_function[optimize_op(head)]) &&
	  (is_fxable(sc, cadr(code))) &&
	  ((is_null(cddr(code))) ||
	   ((is_fxable(sc, caddr(code))) && (is_null(cdddr(code))))))
	{
	  fx_annotate_args(sc, cdr(code), sc->curlet);
	  set_fx_direct(code, fx_function[optimize_op(head)]);
	  if (is_null(cddr(code)))
	    set_optimize_op(code, OP_A_A);
	  else set_optimize_op(code, ((is_symbol(cadr(code))) && (!is_pair(caddr(code))) && (!is_normal_symbol(caddr(code)))) ? OP_A_SC : OP_A_AA);
	  sc->code = head;
	  return(false);  /* goto eval in trailers */
	}
      if ((is_null(cddr(code))) && (is_symbol(cadr(code))))
	{
	  set_optimize_op(code, OP_P_S);
	  set_opt3_sym(code, cadr(code));
	}
      /* possible op OP_P_ALL_A runs into opt2 fx overwrites in a case like ((values set!) x 32) */
      else set_optimize_op(code, OP_PAIR_PAIR);
    }
  else set_optimize_op(code, OP_PAIR_PAIR);
  push_stack_no_args(sc, OP_EVAL_ARGS, head);
  sc->code = car(head);
  return(false);
}


/* ---------------- reader funcs for eval ---------------- */

/* safety check is at read time, so (immutable? (let-temporarily (((*s7* 'safety) 2)) #(1 2 3))) is #f
 *    but (immutable? (let-temporarily (((*s7* 'safety) 2)) (eval-string "#(1 2 3)"))) is #t
 */

/* ---------------- unknown ops ---------------- */
static bool fixup_unknown_op(s7_scheme *sc, s7_pointer code, s7_pointer func, opcode_t op)
{
  set_optimize_op(code, op);
  if (is_any_closure(func))
    set_opt1_lambda_add(code, func);
  return(true); /* for easier break from switch */
}

static bool unknown_unknown(s7_scheme *sc, s7_pointer code, opcode_t op)
{
  if ((is_symbol(car(code))) &&
      (!is_bound_symbol(sc, car(code))))
    unbound_variable_error_nr(sc, car(code));
  set_optimize_op(code, op);
  return(true);
}

static bool is_immutable_and_stable(s7_scheme *sc, s7_pointer func)
{
  if (symbol_ctr(func) != 1) /* protect against (define-constant (p) (define-constant (p) ...)) */
    return(false);
  if ((is_defined_global(func)) && (is_immutable_slot(global_slot(func))))
    return(true);
  for (s7_pointer let = sc->curlet; let; let = let_outlet(let))
    if ((is_funclet(let)) && (funclet_function(let) != func))
      return(false);
  return(is_immutable_slot(s7_t_slot(sc, func)));
}

static bool op_unknown(s7_scheme *sc)
{
  const s7_pointer code = sc->code, func = sc->last_function;
  if (!func) /* can be NULL if unbound variable */
    unbound_variable_error_nr(sc, car(sc->code));
  if (SHOW_EVAL_OPS) fprintf(stderr, "  %s %s %s\n", __func__, display_truncated(func), s7_type_names[type(func)]);

  switch (type(func))
    {
    case T_CLOSURE:
    case T_CLOSURE_STAR:
      if (!has_methods(func))
	{
	  const int32_t hop = (is_immutable_and_stable(sc, car(code))) ? 1 : 0;
	  if (is_null(closure_pars(func)))
	    {
	      const s7_pointer body = closure_body(func);
	      const bool one_form = is_null(cdr(body));
	      const bool safe_case = is_safe_closure(func);
	      set_opt1_lambda_add(code, func);
	      if (one_form)
		{
		  if ((safe_case) && (is_fxable(sc, car(body))))
		    {
		      set_safe_closure(func);   /* safe because no args so no reference to funclet? needed because op_safe_thunk_a will check for it */
		      fx_annotate_arg(sc, body, sc->curlet);
		      set_safe_optimize_op(code, hop + OP_SAFE_THUNK_A);
		      set_closure_one_form_fx_arg(func);
		      sc->value = fx_safe_thunk_a(sc, sc->code);
		      return(false);
		    }
		  clear_has_fx(code);
		}
	      set_safe_optimize_op(code, hop + ((safe_case) ? OP_SAFE_THUNK : ((one_form) ? OP_THUNK_O : OP_THUNK)));
	      return(true);
	    }
	  if (is_closure_star(func))
	    {
	      set_safe_optimize_op(code, hop + ((is_safe_closure(func)) ? OP_SAFE_CLOSURE_STAR_NA_0 : OP_CLOSURE_STAR_NA));
	      set_opt1_lambda_add(code, func);
	      return(true);
	    }}
      break;

    case T_GOTO:                          return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_GOTO));
    case T_ITERATOR:                      return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_ITERATE));
    case T_BACRO: case T_MACRO:           return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_D, func)));
    case T_BACRO_STAR: case T_MACRO_STAR: return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_STAR_D, func)));

    default:
      if ((is_symbol(car(code))) &&
	  (!is_bound_symbol(sc, car(code))))
	unbound_variable_error_nr(sc, car(code));
    }
  return(fixup_unknown_op(sc, code, func, OP_S));
}

static bool fxify_closure_star_g(s7_scheme *sc, s7_pointer clo, s7_pointer code)
{
  if ((!has_methods(clo)) &&
      (closure_star_arity_to_int(sc, clo) != 0))
    {
      const int32_t hop = (is_immutable_and_stable(sc, car(code))) ? 1 : 0;
      const bool safe_case = is_safe_closure(clo);
      fx_annotate_arg(sc, cdr(code), sc->curlet);
      set_opt3_arglen(cdr(code), 1);
      if ((safe_case) && (is_null(cdr(closure_pars(clo)))))
	set_optimize_op(code, hop + OP_SAFE_CLOSURE_STAR_A1);
      else
	if (lambda_has_simple_defaults(clo))
	  {
	    if (arglist_has_rest(sc, closure_pars(clo)))
	      fixup_unknown_op(sc, code, clo, hop + ((safe_case) ? OP_SAFE_CLOSURE_STAR_NA_1 : OP_CLOSURE_STAR_NA));
	    else fixup_unknown_op(sc, code, clo, hop + ((safe_case) ?
							((is_null(cdr(closure_pars(clo)))) ? OP_SAFE_CLOSURE_STAR_A1 : OP_SAFE_CLOSURE_STAR_A) : OP_CLOSURE_STAR_A));
	    return(true);
	  }
      fixup_unknown_op(sc, code, clo, hop + ((safe_case) ? OP_SAFE_CLOSURE_STAR_NA_1 : OP_CLOSURE_STAR_NA));
      return(true);
    }
  return(false);
}

static bool op_unknown_closure_s(s7_scheme *sc, s7_pointer clo, s7_pointer code)
{
  const s7_pointer body = closure_body(clo);
  const bool one_form = is_null(cdr(body));
  const int32_t hop = (is_immutable_and_stable(sc, car(code))) ? 1 : 0;
  clear_has_fn(code);
  set_opt2_sym(code, cadr(code));

  /* code here might be (clo x) where clo is passed elsewhere as a function parameter,
   *   first time through we look it up, find a safe-closure and optimize as (say) safe_closure_s_a,
   *   next time it is something else, etc.  Rather than keep optimizing it locally, we need to
   *   back out: safe_closure_s_* -> safe_closure_s -> closure_s -> op_s_g.  Ideally we'd know
   *   this was a parameter or whatever.  The tricky case is local letrec(f) calling clo which initially
   *   thinks it is not safe, then later is set safe correctly, now outer func is called again,
   *   this time clo is safe, and we're ok from then on.
   */
  if (is_unknopt(code))
    {
      switch (op_no_hop(code))
	{
	case OP_CLOSURE_S:
	  set_optimize_op(code, (is_safe_closure(clo)) ? ((one_form) ? OP_SAFE_CLOSURE_S_O : OP_SAFE_CLOSURE_S) :  OP_S_G); break;
	case OP_CLOSURE_S_O:
	case OP_SAFE_CLOSURE_S:
	  set_optimize_op(code, ((one_form) ? OP_CLOSURE_S_O : OP_CLOSURE_S)); break;
	case OP_SAFE_CLOSURE_S_O:
	case OP_SAFE_CLOSURE_S_A:
	case OP_SAFE_CLOSURE_S_TO_S:
	case OP_SAFE_CLOSURE_S_TO_SC:
	  set_optimize_op(code, (is_safe_closure(clo)) ?
			  ((one_form) ? OP_SAFE_CLOSURE_S_O : OP_SAFE_CLOSURE_S) :
			  ((one_form) ? OP_CLOSURE_S_O : OP_CLOSURE_S));
	  break;
	default:
	  set_optimize_op(code, OP_S_G); break;
	}
      set_opt1_lambda_add(code, clo);
      return(true);
    }
  if (!is_safe_closure(clo))
    set_optimize_op(code, hop + ((one_form) ? OP_CLOSURE_S_O : OP_CLOSURE_S));
  else
    if (!is_null(cdr(body)))
      set_safe_optimize_op(code, hop + OP_SAFE_CLOSURE_S);
    else
      if (is_fxable(sc, car(body)))
	fxify_closure_s(sc, clo, code, sc->curlet, hop);
      else set_safe_optimize_op(code, hop + OP_SAFE_CLOSURE_S_O);
  /* hop if is_constant(sc, car(code)) is not foolproof here (see t967.scm):
   *    (define (f) (define-constant (f1) ... (f1))...) where each call on f makes a different f1
   */
  set_is_unknopt(code);
  set_opt1_lambda_add(code, clo);
  return(true);
}

static bool op_unknown_s(s7_scheme *sc)
{
  const s7_pointer code = sc->code, func = sc->last_function;

  if (!func) unbound_variable_error_nr(sc, car(sc->code));
  if (SHOW_EVAL_OPS) fprintf(stderr, "  %s %s\n", __func__, display_truncated(func));
  if ((S7_DEBUGGING) && (!is_normal_symbol(cadr(code)))) fprintf(stderr, "%s[%d]: not a symbol: %s\n", __func__, __LINE__, display(code));
  if ((!is_any_macro(func)) &&   /* if func is a macro, its argument can be unbound legitimately */
      (!is_bound_symbol(sc, cadr(code))))
    return(unknown_unknown(sc, sc->code, (is_normal_symbol(cadr(sc->code))) ? OP_CLEAR_OPTS : OP_S_G));
  if ((is_unknopt(code)) && (!is_closure(func)))
    return(fixup_unknown_op(sc, code, func, OP_S_G));

  switch (type(func))
    {
    case T_C_FUNCTION:
      if (!c_function_is_aritable(func, 1)) break;
    case T_C_RST_NO_REQ_FUNCTION:
      set_class_and_fn_proc(code, func);
      if ((is_safe_procedure(func)) || (c_function_call(func) == g_values))
	{
	  set_optimize_op(code, OP_SAFE_C_S);
	  sc->value = fx_c_s(sc, sc->code);
	}
      else
	{
	  set_optimize_op(code, OP_C_S);
	  op_c_s(sc);
	}
      return(false);

    case T_CLOSURE:
      if ((!has_methods(func)) && (closure_arity_to_int(sc, func) == 1))
	return(op_unknown_closure_s(sc, func, code));
      break;

    case T_CLOSURE_STAR:
      if (fxify_closure_star_g(sc, func, code)) return(true);
      break;

    case T_GOTO:
      fx_annotate_arg(sc, cdr(code), sc->curlet);
      set_opt3_arglen(cdr(code), 1);
      return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_GOTO_A));

    case T_INT_VECTOR: case T_FLOAT_VECTOR: case T_VECTOR: case T_BYTE_VECTOR: case T_COMPLEX_VECTOR:
      fx_annotate_arg(sc, cdr(code), sc->curlet);
      return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_VECTOR_REF_A));

    case T_STRING:
      fx_annotate_arg(sc, cdr(code), sc->curlet);
      return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_STRING_REF_A));

    case T_PAIR:
      fx_annotate_arg(sc, cdr(code), sc->curlet);
      return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_PAIR_REF_A));

    case T_C_OBJECT:
      if (s7_is_aritable(sc, func, 1))
	{
	  fx_annotate_arg(sc, cdr(code), sc->curlet);
	  return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_C_OBJECT_REF_A));
	}
      break;

    case T_LET:
      fx_annotate_arg(sc, cdr(code), sc->curlet);
      return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_LET_REF_A));

    case T_HASH_TABLE:
      fx_annotate_arg(sc, cdr(code), sc->curlet);
      return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_HASH_TABLE_REF_A));

    case T_CONTINUATION:
      fx_annotate_arg(sc, cdr(code), sc->curlet);
      return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_CONTINUATION_A));

    case T_BACRO: case T_MACRO:
      return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_D, func)));
    case T_BACRO_STAR: case T_MACRO_STAR:
      return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_STAR_D, func)));

    default: break;
    }
  if ((is_symbol(car(code))) &&
      (!is_slot(s7_t_slot(sc, car(code)))))
    unbound_variable_error_nr(sc, car(code));
  return(fixup_unknown_op(sc, code, func, OP_S_G));
}

static bool op_unknown_a(s7_scheme *sc)
{
  const s7_pointer code = sc->code, func = sc->last_function;
  if (!func) unbound_variable_error_nr(sc, car(sc->code));
  if (SHOW_EVAL_OPS) fprintf(stderr, "  %s %s\n", __func__, display_truncated(func));

  switch (type(func))
    {
    case T_C_FUNCTION:
      if (!c_function_is_aritable(func, 1)) break;
    case T_C_RST_NO_REQ_FUNCTION:
      clear_has_fx(code);
      set_class_and_fn_proc(code, func);
      if (is_safe_procedure(func))
	{
	  set_optimize_op(code, OP_SAFE_C_A);
	  sc->value = fx_c_a(sc, code);
	}
      else
	{
	  set_optimize_op(code, OP_C_A);
	  op_c_a(sc);
	}
      return(false);

    case T_CLOSURE:
      if ((!has_methods(func)) &&
	  (closure_arity_to_int(sc, func) == 1))
	{
	  const s7_pointer body = closure_body(func);
	  const bool safe_case = is_safe_closure(func);
	  const int32_t hop = (is_immutable_and_stable(sc, car(code))) ? 1 : 0;
	  const bool one_form = is_null(cdr(body));

	  fxify_closure_a(sc, func, one_form, safe_case, hop, code, sc->curlet);
	  set_opt1_lambda_add(code, func);
	  return(true);
	}
      break;

    case T_CLOSURE_STAR:
      if (fxify_closure_star_g(sc, func, code)) return(true);
      break;

    case T_INT_VECTOR: case T_FLOAT_VECTOR: case T_VECTOR: case T_BYTE_VECTOR: case T_COMPLEX_VECTOR:
      return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_VECTOR_REF_A));

    case T_STRING:       return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_STRING_REF_A));
    case T_PAIR:         return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_PAIR_REF_A));
    case T_C_OBJECT:     return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_C_OBJECT_REF_A));
    case T_HASH_TABLE:   return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_HASH_TABLE_REF_A));
    case T_GOTO:         return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_GOTO_A));
    case T_CONTINUATION: return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_CONTINUATION_A));
    case T_BACRO:
    case T_MACRO:        return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_D, func)));
    case T_BACRO_STAR:
    case T_MACRO_STAR:   return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_STAR_D, func)));

    case T_LET:
      {
	const s7_pointer arg1 = cadr(code);
	if ((is_quoted_symbol(sc, arg1)) || (is_symbol_and_keyword(arg1)))
	  {
	    s7_pointer sym = (is_pair(arg1)) ? cadr(arg1) : arg1;
	    if (is_keyword(sym)) sym = keyword_symbol(sym);
	    set_opt3_con(code, sym);
	    return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_LET_REF_C));
	  }
	return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_LET_REF_A)); /* "A" might be a symbol */
      }

    default: break;
    }
  if ((is_symbol(car(code))) &&
      (!is_bound_symbol(sc, car(code))))
    unbound_variable_error_nr(sc, car(code));
  return(fixup_unknown_op(sc, code, func, OP_S_A)); /* closure with methods etc */
}

static bool op_unknown_gg(s7_scheme *sc) /* we assume in eval that this always returns true */
{
  bool s1, s2;
  const s7_pointer code = sc->code, func = sc->last_function;
  if (!func) unbound_variable_error_nr(sc, car(sc->code));
  if (SHOW_EVAL_OPS) fprintf(stderr, "  %s %s\n", __func__, display_truncated(func));

  s1 = is_normal_symbol(cadr(code));
  if ((s1) &&
      (!is_bound_symbol(sc, cadr(code))))
    return(unknown_unknown(sc, sc->code, OP_CLEAR_OPTS));
  s2 = is_normal_symbol(caddr(code));
  if ((s2) &&
      (!is_bound_symbol(sc, caddr(code))))
    return(unknown_unknown(sc, sc->code, OP_CLEAR_OPTS));

  switch (type(func))
    {
    case T_C_FUNCTION:
      if (!c_function_is_aritable(func, 2)) break;
    case T_C_RST_NO_REQ_FUNCTION:
      if (is_safe_procedure(func))
	{
	  if (s1)
	    {
	      set_optimize_op(code, (s2) ? OP_SAFE_C_SS : OP_SAFE_C_SC);
	      if (s2)
		set_opt1_sym(cdr(code), caddr(code));
	      else set_opt1_con(cdr(code), caddr(code));
	    }
	  else
	    {
	      set_optimize_op(code, (s2) ? OP_SAFE_C_CS : OP_SAFE_C_NC);
	      if (s2)
		set_opt1_con(cdr(code), (is_pair(cadr(code))) ? cadadr(code) : cadr(code)); /* set_opt2_sym(cdr(code), caddr(code)); */
	    }}
      else
	{
	  set_optimize_op(code, (is_semisafe(func)) ? OP_CL_NA : OP_C_NA);
	  fx_annotate_args(sc, cdr(code), sc->curlet);
	}
      set_opt3_arglen(cdr(code), 2);
      set_class_and_fn_proc(code, func);
      return(true);

    case T_CLOSURE:
      if (has_methods(func)) break;
      if (closure_arity_to_int(sc, func) == 2)
	{
	  const s7_pointer body = closure_body(func);
	  const bool safe_case = is_safe_closure(func);
	  const int32_t hop = (is_immutable_and_stable(sc, car(code))) ? 1 : 0;
	  const bool one_form = is_null(cdr(body));

	  if ((s1) && (s2))
	    {
	      set_opt2_sym(code, caddr(code));
	      if (!one_form)
		set_optimize_op(code, hop + ((safe_case) ? OP_SAFE_CLOSURE_SS : OP_CLOSURE_SS));
	      else
		if (!safe_case)
		  set_optimize_op(code, hop + OP_CLOSURE_SS_O);
		else
		  if (!is_fxable(sc, car(body)))
		    set_safe_optimize_op(code, hop + OP_SAFE_CLOSURE_SS_O);
		  else
		    {
		      fx_annotate_arg(sc, body, sc->curlet);
		      fx_tree(sc, body, car(closure_pars(func)), cadr(closure_pars(func)), NULL, false);
		      set_safe_optimize_op(code, hop + OP_SAFE_CLOSURE_SS_A);
		      set_closure_one_form_fx_arg(func);
		    }}
	  else
	    if (s1)
	      {
		set_opt2_con(code, caddr(code));
		if (one_form)
		  set_safe_optimize_op(code, hop + ((safe_case) ? OP_SAFE_CLOSURE_SC_O : OP_CLOSURE_SC_O));
		else set_optimize_op(code, hop + ((safe_case) ? OP_SAFE_CLOSURE_SC : OP_CLOSURE_SC));
	      }
	    else
	      {
		set_opt3_arglen(cdr(code), 2);
		fx_annotate_args(sc, cdr(code), sc->curlet);
		if (safe_case)
		  set_safe_optimize_op(code, hop + ((one_form) ? OP_SAFE_CLOSURE_AA_O : OP_SAFE_CLOSURE_AA));
		else set_safe_optimize_op(code, hop + ((one_form) ? OP_CLOSURE_AA_O : OP_CLOSURE_AA));
	      }
	  set_opt1_lambda_add(code, func);
	  return(true);
	}
      break;

    case T_CLOSURE_STAR:
      if ((closure_star_arity_to_int(sc, func) != 0) &&
	  (closure_star_arity_to_int(sc, func) != 1))
	{
	  fx_annotate_args(sc, cdr(code), sc->curlet);
	  if (!has_methods(func))
	    {
	      fixup_closure_star_aa(sc, func, code, (is_immutable_and_stable(sc, car(code))) ? 1 : 0);
	      set_opt1_lambda_add(code, func);
	    }
	  else set_optimize_op(code, OP_S_AA);
	  return(true);
	}
      break;

    case T_INT_VECTOR: case T_FLOAT_VECTOR: case T_VECTOR: case T_BYTE_VECTOR: case T_PAIR: case T_COMPLEX_VECTOR:
      set_opt3_arglen(cdr(code), 2);
      fx_annotate_args(sc, cdr(code), sc->curlet);
      if ((!is_pair(func)) && (vector_rank(func) != 2))
	return(fixup_unknown_op(sc, code, func, OP_S_AA));
      return(fixup_unknown_op(sc, code, func, (is_pair(func)) ? OP_IMPLICIT_PAIR_REF_AA : OP_IMPLICIT_VECTOR_REF_AA));

    case T_HASH_TABLE:
      fx_annotate_args(sc, cdr(code), sc->curlet);
      return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_HASH_TABLE_REF_AA));

    case T_BACRO: case T_MACRO:
      return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_D, func)));
    case T_BACRO_STAR: case T_MACRO_STAR:
      return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_STAR_D, func)));

    default: break;
    }
  if ((is_symbol(car(code))) &&
      (!is_slot(s7_t_slot(sc, car(code)))))
    unbound_variable_error_nr(sc, car(code));
  fx_annotate_args(sc, cdr(code), sc->curlet);
  return(fixup_unknown_op(sc, code, func, OP_S_AA));
}

static bool op_unknown_ns(s7_scheme *sc) /* we assume in eval that this always returns true */
{
  const s7_pointer code = sc->code, func = sc->last_function;
  const int32_t num_args = opt3_arglen(cdr(code));

  if (!func) unbound_variable_error_nr(sc, car(sc->code));
  if (SHOW_EVAL_OPS) fprintf(stderr, "  %s %s\n", __func__, display_truncated(func));

  for (s7_pointer arg = cdr(code); is_pair(arg); arg = cdr(arg))
    if (!is_bound_symbol(sc, car(arg)))
      unbound_variable_error_nr(sc, car(arg));

  switch (type(func))
    {
    case T_C_FUNCTION:
      if (!c_function_is_aritable(func, num_args)) break;
    case T_C_RST_NO_REQ_FUNCTION:
      if (is_safe_procedure(func))
	{
	  if (num_args == 3)
	    {
	      set_safe_optimize_op(code, OP_SAFE_C_SSS);
	      set_opt1_sym(cdr(code), caddr(code));
	      set_opt2_sym(cdr(code), cadddr(code));
	    }
	  else set_safe_optimize_op(code, OP_SAFE_C_NS);
	}
      else
	{
	  set_optimize_op(code, (is_semisafe(func)) ? OP_CL_NA : OP_C_NA);
	  fx_annotate_args(sc, cdr(code), sc->curlet);
	}
      set_class_and_fn_proc(code, func);
      return(true);

    case T_CLOSURE:
      if ((!has_methods(func)) &&
	  (closure_arity_to_int(sc, func) == num_args))
	{
	  const int32_t hop = (is_immutable_and_stable(sc, car(code))) ? 1 : 0;
	  const bool one_form = is_null(cdr(closure_body(func)));
	  const bool safe_case = is_safe_closure(func);
	  fx_annotate_args(sc, cdr(code), sc->curlet);
	  if (num_args == 3)
	    return(fixup_unknown_op(sc, code, func, hop + ((safe_case) ? OP_SAFE_CLOSURE_3S : ((one_form) ? OP_CLOSURE_3S_O : OP_CLOSURE_3S))));
	  if (num_args == 4)
	    return(fixup_unknown_op(sc, code, func, hop + ((safe_case) ? OP_SAFE_CLOSURE_NS : ((one_form) ? OP_CLOSURE_4S_O : OP_CLOSURE_4S))));
	  return(fixup_unknown_op(sc, code, func, hop + ((safe_case) ? OP_SAFE_CLOSURE_NS : ((num_args == 5) ? OP_CLOSURE_5S : OP_CLOSURE_NS))));
	}
      break;

    case T_CLOSURE_STAR:
      if ((!has_methods(func)) &&
	  ((closure_star_arity_to_int(sc, func) < 0) || ((closure_star_arity_to_int(sc, func) * 2) >= num_args)))
	{
	  const int32_t hop = (is_immutable_and_stable(sc, car(code))) ? 1 : 0;
	  fx_annotate_args(sc, cdr(code), sc->curlet);
	  if ((is_safe_closure(func)) && (num_args == 3) && (closure_star_arity_to_int(sc, func) == 3))
	    return(fixup_unknown_op(sc, code, func, OP_SAFE_CLOSURE_STAR_3A));
	  return(fixup_unknown_op(sc, code, func, hop + ((is_safe_closure(func)) ? OP_SAFE_CLOSURE_STAR_NA : OP_CLOSURE_STAR_NA)));
	}
      break;

    case T_BACRO: case T_MACRO:
      return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_D, func)));
    case T_BACRO_STAR: case T_MACRO_STAR:
      return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_STAR_D, func)));

      /* PERHAPS: vector, but need op_implicit_vector_ns? */
    default: break;
    }
  return(unknown_unknown(sc, sc->code, OP_CLEAR_OPTS));
}

static bool op_unknown_aa(s7_scheme *sc) /* we assume in eval that this always returns true */
{
  const s7_pointer code = sc->code, func = sc->last_function, head = car(sc->code);

  if (!func) unbound_variable_error_nr(sc, head);
  if (SHOW_EVAL_OPS) fprintf(stderr, "  %s %s\n", __func__, display_truncated(func));

  switch (type(func))
    {
    case T_C_FUNCTION:
      if (!c_function_is_aritable(func, 2)) break;
    case T_C_RST_NO_REQ_FUNCTION:
      if (is_safe_procedure(func)) /* why is this different from unknown_a and unknown_na? */
	{
	  if (!safe_c_aa_to_ag_ga(sc, code, 0))
	    {
	      set_safe_optimize_op(code, OP_SAFE_C_AA);
	      set_opt3_pair(code, cddr(code));
	    }}
      else set_optimize_op(code, (is_semisafe(func)) ? OP_CL_NA : OP_C_NA);
      set_class_and_fn_proc(code, func);
      return(true);

    case T_CLOSURE:
      if ((!has_methods(func)) &&
	  (closure_arity_to_int(sc, func) == 2))
	{
	  const s7_pointer body = closure_body(func);
	  const bool safe_case = is_safe_closure(func);
	  const int32_t hop = (is_immutable_and_stable(sc, head)) ? 1 : 0;
	  const bool one_form = is_null(cdr(body));
	  if (!one_form)
	    set_safe_optimize_op(code, hop + ((safe_case) ? OP_SAFE_CLOSURE_AA : OP_CLOSURE_AA));
	  else
	    if (!safe_case)
	      set_optimize_op(code, hop + OP_CLOSURE_AA_O);
	    else
	      if (!is_fxable(sc, car(body)))
		set_safe_optimize_op(code, hop + OP_SAFE_CLOSURE_AA_O);
	      else
		{
		  fx_annotate_arg(sc, body, sc->curlet);
		  set_safe_optimize_op(code, hop + OP_SAFE_CLOSURE_AA_A);
		  set_closure_one_form_fx_arg(func);
		}
	  if ((is_fx_treeable(cdr(code))) && (curlet_has_slots(sc))) fx_curlet_tree(sc, cdr(code));
	  set_opt1_lambda_add(code, func);
	  return(true);
	}
      break;

    case T_CLOSURE_STAR:
      if (!has_methods(func))
	{
	  fixup_closure_star_aa(sc, func, code, (is_immutable_and_stable(sc, head)) ? 1 : 0);
	  set_opt1_lambda_add(code, func);
	}
      else set_optimize_op(code, OP_S_AA);
      return(true);

    case T_INT_VECTOR: case T_FLOAT_VECTOR: case T_VECTOR: case T_BYTE_VECTOR: case T_COMPLEX_VECTOR:
      if (vector_rank(func) != 2)
	return(fixup_unknown_op(sc, code, func, OP_S_AA));
      return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_VECTOR_REF_AA));

    case T_PAIR:       return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_PAIR_REF_AA));
    case T_HASH_TABLE: return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_HASH_TABLE_REF_AA));
    case T_BACRO: case T_MACRO:           return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_D, func)));
    case T_BACRO_STAR: case T_MACRO_STAR: return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_STAR_D, func)));

    default: break;
    }
  if ((is_symbol(head)) &&
      (!is_bound_symbol(sc, head)))
    unbound_variable_error_nr(sc, head);
  return(fixup_unknown_op(sc, code, func, OP_S_AA));
}

static bool is_normal_happy_symbol(s7_scheme *sc, s7_pointer sym)
{
  if (!is_normal_symbol(sym))
    return(false);
  if (!is_bound_symbol(sc, sym)) unbound_variable_error_nr(sc, sym);
  return(true);
}

static bool op_unknown_na(s7_scheme *sc) /* we assume in eval that this always returns true */
{
  const s7_pointer code = sc->code, func = sc->last_function;
  const int32_t num_args = (is_pair(cdr(code))) ? opt3_arglen(cdr(code)) : 0;

  if (!func) unbound_variable_error_nr(sc, car(sc->code));
  if (SHOW_EVAL_OPS) fprintf(stderr, "  %s[%d]: %s %s\n", __func__, __LINE__, display_truncated(func), display_truncated(sc->code));
  if (num_args == 0) return(fixup_unknown_op(sc, code, func, OP_S));  /* via op_closure*-fx where original had 0 args, safe case -> op_safe_closure*_0 */

  switch (type(func))
    {
    case T_C_FUNCTION:
      if (!c_function_is_aritable(func, num_args)) break;
    case T_C_RST_NO_REQ_FUNCTION:
      if (is_safe_procedure(func))
	{
	  if (num_args == 3)
	    {
	      int32_t pairs = 0, symbols = 0, quotes = 0; /* specialize aaa->ssc etc, this makes less difference than I expected */
	      for (s7_pointer p = cdr(code); is_pair(p); p = cdr(p))
		{
		  const s7_pointer arg = car(p);
		  if (is_normal_happy_symbol(sc, arg))
		    symbols++;
		  else
		    if (is_pair(arg))
		      {
			pairs++;
			if (is_proper_quote(sc, arg))
			  quotes++;
		      }}
	      if (optimize_safe_c_func_three_args(sc, code, func, 0 /* hop */, pairs, symbols, quotes, sc->curlet) == opt_ok)
		return(true);
	      set_opt3_pair(cdr(code), cdddr(code));
	      set_opt3_pair(code, cddr(code));
	      set_safe_optimize_op(code, OP_SAFE_C_AAA);
	    }
	  else set_safe_optimize_op(code, (num_args == 4) ? OP_SAFE_C_4A : OP_SAFE_C_NA);
	}
      else set_safe_optimize_op(code, (is_semisafe(func)) ? OP_CL_NA : OP_C_NA);
      fx_annotate_args(sc, cdr(code), sc->curlet);
      set_class_and_fn_proc(code, func);
      return(true);

    case T_CLOSURE:
      if ((!has_methods(func)) &&
	  (closure_arity_to_int(sc, func) == num_args))
	{
	  const int32_t hop = (is_immutable_and_stable(sc, car(code))) ? 1 : 0;
	  fx_annotate_args(sc, cdr(code), sc->curlet);
	  if ((is_fx_treeable(cdr(code))) && (curlet_has_slots(sc))) fx_curlet_tree(sc, cdr(code));
	  if (is_safe_closure(func))
	    {
	      if (num_args != 3)
		set_safe_optimize_op(code, hop + OP_SAFE_CLOSURE_NA);
	      else
		if (is_normal_happy_symbol(sc, cadr(code)))
		  set_safe_optimize_op(code, hop + ((is_normal_happy_symbol(sc, caddr(code))) ? OP_SAFE_CLOSURE_SSA : OP_SAFE_CLOSURE_SAA));
		else set_safe_optimize_op(code, hop + (((!is_pair(caddr(code))) && (!is_pair(cadddr(code)))) ? OP_SAFE_CLOSURE_AGG : OP_SAFE_CLOSURE_3A));
	    }
	  else
	    if (num_args != 3)
	      set_safe_optimize_op(code, hop + ((num_args == 4) ? OP_CLOSURE_4A : OP_CLOSURE_NA));
	    else
	      if ((is_normal_happy_symbol(sc, caddr(code))) && (is_normal_happy_symbol(sc, cadddr(code))))
		set_safe_optimize_op(code, hop + OP_CLOSURE_ASS);
	      else
		if (is_normal_happy_symbol(sc, cadr(code)))
		  set_safe_optimize_op(code, hop + ((is_normal_happy_symbol(sc, cadddr(code))) ? OP_CLOSURE_SAS : OP_CLOSURE_SAA));
		else
		  if (is_normal_happy_symbol(sc, caddr(code)))
		    set_safe_optimize_op(code, hop + OP_CLOSURE_ASA);
		  else set_safe_optimize_op(code, hop + ((is_normal_happy_symbol(sc, cadddr(code))) ? OP_CLOSURE_AAS : OP_CLOSURE_3A));
	  set_opt1_lambda_add(code, func);
	  return(true);
	}
      if (is_symbol(closure_pars(func)))
	{
	  optimize_closure_sym(sc, code, func, 0, num_args, sc->curlet);
	  if (optimize_op(code) == OP_ANY_CLOSURE_SYM) return(true);
	}
      break;

    case T_CLOSURE_STAR:
      if ((!has_methods(func)) &&
	  ((closure_star_arity_to_int(sc, func) < 0) || ((closure_star_arity_to_int(sc, func) * 2) >= num_args)))
	{
	  const int32_t hop = (is_immutable_and_stable(sc, car(code))) ? 1 : 0;
	  if (num_args > 0)
	    {
	      set_opt3_arglen(cdr(code), num_args);
	      fx_annotate_args(sc, cdr(code), sc->curlet);
	      if ((is_fx_treeable(cdr(code))) && (curlet_has_slots(sc))) fx_curlet_tree(sc, cdr(code));
	    }
	  if (is_safe_closure(func))
	    switch (num_args)
	      {
	      case 0: return(fixup_unknown_op(sc, code, func, hop + OP_SAFE_CLOSURE_STAR_NA_0));
	      case 1: return(fixup_unknown_op(sc, code, func, hop + OP_SAFE_CLOSURE_STAR_NA_1));
	      case 2: return(fixup_unknown_op(sc, code, func, hop + OP_SAFE_CLOSURE_STAR_NA_2));
	      case 3: if (closure_star_arity_to_int(sc, func) == 3) return(fixup_unknown_op(sc, code, func, OP_SAFE_CLOSURE_STAR_3A));
	      default: return(fixup_unknown_op(sc, code, func, hop + OP_SAFE_CLOSURE_STAR_NA));
	      }
	  return(fixup_unknown_op(sc, code, func, hop + OP_CLOSURE_STAR_NA));
	}
      break;

    case T_BACRO: case T_MACRO:           return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_D, func)));
    case T_BACRO_STAR: case T_MACRO_STAR: return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_STAR_D, func)));
      /* implicit vector doesn't happen */

    default: break;
    }
  /* closure happens if wrong-number-of-args passed -- probably no need for op_s_na */
  /* PERHAPS: vector */
  return(unknown_unknown(sc, sc->code, OP_CLEAR_OPTS));
}

static bool op_unknown_np(s7_scheme *sc) /* we assume in eval that this always returns true */
{
  const s7_pointer code = sc->code, func = sc->last_function, head = car(sc->code);
  const int32_t num_args = (is_pair(cdr(code))) ? opt3_arglen(cdr(code)) : 0;

  if (!func) unbound_variable_error_nr(sc, head);
  if (SHOW_EVAL_OPS) fprintf(stderr, "  %s[%d]: %s %s %s\n",
			     __func__, __LINE__, display_truncated(func), type_name(sc, func, no_article), display_truncated(sc->code));
  switch (type(func))
    {
    case T_C_FUNCTION:
      if (!c_function_is_aritable(func, num_args)) break;
    case T_C_RST_NO_REQ_FUNCTION:
      if (num_args == 1)
	set_any_c_np(sc, func, code, sc->curlet, num_args, (is_safe_procedure(func)) ? OP_SAFE_C_P : OP_C_P);
      else
	if ((num_args == 2) && (is_safe_procedure(func)))
	  {
	    set_any_c_np(sc, func, code, sc->curlet, 2, OP_SAFE_C_PP);
	    opt_sp_1(sc, c_function_call(func), code);
	  }
	else
	  if ((num_args == 3) &&
	      ((is_safe_procedure(func)) ||
	       ((is_semisafe(func)) &&
		(((head != sc->assoc_symbol) && (head != sc->member_symbol)) ||
		 (unsafe_is_safe(sc, cadddr(code), sc->curlet))))))
	    set_any_c_np(sc, func, code, sc->curlet, 3, OP_SAFE_C_3P);
	  else set_any_c_np(sc, func, code, sc->curlet, num_args, OP_ANY_C_NP);
      return(true);

    case T_CLOSURE:
      if ((!has_methods(func)) &&
	  (closure_arity_to_int(sc, func) == num_args)) /* if values clo as arg, we need to know how many values etc */
	{
	  const int32_t hop = (is_immutable_and_stable(sc, head)) ? 1 : 0;
	  const bool safe_case = is_safe_closure(func);
	  switch (num_args)
	    {
	    case 1:
	      if (safe_case)
		{
		  const s7_pointer body = closure_body(func);
		  if ((is_null(cdr(body))) && (is_fxable(sc, car(body))))
		    {
		      set_optimize_op(code, hop + OP_SAFE_CLOSURE_P_A);
		      fx_annotate_arg(sc, body, sc->curlet);
		    }
		  else set_optimize_op(code, hop + OP_SAFE_CLOSURE_P);
		}
	      else set_optimize_op(code, hop + OP_CLOSURE_P);
	      set_opt1_lambda_add(code, func); /* added 8-Jun-22 */
	      set_opt3_arglen(cdr(code), 1);
	      set_unsafely_optimized(code);
	      break;

	    case 2:
	      if (is_fxable(sc, cadr(code)))
		{
		  fx_annotate_arg(sc, cdr(code), sc->curlet);
		  set_optimize_op(code, hop + ((safe_case) ? OP_SAFE_CLOSURE_AP : OP_CLOSURE_AP));
		}
	      else
		if (is_fxable(sc, caddr(code)))
		  {
		    fx_annotate_arg(sc, cddr(code), sc->curlet);
		    set_optimize_op(code, hop + ((safe_case) ? OP_SAFE_CLOSURE_PA : OP_CLOSURE_PA));
		  }
		else set_optimize_op(code, hop + ((safe_case) ? OP_SAFE_CLOSURE_PP : OP_CLOSURE_PP));
	      set_opt1_lambda_add(code, func);  /* added 8-Jun-22 */
	      set_opt3_arglen(cdr(code), 2);    /* for later op_unknown_np */
	      set_unsafely_optimized(code);
	      break;

	    case 3:  set_any_closure_np(sc, func, code, sc->curlet, 3, hop + OP_ANY_CLOSURE_3P);        break;
	    case 4:  set_any_closure_np(sc, func, code, sc->curlet, 4, hop + OP_ANY_CLOSURE_4P);        break;
	    default: set_any_closure_np(sc, func, code, sc->curlet, num_args, hop + OP_ANY_CLOSURE_NP); break;
	    }
	  return(true);
	}
      break;

      /* PERHAPS: T_CLOSURE_STAR? */
    case T_BACRO: case T_MACRO:           return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_D, func)));
    case T_BACRO_STAR: case T_MACRO_STAR: return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_STAR_D, func)));
    }
  return(unknown_unknown(sc, sc->code, OP_CLEAR_OPTS));
}

static bool unknown_any(s7_scheme *sc, s7_pointer func, s7_pointer code)
{
  sc->last_function = func;
  if (is_null(cdr(code))) return(op_unknown(sc));
  if ((is_null(cddr(code))) && (is_normal_symbol(cadr(code)))) return(op_unknown_s(sc));
  set_opt3_arglen(cdr(code), proper_list_length(cdr(code)));
  return(op_unknown_np(sc));
}


/* ---------------- eval type checkers ---------------- */

#if WITH_GCC
#define h_c_function_is_ok(Sc, P) ({s7_pointer _P_; _P_ = P; ((op_has_hop(_P_)) || (c_function_is_ok(Sc, _P_)));})
#else
#define h_c_function_is_ok(Sc, P) ((op_has_hop(P)) || (c_function_is_ok(Sc, P)))
#endif

#define c_function_is_ok_cadr(Sc, P) ((c_function_is_ok(Sc, P)) && (h_c_function_is_ok(Sc, cadr(P))))
#define c_function_is_ok_caddr(Sc, P) ((c_function_is_ok(Sc, P)) && (h_c_function_is_ok(Sc, caddr(P))))

static bool c_function_is_ok_cadr_caddr(s7_scheme *sc, s7_pointer p)
{
  return((c_function_is_ok(sc, p)) && (h_c_function_is_ok(sc, cadr(p))) && (h_c_function_is_ok(sc, caddr(p))));
}

static bool c_function_is_ok_cadr_cadadr(s7_scheme *sc, s7_pointer p)
{
  return((c_function_is_ok(sc, p)) && (h_c_function_is_ok(sc, cadr(p))) && (h_c_function_is_ok(sc, opt3_pair(p))));  /* cadadr(P) */
}

static bool c_function_is_ok_cadr_caddadr(s7_scheme *sc, s7_pointer p)
{
  return((c_function_is_ok(sc, p)) && (h_c_function_is_ok(sc, cadr(p))) && (h_c_function_is_ok(sc, opt3_pair(p)))); /* caddadr(p) */
}

/* closure_is_ok_1 checks the type and the body length indications
 * closure_is_fine_1 just checks the type (safe or unsafe closure)
 * closure_is_ok calls _ok_1, closure_is_fine calls _fine_1
 * closure_np_is_ok accepts safe/unsafe etc
 */

static /* inline */ bool closure_is_ok_1(s7_scheme *sc, s7_pointer code, uint16_t type, int32_t args)
{
  const s7_pointer clo = lookup_unexamined(sc, car(code));
  if ((clo == opt1_lambda_unchecked(code)) ||
      ((clo) && /* this fixup check does save time (e.g. cb) */
       (low_type_bits(clo) == type) &&
       ((closure_arity(clo) == args) || (closure_arity_to_int(sc, clo) == args)) && /* 3 type bits to replace this but not hit enough to warrant them */
       (set_opt1_lambda(code, clo))))
    return(true);
  sc->last_function = clo;
  return(false);
}

static /* inline */ bool closure_is_fine_1(s7_scheme *sc, s7_pointer code, uint16_t type, int32_t args)
{
  const s7_pointer clo = lookup_unexamined(sc, car(code));
  if ((clo == opt1_lambda_unchecked(code)) ||
      ((clo) &&
       ((low_type_bits(clo) & (TYPE_MASK | T_SAFE_CLOSURE)) == type) &&
       ((closure_arity(clo) == args) || (closure_arity_to_int(sc, clo) == args)) &&
       (set_opt1_lambda(code, clo))))
    return(true);
  sc->last_function = clo;
  return(false);
}

static bool closure_np_is_ok_1(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer clo = lookup_unexamined(sc, car(code));
  if ((clo == opt1_lambda_unchecked(code)) ||
      ((clo) &&
       (is_closure(clo)) &&
       (set_opt1_lambda(code, clo))))
    return(true);
  sc->last_function = clo;
  return(false);
}

/* 20-Jun-24 calls=closure_is_*, misses=symbol_ctr != 1
   s7test: calls: 974814,   misses: 550785
   full:   calls: 11433106, misses: 6406461
   tlet:   calls: 3600032,  misses: 1900012
   tlamb:  calls: 33000005, misses: 11999999
   tset:   calls: 1329500,  misses: 998
   lt:     calls: 1374000,  misses: 232936
   tmat:   calls: 222206,   misses: 0 (tobj, tsort, tform, tread, tfft, thash, etc)
   so symbol_ctr==1 is valuable
 */

#define closure_is_ok(Sc, Code, Type, Args)        ((symbol_ctr(car(Code)) == 1) || (closure_is_ok_1(Sc, Code, Type, Args)))
#define closure_np_is_ok(Sc, Code)                 ((symbol_ctr(car(Code)) == 1) || (closure_np_is_ok_1(Sc, Code)))
#define closure_is_fine(Sc, Code, Type, Args)      ((symbol_ctr(car(Code)) == 1) || (closure_is_fine_1(Sc, Code, Type, Args)))
#define closure_star_is_fine(Sc, Code, Type, Args) ((symbol_ctr(car(Code)) == 1) || (closure_star_is_fine_1(Sc, Code, Type, Args)))

static /* inline */ bool closure_is_eq(s7_scheme *sc)
{
  sc->last_function = lookup_unexamined(sc, car(sc->code));
  return(sc->last_function == opt1_lambda_unchecked(sc->code));
}

static bool star_arity_is_ok(s7_scheme *sc, s7_pointer val, int32_t args)
{
  int32_t arity = closure_star_arity_to_int(sc, val);
  return((arity < 0) || ((arity * 2) >= args));
}

static bool closure_star_is_fine_1(s7_scheme *sc, s7_pointer code, uint16_t type, int32_t args)
{
  const s7_pointer val = lookup_unexamined(sc, car(code));
  if ((val == opt1_lambda_unchecked(code)) ||
      ((val) &&
       ((low_type_bits(val) & (T_SAFE_CLOSURE | TYPE_MASK)) == type) &&
       (star_arity_is_ok(sc, val, args)) &&
       (set_opt1_lambda(code, val))))
    return(true);
  sc->last_function = val;
  return(false);
}

/* closure_is_fine: */
#define FINE_UNSAFE_CLOSURE      (T_CLOSURE)
#define FINE_SAFE_CLOSURE        (T_CLOSURE      | T_SAFE_CLOSURE)

/* closure_star_is_fine: */
#define FINE_UNSAFE_CLOSURE_STAR (T_CLOSURE_STAR)
#define FINE_SAFE_CLOSURE_STAR   (T_CLOSURE_STAR | T_SAFE_CLOSURE)

/* closure_is_ok: */
#define OK_UNSAFE_CLOSURE_P      (T_CLOSURE                       | T_ONE_FORM)
#define OK_SAFE_CLOSURE_P        (T_CLOSURE      | T_SAFE_CLOSURE | T_ONE_FORM)
#define OK_UNSAFE_CLOSURE_M      (T_CLOSURE                       | T_MULTIFORM)
#define OK_SAFE_CLOSURE_M        (T_CLOSURE      | T_SAFE_CLOSURE | T_MULTIFORM)
#define OK_SAFE_CLOSURE_A        (T_CLOSURE      | T_SAFE_CLOSURE | T_ONE_FORM_FX_ARG)
/* since T_HAS_METHODS is on if there might be methods, this can protect us from that case */

static no_return void eval_apply_error_nr(s7_scheme *sc)
{
  error_nr(sc, sc->syntax_error_symbol, /* apply_error_nr expanded */
	   set_elist_4(sc, wrap_string(sc, "attempt to apply ~A ~$ in ~$?", 29),
		       ((is_symbol_and_keyword(sc->code)) ? wrap_string(sc, "a keyword", 9) : type_name_string(sc, sc->code)),
		       sc->code,
		       cons(sc, sc->code, sc->args)));
}

/* ---------------- eval ---------------- */
s7_pointer eval(s7_scheme *sc, opcode_t first_op)
{
  if (SHOW_EVAL_OPS)
    safe_print(fprintf(stderr, "  eval[%d]: %s%s%s %s %s\n",
		       __LINE__, bold_text, op_names[first_op], unbold_text, display_truncated(sc->code), display_truncated(sc->args)));
  sc->cur_op = first_op;
  goto TOP_NO_POP;

  while (true) /* "continue" in this procedure refers to this loop */
    {
      pop_stack(sc);
      goto TOP_NO_POP;

    BEGIN:
      set_current_code(sc, car(sc->code));
      if (is_pair(cdr(sc->code)))
	{
	  set_current_code(sc, sc->code);
	  push_stack_no_args(sc, sc->begin_op, cdr(sc->code));
	}
      sc->code = car(sc->code);

    EVAL:
      sc->cur_op = optimize_op(sc->code); /* sc->code can be anything, optimize_op examines a type field (opt_bits) */

    TOP_NO_POP:
      if (SHOW_EVAL_OPS) safe_print(fprintf(stderr, "  %s%s%s (%d), code: %s\n",
					    bold_text, op_names[sc->cur_op], unbold_text, (int)(sc->cur_op), display_truncated(sc->code)));

      /* it is only slightly faster to use labels as values (computed gotos) here. In my timing tests (June-2018), the best case speedup was in titer.scm
       *    callgrind numbers 4808 to 4669; another good case was tread.scm: 2410 to 2386.  Most timings were a draw.  computed-gotos-s7.c has the code,
       *    macroized so it will work if such gotos aren't available.  I think I'll stick with a switch statement.
       * Another idea is to put the function in the tree, not an index to it (the optimize_op business above),
       *    then the switch below is not needed, and we free up 16 type bits.  C does not guarantee tail calls (I think)
       *    so we'd have each function return the next, and eval would be [while (true) f = f(sc)] but would the function
       *    call overhead be less expensive than the switch? (We get most functions inlined in the current code).
       * with some fake fx_calls for the P cases, many of these could be [sc->value = fx_function[sc->cur_op](sc, sc->code); continue;]
       *    so the switch statement is unnecessary -- maybe a table eval_functions[cur_op] eventually
       */
      switch (sc->cur_op)
	{
	  /* safe c_functions */
	case OP_SAFE_C_NC: if (!c_function_is_ok(sc, sc->code)) break;   /* break refers to the switch statement */
	case HOP_SAFE_C_NC: sc->value = fn_call(sc, sc->code); continue; /* continue refers to the outer while loop -- unfortunate C ambiguity */

	case OP_SAFE_C_S: if (!c_function_is_ok(sc, sc->code)) {if (op_unknown_s(sc)) goto EVAL; continue;} /* checking symbol_ctr(car(sc->code)) == 1 just slows us down */
	case HOP_SAFE_C_S: inline_op_safe_c_s(sc); continue;

	case OP_SAFE_C_SS: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_SS: inline_op_safe_c_ss(sc); continue;

	case OP_SAFE_C_NS: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_NS: sc->value = fx_c_ns(sc, sc->code); continue;

	case OP_SAFE_C_SC: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_SC: op_safe_c_sc(sc); continue;

	case OP_SAFE_C_CS: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_CS: sc->value = fx_c_cs(sc, sc->code); continue;

	case OP_SAFE_C_CQ: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_CQ: sc->value = fx_c_cq(sc, sc->code); continue;

	case OP_SAFE_C_FF: if (!c_function_is_ok(sc, sc->code))  {op_unknown_np(sc); goto EVAL;}
	case HOP_SAFE_C_FF: sc->value = fx_c_ff(sc, sc->code); continue;

	case OP_SAFE_C_P: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_P: op_safe_c_p(sc); goto EVAL;
	case OP_SAFE_C_P_1: op_safe_c_p_1(sc); continue;

	case OP_ANY_C_NP:    if (!c_function_is_ok(sc, sc->code))  {op_unknown_np(sc); goto EVAL;}
	case HOP_ANY_C_NP:   if (op_any_c_np(sc)) goto EVAL; continue;
	case OP_ANY_C_NP_1:  if (inline_op_any_c_np_1(sc)) goto EVAL; continue;
	case OP_ANY_C_NP_2:  op_any_c_np_2(sc); continue;
	case OP_ANY_C_NP_MV: if (op_any_c_np_mv(sc)) goto EVAL; goto APPLY;

	case OP_SAFE_C_SSP:    if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_SSP:   op_safe_c_ssp(sc); goto EVAL;
	case OP_SAFE_C_SSP_1:  op_safe_c_ssp_1(sc); continue;

	case OP_SAFE_C_A: if (!c_function_is_ok(sc, sc->code)) {if (op_unknown_a(sc)) goto EVAL; continue;}
	case HOP_SAFE_C_A: sc->value = fx_c_a(sc, sc->code); continue;

	case OP_SAFE_C_opAq: if (!c_function_is_ok_cadr(sc, sc->code)) break;
	case HOP_SAFE_C_opAq: sc->value = fx_c_opaq(sc, sc->code); continue;

	case OP_SAFE_C_opAAq: if (!c_function_is_ok_cadr(sc, sc->code)) break;
	case HOP_SAFE_C_opAAq: sc->value = fx_c_opaaq(sc, sc->code); continue;

	case OP_SAFE_C_opAAAq: if (!c_function_is_ok_cadr(sc, sc->code)) break;
	case HOP_SAFE_C_opAAAq: sc->value = fx_c_opaaaq(sc, sc->code); continue;

	case OP_SAFE_C_S_opAq: if (!c_function_is_ok_caddr(sc, sc->code)) break;
	case HOP_SAFE_C_S_opAq: sc->value = fx_c_s_opaq(sc, sc->code); continue;

	case OP_SAFE_C_opAq_S: if (!c_function_is_ok_cadr(sc, sc->code)) break;
	case HOP_SAFE_C_opAq_S: sc->value = fx_c_opaq_s(sc, sc->code); continue;

	case OP_SAFE_C_S_opAAq: if (!c_function_is_ok_caddr(sc, sc->code)) break;
	case HOP_SAFE_C_S_opAAq: sc->value = fx_c_s_opaaq(sc, sc->code); continue;

	case OP_SAFE_C_AA: if (!c_function_is_ok(sc, sc->code)) {op_unknown_aa(sc); goto EVAL;} /* op_unknown_aa always returns true */
	case HOP_SAFE_C_AA: sc->value = fx_c_aa(sc, sc->code); continue;

	case OP_SAFE_C_SA: if (!c_function_is_ok(sc, sc->code)) {op_unknown_aa(sc); goto EVAL;}
	case HOP_SAFE_C_SA: sc->value = fx_c_sa(sc, sc->code); continue;

	case OP_SAFE_C_AS: if (!c_function_is_ok(sc, sc->code)) {op_unknown_aa(sc); goto EVAL;}
	case HOP_SAFE_C_AS: sc->value = fx_c_as(sc, sc->code); continue;

	case OP_SAFE_C_CA: if (!c_function_is_ok(sc, sc->code)) {op_unknown_aa(sc); goto EVAL;}
	case HOP_SAFE_C_CA: sc->value = fx_c_ca(sc, sc->code); continue;

	case OP_SAFE_C_AC: if (!c_function_is_ok(sc, sc->code)) {op_unknown_aa(sc); goto EVAL;}
	case HOP_SAFE_C_AC: sc->value = fx_c_ac(sc, sc->code); continue;

	case OP_SAFE_C_AAA: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_AAA: sc->value = fx_c_aaa(sc, sc->code); continue;

	case OP_SAFE_C_SAA: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_SAA: sc->value = fx_c_saa(sc, sc->code); continue;

	case OP_SAFE_C_SSA: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_SSA: sc->value = fx_c_ssa(sc, sc->code); continue;
        case HOP_HASH_TABLE_INCREMENT: sc->value = fx_hash_table_increment(sc, sc->code); continue; /* a placeholder, almost never called */

	case OP_SAFE_C_SAS: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_SAS: sc->value = fx_c_sas(sc, sc->code); continue;

	case OP_SAFE_C_ASS: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_ASS: sc->value = fx_c_ass(sc, sc->code); continue;

	case OP_SAFE_C_AGG: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_AGG: sc->value = fx_c_agg(sc, sc->code); continue;

	case OP_SAFE_C_CAC: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_CAC: sc->value = fx_c_cac(sc, sc->code); continue;

	case OP_SAFE_C_CSA: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_CSA: sc->value = fx_c_csa(sc, sc->code); continue;

	case OP_SAFE_C_SCA: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_SCA: sc->value = fx_c_sca(sc, sc->code); continue;

	case OP_SAFE_C_4A: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_4A: sc->value = fx_c_4a(sc, sc->code); continue;

	case OP_SAFE_C_NA: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_NA: sc->value = fx_c_na(sc, sc->code); continue;

	case OP_SAFE_C_ALL_CA: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_ALL_CA: sc->value = fx_c_all_ca(sc, sc->code); continue;

	case OP_SAFE_C_SCS: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_SCS: sc->value = fx_c_scs(sc, sc->code); continue;

	case OP_SAFE_C_SSC: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_SSC: sc->value = fx_c_ssc(sc, sc->code); continue;

	case OP_SAFE_C_SCC: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_SCC: sc->value = fx_c_scc(sc, sc->code); continue;

	case OP_SAFE_C_CSC: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_CSC: sc->value = fx_c_csc(sc, sc->code); continue;

	case OP_SAFE_C_CCS: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_CCS: sc->value = fx_c_ccs(sc, sc->code); continue;

	case OP_SAFE_C_CSS: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_CSS: sc->value = fx_c_css(sc, sc->code); continue;

	case OP_SAFE_C_SSS: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_SSS: sc->value = fx_c_sss(sc, sc->code); continue;

	case OP_SAFE_C_opNCq: if (!c_function_is_ok_cadr(sc, sc->code)) break;
	case HOP_SAFE_C_opNCq: sc->value = fx_c_opncq(sc, sc->code); continue;

	case OP_SAFE_C_opSq: if (!c_function_is_ok_cadr(sc, sc->code)) break;
	case HOP_SAFE_C_opSq: sc->value = fx_c_opsq(sc, sc->code); continue;

	case OP_SAFE_C_op_opSqq: if (!c_function_is_ok_cadr_cadadr(sc, sc->code)) break;
	case HOP_SAFE_C_op_opSqq: sc->value = fx_c_op_opsqq(sc, sc->code); continue;     /* lg cb (splits to not) */

	case OP_SAFE_C_op_S_opSqq: if (!c_function_is_ok_cadr_caddadr(sc, sc->code)) break;
	case HOP_SAFE_C_op_S_opSqq: sc->value = fx_c_op_s_opsqq(sc, sc->code); continue; /* tlet sg (splits to not) */

	case OP_SAFE_C_op_opSq_Sq: if (!c_function_is_ok_cadr_cadadr(sc, sc->code)) break;
	case HOP_SAFE_C_op_opSq_Sq: sc->value = fx_c_op_opsq_sq(sc, sc->code); continue; /* lg cb (splits to not etc) */

	case OP_SAFE_C_PS:    if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_PS:   op_safe_c_ps(sc); goto EVAL;
	case OP_SAFE_C_PS_1:  op_safe_c_ps_1(sc); continue;

	case OP_SAFE_C_PC:    if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_PC:   op_safe_c_pc(sc); goto EVAL;
	case OP_SAFE_C_PC_1:  op_safe_c_pc_1(sc); continue;

	case OP_SAFE_C_SP:    if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_SP:   op_safe_c_sp(sc); goto EVAL;
	case OP_SAFE_C_SP_1:  op_safe_c_sp_1(sc); continue;

	case OP_SAFE_CONS_SP_1:     sc->value = cons(sc, sc->args, sc->value); continue;
	case OP_SAFE_ADD_SP_1:      op_safe_add_sp_1(sc); continue;
	case OP_SAFE_MULTIPLY_SP_1: op_safe_multiply_sp_1(sc); continue;

	case OP_SAFE_C_AP: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_AP: op_safe_c_ap(sc); goto EVAL;

	case OP_SAFE_C_PA: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_PA:  op_safe_c_pa(sc); goto EVAL;
	case OP_SAFE_C_PA_1: op_safe_c_pa_1(sc); continue;

 	case OP_SAFE_C_CP: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_CP: op_safe_c_cp(sc); goto EVAL;
	  /* mv case goes through opt_sp_1 to op_safe_c_sp_mv */

	case OP_SAFE_C_PP:      if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_PP:     op_safe_c_pp(sc);      goto EVAL;
	case OP_SAFE_C_PP_1:    op_safe_c_pp_1(sc);    goto EVAL;
	case OP_SAFE_C_PP_3_MV: op_safe_c_pp_3_mv(sc); goto EVAL;
	case OP_SAFE_C_PP_5:    op_safe_c_pp_5(sc);    continue;

	case OP_SAFE_C_3P:      if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_3P:     op_safe_c_3p(sc);      goto EVAL;
	case OP_SAFE_C_3P_1:    op_safe_c_3p_1(sc);    goto EVAL;
	case OP_SAFE_C_3P_2:    op_safe_c_3p_2(sc);    goto EVAL;
	case OP_SAFE_C_3P_3:    op_safe_c_3p_3(sc);    continue;
	case OP_SAFE_C_3P_1_MV: op_safe_c_3p_1_mv(sc); goto EVAL;
	case OP_SAFE_C_3P_2_MV: op_safe_c_3p_2_mv(sc); goto EVAL;
	case OP_SAFE_C_3P_3_MV: op_safe_c_3p_3_mv(sc); continue;

	case OP_SAFE_C_opSSq: if (!c_function_is_ok_cadr(sc, sc->code)) break;
	case HOP_SAFE_C_opSSq: sc->value = fx_c_opssq(sc, sc->code); continue;

	case OP_SAFE_C_opSCq: if (!c_function_is_ok_cadr(sc, sc->code)) break;
	case HOP_SAFE_C_opSCq: sc->value = fx_c_opscq(sc, sc->code); continue;

	case OP_SAFE_C_opCSq: if (!c_function_is_ok_cadr(sc, sc->code)) break;
	case HOP_SAFE_C_opCSq: sc->value = fx_c_opcsq(sc, sc->code); continue;

	case OP_SAFE_C_S_opSq: if (!c_function_is_ok_caddr(sc, sc->code)) break;
	case HOP_SAFE_C_S_opSq: sc->value = fx_c_s_opsq(sc, sc->code); continue;

	case OP_SAFE_C_C_opSq: if (!c_function_is_ok_caddr(sc, sc->code)) break;
	case HOP_SAFE_C_C_opSq: sc->value = fx_c_c_opsq(sc, sc->code); continue;

	case OP_SAFE_C_C_opSSq: if (!c_function_is_ok_caddr(sc, sc->code)) break;
	case HOP_SAFE_C_C_opSSq: sc->value = fx_c_c_opssq(sc, sc->code); continue;

	case OP_SAFE_C_opCSq_C: if (!c_function_is_ok_cadr(sc, sc->code)) break;
	case HOP_SAFE_C_opCSq_C: sc->value = fx_c_opcsq_c(sc, sc->code); continue;

	case OP_SAFE_C_opSSq_C: if (!c_function_is_ok_cadr(sc, sc->code)) break;
	case HOP_SAFE_C_opSSq_C: sc->value = fx_c_opssq_c(sc, sc->code); continue;

	case OP_SAFE_C_opSSq_S: if (!c_function_is_ok_cadr(sc, sc->code)) break;
	case HOP_SAFE_C_opSSq_S: sc->value = fx_c_opssq_s(sc, sc->code); continue;

	case OP_SAFE_C_op_opSSqq_S: if (!c_function_is_ok_cadr_cadadr(sc, sc->code)) break;
	case HOP_SAFE_C_op_opSSqq_S: sc->value = fx_c_op_opssqq_s(sc, sc->code); continue;

	case OP_SAFE_C_opSCq_C: if (!c_function_is_ok_cadr(sc, sc->code)) break;
	case HOP_SAFE_C_opSCq_C: sc->value = fx_c_opscq_c(sc, sc->code); continue;

	case OP_SAFE_C_opCSq_S: if (!c_function_is_ok_cadr(sc, sc->code)) break;
	case HOP_SAFE_C_opCSq_S: sc->value = fx_c_opcsq_s(sc, sc->code); continue;

	case OP_SAFE_C_S_opSCq: if (!c_function_is_ok_caddr(sc, sc->code)) break;
	case HOP_SAFE_C_S_opSCq: sc->value = fx_c_s_opscq(sc, sc->code); continue;

	case OP_SAFE_C_C_opSCq: if (!c_function_is_ok_caddr(sc, sc->code)) break;
	case HOP_SAFE_C_C_opSCq: sc->value = fx_c_c_opscq(sc, sc->code); continue;

	case OP_SAFE_C_S_opSSq: if (!c_function_is_ok_caddr(sc, sc->code)) break;
	case HOP_SAFE_C_S_opSSq: sc->value = fx_c_s_opssq(sc, sc->code); continue;

	case OP_SAFE_C_S_opCSq: if (!c_function_is_ok_caddr(sc, sc->code)) break;
	case HOP_SAFE_C_S_opCSq: sc->value = fx_c_s_opcsq(sc, sc->code); continue;

	case OP_SAFE_C_opSq_S: if (!c_function_is_ok_cadr(sc, sc->code)) break;
	case HOP_SAFE_C_opSq_S: sc->value = fx_c_opsq_s(sc, sc->code); continue;

	case OP_SAFE_C_opSq_CS: if (!c_function_is_ok_cadr(sc, sc->code)) break;
	case HOP_SAFE_C_opSq_CS: sc->value = fx_c_opsq_cs(sc, sc->code); continue;

	case OP_SAFE_C_opSq_C: if (!c_function_is_ok_cadr(sc, sc->code)) break;
	case HOP_SAFE_C_opSq_C: sc->value = fx_c_opsq_c(sc, sc->code); continue;

	case OP_SAFE_C_opSq_opSq: if (!c_function_is_ok_cadr_caddr(sc, sc->code)) break;
	case HOP_SAFE_C_opSq_opSq: sc->value = fx_c_opsq_opsq(sc, sc->code); continue;

	case OP_SAFE_C_opSSq_opSSq: if (!c_function_is_ok_cadr_caddr(sc, sc->code)) break;
	case HOP_SAFE_C_opSSq_opSSq: sc->value = fx_c_opssq_opssq(sc, sc->code); continue;

	case OP_SAFE_C_opSSq_opSq: if (!c_function_is_ok_cadr_caddr(sc, sc->code)) break;
	case HOP_SAFE_C_opSSq_opSq: sc->value = fx_c_opssq_opsq(sc, sc->code); continue;

	case OP_SAFE_C_opSq_opSSq: if (!c_function_is_ok_cadr_caddr(sc, sc->code)) break;
	case HOP_SAFE_C_opSq_opSSq: sc->value = fx_c_opsq_opssq(sc, sc->code); continue;


	  /* semisafe c_functions */
	case OP_CL_S: if (!cl_function_is_ok(sc, sc->code)) break;
	case HOP_CL_S: inline_op_safe_c_s(sc); continue;

	case OP_CL_SS: if (!cl_function_is_ok(sc, sc->code)) break;
	case HOP_CL_SS: inline_op_safe_c_ss(sc); continue; /* safe_c case has the code we want */

	case OP_CL_A: if (!cl_function_is_ok(sc, sc->code)) {set_optimize_op(sc->code, OP_S_A); goto EVAL;}
	case HOP_CL_A: op_cl_a(sc); continue;

	case OP_CL_AA: if (!cl_function_is_ok(sc, sc->code)) break;
	case HOP_CL_AA: op_cl_aa(sc); continue;

	case OP_CL_SAS: if (!cl_function_is_ok(sc, sc->code)) break;
	case HOP_CL_SAS: op_cl_sas(sc); continue;

	case OP_CL_NA: if (!cl_function_is_ok(sc, sc->code)) break;
	case HOP_CL_NA: op_cl_na(sc); continue;

	case OP_CL_FA:  if (!cl_function_is_ok(sc, sc->code)) break;
	case HOP_CL_FA: op_cl_fa(sc); continue;                        /* op_c_fs was not faster if fx_s below */
	case OP_MAP_FOR_EACH_FA:  op_map_for_each_fa(sc); continue;    /* here only if for-each or map + one seq */
	case OP_MAP_FOR_EACH_FAA: op_map_for_each_faa(sc); continue;   /* here only if for-each or map + two seqs */


	  /* unsafe c_functions */
	case OP_C: if (!c_function_is_ok(sc, sc->code)) {set_optimize_op(sc->code, OP_S); goto EVAL;}
	case HOP_C: sc->value = fn_proc(sc->code)(sc, sc->nil); continue;

	case OP_C_S: if (!c_function_is_ok(sc, sc->code)) {set_optimize_op(sc->code, OP_S_G); goto EVAL;}
	case HOP_C_S: op_c_s(sc); continue;

	case OP_READ_S: if (!c_function_is_ok(sc, sc->code)) {set_optimize_op(sc->code, OP_S_G); goto EVAL;}
	case HOP_READ_S: op_read_s(sc); continue;

	case OP_C_A: if (!c_function_is_ok(sc, sc->code)) {set_optimize_op(sc->code, OP_S_A); goto EVAL;}
	case HOP_C_A: op_c_a(sc); continue;

	case OP_C_P: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_C_P: op_c_p(sc); goto EVAL;
	case OP_C_P_1: sc->value = fn_proc(sc->code)(sc, list_1(sc, sc->value)); continue;

	case OP_C_SS: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_C_SS: op_c_ss(sc); continue;

	case OP_C_SC: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_C_SC: op_c_sc(sc); continue;

	case OP_C_AP: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_C_AP: op_c_ap(sc); goto EVAL;
	case OP_C_AP_1: sc->value = fn_proc(sc->code)(sc, sc->args = list_2(sc, sc->args, sc->value)); continue;

	case OP_C_AA: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_C_AA: op_c_aa(sc); continue;

	case OP_C_NC: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_C_NC: op_c_nc(sc); continue;
	case OP_C_NA: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_C_NA: op_c_na(sc); continue;

	case OP_APPLY_SS: inline_op_apply_ss(sc); goto APPLY;
	case OP_APPLY_SA:        op_apply_sa(sc); goto APPLY;
	case OP_APPLY_SL:        op_apply_sl(sc); goto APPLY;

	case OP_CALL_WITH_EXIT:   op_call_with_exit(sc);   goto BEGIN;
	case OP_CALL_CC:          op_call_cc(sc);          goto BEGIN;
	case OP_CALL_WITH_EXIT_O: op_call_with_exit_o(sc); goto EVAL;
	case OP_C_CATCH:          op_c_catch(sc);          goto BEGIN;
	case OP_C_CATCH_ALL:      op_c_catch_all(sc);      goto BEGIN;
	case OP_C_CATCH_ALL_O:    op_c_catch_all(sc);      goto EVAL;
	case OP_C_CATCH_ALL_A:    op_c_catch_all_a(sc);    continue;

	case OP_WITH_IO: if (op_with_io_op(sc)) goto EVAL; goto BEGIN;
	case OP_WITH_IO_1:
	  if (!is_string(sc->value)) {op_with_io_1_method(sc); continue;}
	  sc->code = op_with_io_1(sc);
	  goto BEGIN;

	case OP_WITH_IO_C: sc->value = cadr(sc->code); sc->code = op_with_io_1(sc); goto BEGIN;
	case OP_WITH_OUTPUT_TO_STRING:   op_with_output_to_string(sc);   goto BEGIN;
	case OP_CALL_WITH_OUTPUT_STRING: op_call_with_output_string(sc); goto BEGIN;


	case OP_F:    op_f(sc);    goto BEGIN;
	case OP_F_A:  op_f_a(sc);  goto BEGIN;
	case OP_F_AA: op_f_aa(sc); goto BEGIN;
	case OP_F_NP: op_f_np(sc); goto EVAL;
	case OP_F_NP_1: if (op_f_np_1(sc)) goto EVAL; goto BEGIN;

	case OP_S:    op_s(sc); goto APPLY;
	case OP_S_G:  if (op_s_g(sc)) continue;                                     goto APPLY;
	case OP_S_A:  if (op_x_a(sc, lookup_checked(sc, car(sc->code)))) continue;  goto APPLY;
	case OP_A_A:  if (op_x_a(sc, fx_call(sc, sc->code))) continue;              goto APPLY;
	case OP_S_AA: if (op_x_aa(sc, lookup_checked(sc, car(sc->code)))) continue; goto APPLY;
	case OP_A_AA: if (op_x_aa(sc, fx_call(sc, sc->code))) continue;             goto APPLY;
	case OP_A_SC: if (op_x_sc(sc, fx_call(sc, sc->code))) continue;             goto APPLY;
	case OP_P_S:  push_stack_no_args_direct(sc, OP_P_S_1); sc->code = car(sc->code); goto EVAL;
	case OP_P_S_1: op_p_s_1(sc); goto APPLY;

	case OP_SAFE_C_STAR: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_STAR: op_safe_c_star(sc); continue;

	case OP_SAFE_C_STAR_A: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_STAR_A: op_safe_c_star_a(sc); continue;

	case OP_SAFE_C_STAR_AA: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_STAR_AA: op_safe_c_star_aa(sc); continue;

	case OP_SAFE_C_STAR_NA: if (!c_function_is_ok(sc, sc->code)) break;
	case HOP_SAFE_C_STAR_NA: op_safe_c_star_na(sc); continue;


	case OP_THUNK: if (!closure_is_ok(sc, sc->code, FINE_UNSAFE_CLOSURE, 0)) {if (op_unknown(sc)) goto EVAL; continue;}
	case HOP_THUNK: op_thunk(sc); goto EVAL;

	case OP_THUNK_O: if (!closure_is_ok(sc, sc->code, OK_UNSAFE_CLOSURE_P, 0)) {if (op_unknown(sc)) goto EVAL; continue;}
	case HOP_THUNK_O: op_thunk_o(sc); goto EVAL;

	case OP_SAFE_THUNK: if (!closure_is_fine(sc, sc->code, FINE_SAFE_CLOSURE, 0)) {if (op_unknown(sc)) goto EVAL; continue;}
	case HOP_SAFE_THUNK: op_safe_thunk(sc); goto EVAL;

	case OP_THUNK_ANY: if (!closure_is_fine(sc, sc->code, FINE_UNSAFE_CLOSURE, 1)) break; /* symbol as arglist */
	case HOP_THUNK_ANY: op_thunk_any(sc); goto BEGIN;

	case OP_SAFE_THUNK_ANY: if (!closure_is_fine(sc, sc->code, FINE_SAFE_CLOSURE, 1)) break; /* symbol as arglist */
	case HOP_SAFE_THUNK_ANY: op_safe_thunk_any(sc); goto EVAL;

	case OP_SAFE_THUNK_A: if (!closure_is_ok(sc, sc->code, OK_SAFE_CLOSURE_A, 0)) {if (op_unknown(sc)) goto EVAL; continue;}
	case HOP_SAFE_THUNK_A: sc->value = op_safe_thunk_a(sc, sc->code); continue;

	case OP_CLOSURE_S: if (!closure_is_fine(sc, sc->code, FINE_UNSAFE_CLOSURE, 1)) {if (op_unknown_s(sc)) goto EVAL; continue;}
	case HOP_CLOSURE_S: op_closure_s(sc); goto EVAL;

	case OP_CLOSURE_S_O: if (!closure_is_ok(sc, sc->code, OK_UNSAFE_CLOSURE_P, 1)) {if (op_unknown_s(sc)) goto EVAL; continue;}
	case HOP_CLOSURE_S_O: op_closure_s_o(sc); goto EVAL;

	case OP_SAFE_CLOSURE_S: if (!closure_is_fine(sc, sc->code, FINE_SAFE_CLOSURE, 1)) {if (op_unknown_s(sc)) goto EVAL; continue;}
	case HOP_SAFE_CLOSURE_S: op_safe_closure_s(sc); goto EVAL;

	case OP_SAFE_CLOSURE_S_O: if (!closure_is_ok(sc, sc->code, OK_SAFE_CLOSURE_P, 1)) {if (op_unknown_s(sc)) goto EVAL; continue;}
	case HOP_SAFE_CLOSURE_S_O: op_safe_closure_s_o(sc); goto EVAL;

	case OP_SAFE_CLOSURE_S_A: if (!closure_is_ok(sc, sc->code, OK_SAFE_CLOSURE_A, 1)) {if (op_unknown_s(sc)) goto EVAL; continue;}
	case HOP_SAFE_CLOSURE_S_A: sc->value = op_safe_closure_s_a(sc, sc->code); continue;

	case OP_SAFE_CLOSURE_S_TO_S: if ((symbol_ctr(car(sc->code)) > 1) && (!closure_is_eq(sc))) {if (op_unknown_s(sc)) goto EVAL; continue;}
	case HOP_SAFE_CLOSURE_S_TO_S: sc->value = fx_safe_closure_s_to_s(sc, sc->code); continue;

	case OP_SAFE_CLOSURE_S_TO_SC: if ((symbol_ctr(car(sc->code)) > 1) && (!closure_is_eq(sc))) {if (op_unknown_s(sc)) goto EVAL; continue;}
	case HOP_SAFE_CLOSURE_S_TO_SC: sc->value = fx_proc(cdr(sc->code))(sc, sc->code); continue;

	case OP_SAFE_CLOSURE_A_TO_SC: if ((symbol_ctr(car(sc->code)) > 1) && (!closure_is_eq(sc))) {if (op_unknown_a(sc)) goto EVAL; continue;}
	case HOP_SAFE_CLOSURE_A_TO_SC: sc->value = fx_proc(sc->code)(sc, sc->code); continue;

	case OP_CLOSURE_P: if (!closure_is_fine(sc, sc->code, FINE_UNSAFE_CLOSURE, 1))  {op_unknown_np(sc); goto EVAL;}
	case HOP_CLOSURE_P: op_closure_p(sc); goto EVAL;
	case OP_CLOSURE_P_1: op_closure_p_1(sc); goto BEGIN;

	case OP_SAFE_CLOSURE_P:   if (!closure_is_fine(sc, sc->code, FINE_SAFE_CLOSURE, 1))  {op_unknown_np(sc); goto EVAL;}
	case HOP_SAFE_CLOSURE_P:  op_safe_closure_p(sc);   goto EVAL;
	case OP_SAFE_CLOSURE_P_1: op_safe_closure_p_1(sc); goto BEGIN;

	case OP_SAFE_CLOSURE_P_A:   if (!closure_is_fine(sc, sc->code, FINE_SAFE_CLOSURE, 1))  {op_unknown_np(sc); goto EVAL;}
	case HOP_SAFE_CLOSURE_P_A:  op_safe_closure_p_a(sc);   goto EVAL;
	case OP_SAFE_CLOSURE_P_A_1: op_safe_closure_p_a_1(sc); continue;

	case OP_CLOSURE_A: if (!closure_is_ok(sc, sc->code, OK_UNSAFE_CLOSURE_M, 1)) {if (op_unknown_a(sc)) goto EVAL; continue;}
	case HOP_CLOSURE_A: inline_op_closure_a(sc); push_stack_no_args(sc, sc->begin_op, T_Pair(cdr(sc->code))); sc->code = car(sc->code); goto EVAL;

	case OP_CLOSURE_A_O: if (!closure_is_ok(sc, sc->code, OK_UNSAFE_CLOSURE_P, 1)) {if (op_unknown_a(sc)) goto EVAL; continue;}
	case HOP_CLOSURE_A_O: inline_op_closure_a(sc); sc->code = car(sc->code); goto EVAL;

	case OP_SAFE_CLOSURE_A: if (!closure_is_ok(sc, sc->code, OK_SAFE_CLOSURE_M, 1)) {if (op_unknown_a(sc)) goto EVAL; continue;}
	case HOP_SAFE_CLOSURE_A: op_safe_closure_a(sc); goto EVAL;

	case OP_SAFE_CLOSURE_A_O: if (!closure_is_ok(sc, sc->code, OK_SAFE_CLOSURE_P, 1)) {if (op_unknown_a(sc)) goto EVAL; continue;}
	case HOP_SAFE_CLOSURE_A_O: op_safe_closure_a_o(sc); goto EVAL;

	case OP_SAFE_CLOSURE_A_A: if (!closure_is_ok(sc, sc->code, OK_SAFE_CLOSURE_A, 1)) {if (op_unknown_a(sc)) goto EVAL; continue;}
	case HOP_SAFE_CLOSURE_A_A: sc->value = op_safe_closure_a_a(sc, sc->code); continue;

	case OP_CLOSURE_AP: if (!closure_is_fine(sc, sc->code, FINE_UNSAFE_CLOSURE, 2)) {op_unknown_np(sc); goto EVAL;}
	case HOP_CLOSURE_AP: op_closure_ap(sc); goto EVAL;
	case OP_CLOSURE_AP_1: op_closure_ap_1(sc); goto BEGIN;

	case OP_CLOSURE_PA: if (!closure_is_fine(sc, sc->code, FINE_UNSAFE_CLOSURE, 2)) {op_unknown_np(sc); goto EVAL;}
	case HOP_CLOSURE_PA: op_closure_pa(sc); goto EVAL;
	case OP_CLOSURE_PA_1: op_closure_pa_1(sc); goto BEGIN;

	case OP_CLOSURE_PP: if (!closure_is_fine(sc, sc->code, FINE_UNSAFE_CLOSURE, 2))  {op_unknown_np(sc); goto EVAL;}
	case HOP_CLOSURE_PP: op_closure_pp(sc); goto EVAL;
	case OP_CLOSURE_PP_1: op_closure_pp_1(sc); goto EVAL;

	case OP_SAFE_CLOSURE_AP: if (!closure_is_fine(sc, sc->code, FINE_SAFE_CLOSURE, 2)) {op_unknown_np(sc); goto EVAL;}
	case HOP_SAFE_CLOSURE_AP: op_safe_closure_ap(sc); goto EVAL;
	case OP_SAFE_CLOSURE_AP_1: op_safe_closure_ap_1(sc); goto BEGIN;

	case OP_SAFE_CLOSURE_PA: if (!closure_is_fine(sc, sc->code, FINE_SAFE_CLOSURE, 2)) {op_unknown_np(sc); goto EVAL;}
	case HOP_SAFE_CLOSURE_PA: op_safe_closure_pa(sc); goto EVAL;
	case OP_SAFE_CLOSURE_PA_1: op_safe_closure_pa_1(sc); goto BEGIN;

	case OP_SAFE_CLOSURE_PP: if (!closure_is_fine(sc, sc->code, FINE_SAFE_CLOSURE, 2))  {op_unknown_np(sc); goto EVAL;}
	case HOP_SAFE_CLOSURE_PP: op_safe_closure_pp(sc); goto EVAL;
	case OP_SAFE_CLOSURE_PP_1: op_safe_closure_pp_1(sc); goto EVAL;

	case OP_ANY_CLOSURE_3P:   if (!closure_is_fine(sc, sc->code, FINE_SAFE_CLOSURE, 3)) {op_unknown_np(sc); goto EVAL;}
	case HOP_ANY_CLOSURE_3P:  op_any_closure_3p(sc); goto EVAL;
	case OP_ANY_CLOSURE_3P_1: if (!op_any_closure_3p_1(sc)) goto EVAL; goto BEGIN;
	case OP_ANY_CLOSURE_3P_2: if (!op_any_closure_3p_2(sc)) goto EVAL; goto BEGIN;
	case OP_ANY_CLOSURE_3P_3: op_any_closure_3p_3(sc); goto BEGIN;

	case OP_ANY_CLOSURE_4P:   if (!closure_is_fine(sc, sc->code, FINE_SAFE_CLOSURE, 4))  {op_unknown_np(sc); goto EVAL;}
	case HOP_ANY_CLOSURE_4P:  op_any_closure_4p(sc); goto EVAL;
	case OP_ANY_CLOSURE_4P_1: if (!op_any_closure_4p_1(sc)) goto EVAL; goto BEGIN;
	case OP_ANY_CLOSURE_4P_2: if (!op_any_closure_4p_2(sc)) goto EVAL; goto BEGIN;
	case OP_ANY_CLOSURE_4P_3: if (!op_any_closure_4p_3(sc)) goto EVAL; goto BEGIN;
	case OP_ANY_CLOSURE_4P_4: op_any_closure_4p_4(sc); goto BEGIN;

	case OP_CLOSURE_FA: if (!closure_is_fine(sc, sc->code, FINE_UNSAFE_CLOSURE, 2)) break;
	case HOP_CLOSURE_FA: op_closure_fa(sc); goto EVAL;

	case OP_CLOSURE_SS: if (!closure_is_ok(sc, sc->code, OK_UNSAFE_CLOSURE_M, 2)) {op_unknown_gg(sc); goto EVAL;} /* op_unknown_gg always returns true */
	case HOP_CLOSURE_SS: op_closure_ss(sc); goto EVAL;

	case OP_CLOSURE_SS_O: if (!closure_is_ok(sc, sc->code, OK_UNSAFE_CLOSURE_P, 2)) {op_unknown_gg(sc); goto EVAL;}
	case HOP_CLOSURE_SS_O: op_closure_ss_o(sc); goto EVAL;

	case OP_SAFE_CLOSURE_SS: if (!closure_is_ok(sc, sc->code, OK_SAFE_CLOSURE_M, 2)) {op_unknown_gg(sc); goto EVAL;}
	case HOP_SAFE_CLOSURE_SS: op_safe_closure_ss(sc); goto EVAL;

	case OP_SAFE_CLOSURE_SS_O: if (!closure_is_ok(sc, sc->code, OK_SAFE_CLOSURE_P, 2)) {op_unknown_gg(sc); goto EVAL;}
	case HOP_SAFE_CLOSURE_SS_O: op_safe_closure_ss_o(sc); goto EVAL;

	case OP_SAFE_CLOSURE_SS_A: if (!closure_is_ok(sc, sc->code, OK_SAFE_CLOSURE_A, 2)) {op_unknown_gg(sc); goto EVAL;}
	case HOP_SAFE_CLOSURE_SS_A: sc->value = op_safe_closure_ss_a(sc, sc->code); continue;

	case OP_CLOSURE_3S: if (!closure_is_fine(sc, sc->code, FINE_UNSAFE_CLOSURE, 3)) {op_unknown_ns(sc); goto EVAL;}
	case HOP_CLOSURE_3S: op_closure_3s(sc); goto EVAL; /* "fine" here means changing func (as arg) does not constantly call op_unknown_ns */

	case OP_CLOSURE_3S_O: if (!closure_is_ok(sc, sc->code, OK_UNSAFE_CLOSURE_P, 3)) {op_unknown_ns(sc); goto EVAL;}
	case HOP_CLOSURE_3S_O: op_closure_3s_o(sc); goto EVAL;

	case OP_CLOSURE_4S: if (!closure_is_fine(sc, sc->code, FINE_UNSAFE_CLOSURE, 4)) {op_unknown_ns(sc); goto EVAL;}
	case HOP_CLOSURE_4S: op_closure_4s(sc); goto EVAL;

	case OP_CLOSURE_4S_O: if (!closure_is_ok(sc, sc->code, OK_UNSAFE_CLOSURE_P, 4)) {op_unknown_ns(sc); goto EVAL;}
	case HOP_CLOSURE_4S_O: op_closure_4s_o(sc); goto EVAL;

	case OP_CLOSURE_5S: if (!closure_is_fine(sc, sc->code, FINE_UNSAFE_CLOSURE, 5)) {op_unknown_ns(sc); goto EVAL;}
	case HOP_CLOSURE_5S: op_closure_5s(sc); goto EVAL;

	case OP_CLOSURE_SC: if (!closure_is_ok(sc, sc->code, OK_UNSAFE_CLOSURE_M, 2)) {op_unknown_gg(sc); goto EVAL;}
	case HOP_CLOSURE_SC: op_closure_sc(sc); goto EVAL;

	case OP_CLOSURE_SC_O: if (!closure_is_ok(sc, sc->code, OK_UNSAFE_CLOSURE_P, 2)) {op_unknown_gg(sc); goto EVAL;}
	case HOP_CLOSURE_SC_O: op_closure_sc_o(sc); goto EVAL;

	case OP_SAFE_CLOSURE_SC: if (!closure_is_ok(sc, sc->code, OK_SAFE_CLOSURE_M, 2)) {op_unknown_gg(sc); goto EVAL;}
	case HOP_SAFE_CLOSURE_SC: op_safe_closure_sc(sc); goto EVAL;

	case OP_SAFE_CLOSURE_SC_O: if (!closure_is_ok(sc, sc->code, OK_SAFE_CLOSURE_P, 2)) {op_unknown_gg(sc); goto EVAL;}
	case HOP_SAFE_CLOSURE_SC_O: op_safe_closure_sc_o(sc); goto EVAL;

	case OP_CLOSURE_AA: if (!closure_is_ok(sc, sc->code, OK_UNSAFE_CLOSURE_M, 2)) {op_unknown_aa(sc); goto EVAL;}
	case HOP_CLOSURE_AA: op_closure_aa(sc); goto EVAL;

	case OP_CLOSURE_AA_O: if (!closure_is_ok(sc, sc->code, OK_UNSAFE_CLOSURE_P, 2)) {op_unknown_aa(sc); goto EVAL;}
	case HOP_CLOSURE_AA_O: inline_op_closure_aa_o(sc); goto EVAL;

	case OP_SAFE_CLOSURE_AA: if (!closure_is_ok(sc, sc->code, OK_SAFE_CLOSURE_M, 2)) {op_unknown_aa(sc); goto EVAL;}
	case HOP_SAFE_CLOSURE_AA: op_safe_closure_aa(sc); goto EVAL;

	case OP_SAFE_CLOSURE_AA_O: if (!closure_is_ok(sc, sc->code, OK_SAFE_CLOSURE_P, 2)) {op_unknown_aa(sc); goto EVAL;}
	case HOP_SAFE_CLOSURE_AA_O: op_safe_closure_aa_o(sc); goto EVAL;

	case OP_SAFE_CLOSURE_AA_A: if (!closure_is_ok(sc, sc->code, OK_SAFE_CLOSURE_A, 2)) {op_unknown_aa(sc); goto EVAL;}
	case HOP_SAFE_CLOSURE_AA_A: sc->value = fx_safe_closure_aa_a(sc, sc->code); continue;

	case OP_SAFE_CLOSURE_SSA: if (!closure_is_fine(sc, sc->code, FINE_SAFE_CLOSURE, 3)) {op_unknown_na(sc); goto EVAL;} /* op_unknown_na always return true */
	case HOP_SAFE_CLOSURE_SSA: op_safe_closure_ssa(sc); goto EVAL;

	case OP_SAFE_CLOSURE_SAA: if (!closure_is_fine(sc, sc->code, FINE_SAFE_CLOSURE, 3)) {op_unknown_na(sc); goto EVAL;}
	case HOP_SAFE_CLOSURE_SAA: op_safe_closure_saa(sc); goto EVAL;

	case OP_SAFE_CLOSURE_AGG: if (!closure_is_fine(sc, sc->code, FINE_SAFE_CLOSURE, 3)) {op_unknown_na(sc); goto EVAL;}
	case HOP_SAFE_CLOSURE_AGG: op_safe_closure_agg(sc); goto EVAL;

	case OP_SAFE_CLOSURE_3A: if (!closure_is_ok(sc, sc->code, FINE_SAFE_CLOSURE, 3)) {op_unknown_na(sc); goto EVAL;}
	case HOP_SAFE_CLOSURE_3A: op_safe_closure_3a(sc); goto EVAL;

	case OP_SAFE_CLOSURE_NS:  if (!closure_is_fine(sc, sc->code, FINE_SAFE_CLOSURE, opt3_arglen(cdr(sc->code)))) {op_unknown_ns(sc); goto EVAL;}
	case HOP_SAFE_CLOSURE_NS: op_safe_closure_ns(sc); goto EVAL;

	case OP_SAFE_CLOSURE_NA:  if (!closure_is_fine(sc, sc->code, FINE_SAFE_CLOSURE, opt3_arglen(cdr(sc->code)))) {op_unknown_na(sc); goto EVAL;}
	case HOP_SAFE_CLOSURE_NA: op_safe_closure_na(sc); goto EVAL;

	case OP_SAFE_CLOSURE_3S:  if (!closure_is_fine(sc, sc->code, FINE_SAFE_CLOSURE, 3)) {op_unknown_ns(sc); goto EVAL;}
	case HOP_SAFE_CLOSURE_3S: op_safe_closure_3s(sc); goto EVAL;

	case OP_SAFE_CLOSURE_3S_A: if (!closure_is_ok(sc, sc->code, OK_SAFE_CLOSURE_A, 3)) {op_unknown_ns(sc); goto EVAL;}
	case HOP_SAFE_CLOSURE_3S_A: sc->value = op_safe_closure_3s_a(sc, sc->code); continue;

	case OP_CLOSURE_NS:  if (!closure_is_fine(sc, sc->code, FINE_UNSAFE_CLOSURE, opt3_arglen(cdr(sc->code)))) {op_unknown_ns(sc); goto EVAL;}
	case HOP_CLOSURE_NS: op_closure_ns(sc); goto EVAL;

	case OP_CLOSURE_ASS:  if (!closure_is_fine(sc, sc->code, FINE_UNSAFE_CLOSURE, 3)) {op_unknown_na(sc); goto EVAL;}
	case HOP_CLOSURE_ASS: op_closure_ass(sc); goto EVAL;

	case OP_CLOSURE_AAS:  if (!closure_is_fine(sc, sc->code, FINE_UNSAFE_CLOSURE, 3)) {op_unknown_na(sc); goto EVAL;}
	case HOP_CLOSURE_AAS: op_closure_aas(sc); goto EVAL;

	case OP_CLOSURE_SAA:  if (!closure_is_fine(sc, sc->code, FINE_UNSAFE_CLOSURE, 3)) {op_unknown_na(sc); goto EVAL;}
	case HOP_CLOSURE_SAA: op_closure_saa(sc); goto EVAL;

	case OP_CLOSURE_ASA:  if (!closure_is_fine(sc, sc->code, FINE_UNSAFE_CLOSURE, 3)) {op_unknown_na(sc); goto EVAL;}
	case HOP_CLOSURE_ASA: op_closure_asa(sc); goto EVAL;

	case OP_CLOSURE_SAS:  if (!closure_is_fine(sc, sc->code, FINE_UNSAFE_CLOSURE, 3)) {op_unknown_na(sc); goto EVAL;}
	case HOP_CLOSURE_SAS: op_closure_sas(sc); goto EVAL;

	case OP_CLOSURE_3A:  if (!closure_is_fine(sc, sc->code, FINE_UNSAFE_CLOSURE, 3)) {op_unknown_na(sc); goto EVAL;}
	case HOP_CLOSURE_3A: op_closure_3a(sc); goto EVAL;

 	case OP_CLOSURE_4A:  if (!closure_is_fine(sc, sc->code, FINE_UNSAFE_CLOSURE, 4)) {op_unknown_na(sc); goto EVAL;}
 	case HOP_CLOSURE_4A: op_closure_4a(sc); goto EVAL;

	case OP_CLOSURE_NA: if (!closure_is_fine(sc, sc->code, FINE_UNSAFE_CLOSURE, opt3_arglen(cdr(sc->code)))) {op_unknown_na(sc); goto EVAL;}
	case HOP_CLOSURE_NA: op_closure_na(sc); goto EVAL;

	case OP_ANY_CLOSURE_NP: if (!closure_np_is_ok(sc, sc->code)) {op_unknown_np(sc); goto EVAL;}
	case HOP_ANY_CLOSURE_NP: op_any_closure_np(sc); goto EVAL;
	case OP_ANY_CLOSURE_NP_1:
	  if (!inline_collect_np_args(sc, OP_ANY_CLOSURE_NP_1, cons(sc, sc->value, sc->args)))
	    op_any_closure_np_end(sc);
	  goto EVAL;
	case OP_ANY_CLOSURE_NP_2:
	  sc->args = cons(sc, sc->value, sc->args);
	  op_any_closure_np_end(sc);
	  goto EVAL;

	case OP_ANY_CLOSURE_SYM: if (!check_closure_sym(sc, 1)) break;   /* (lambda args ...) */
	case HOP_ANY_CLOSURE_SYM: op_any_closure_sym(sc); goto BEGIN;
	case OP_ANY_CLOSURE_A_SYM: if (!check_closure_sym(sc, 2)) break; /* (lambda (a . args) ...) */
	case HOP_ANY_CLOSURE_A_SYM: op_any_closure_a_sym(sc); goto BEGIN;


	case OP_SAFE_CLOSURE_STAR_A: if (!closure_star_is_fine(sc, sc->code, FINE_SAFE_CLOSURE_STAR, 1)) {if (op_unknown_a(sc)) goto EVAL; continue;}
	case HOP_SAFE_CLOSURE_STAR_A: op_safe_closure_star_a(sc, sc->code); goto BEGIN;

	case OP_SAFE_CLOSURE_STAR_A1: if (!closure_star_is_fine(sc, sc->code, FINE_SAFE_CLOSURE_STAR, 1)) {if (op_unknown_a(sc)) goto EVAL; continue;}
	case HOP_SAFE_CLOSURE_STAR_A1: op_safe_closure_star_a1(sc, sc->code); goto BEGIN;

	case OP_SAFE_CLOSURE_STAR_KA: if (!closure_star_is_fine(sc, sc->code, FINE_SAFE_CLOSURE_STAR, 1)) {if (op_unknown_a(sc)) goto EVAL; continue;}
	case HOP_SAFE_CLOSURE_STAR_KA: op_safe_closure_star_ka(sc, sc->code); goto BEGIN;

	case OP_SAFE_CLOSURE_STAR_AA: if (!closure_star_is_fine(sc, sc->code, FINE_SAFE_CLOSURE_STAR, 2)) {op_unknown_aa(sc); goto EVAL;}
	case HOP_SAFE_CLOSURE_STAR_AA: op_safe_closure_star_aa(sc, sc->code); goto BEGIN;

	case OP_SAFE_CLOSURE_STAR_AA_O: if (!closure_star_is_fine(sc, sc->code, FINE_SAFE_CLOSURE_STAR, 2)) {op_unknown_aa(sc); goto EVAL;}
	case HOP_SAFE_CLOSURE_STAR_AA_O: op_safe_closure_star_aa(sc, sc->code); sc->code = car(sc->code); goto EVAL;

	case OP_SAFE_CLOSURE_STAR_3A: if (!closure_star_is_fine(sc, sc->code, FINE_UNSAFE_CLOSURE_STAR, 3)) {op_unknown_na(sc); goto EVAL;}
	case HOP_SAFE_CLOSURE_STAR_3A: if (op_safe_closure_star_3a(sc, sc->code)) goto EVAL; goto BEGIN;

	case OP_SAFE_CLOSURE_STAR_NA:
	  if (!closure_star_is_fine(sc, sc->code, FINE_SAFE_CLOSURE_STAR, (is_pair(cdr(sc->code))) ? opt3_arglen(cdr(sc->code)) : 0))
	    {op_unknown_na(sc); goto EVAL;}
	case HOP_SAFE_CLOSURE_STAR_NA: if (op_safe_closure_star_na(sc, sc->code)) goto EVAL; goto BEGIN;

	case OP_SAFE_CLOSURE_STAR_NA_0: if (!closure_star_is_fine(sc, sc->code, FINE_SAFE_CLOSURE_STAR, 0)) {if (op_unknown(sc)) goto EVAL; continue;}
	case HOP_SAFE_CLOSURE_STAR_NA_0: if (op_safe_closure_star_na_0(sc, sc->code)) goto EVAL; goto BEGIN;

	case OP_SAFE_CLOSURE_STAR_NA_1: if (!closure_star_is_fine(sc, sc->code, FINE_SAFE_CLOSURE_STAR, 1)) {if (op_unknown_a(sc)) goto EVAL; continue;}
	case HOP_SAFE_CLOSURE_STAR_NA_1: if (op_safe_closure_star_na_1(sc, sc->code)) goto EVAL; goto BEGIN;

	case OP_SAFE_CLOSURE_STAR_NA_2: if (!closure_star_is_fine(sc, sc->code, FINE_SAFE_CLOSURE_STAR, 2)) {op_unknown_aa(sc); goto EVAL;}
	case HOP_SAFE_CLOSURE_STAR_NA_2: if (op_safe_closure_star_na_2(sc, sc->code)) goto EVAL; goto BEGIN;


	case OP_CLOSURE_STAR_A: if (!closure_star_is_fine(sc, sc->code, FINE_UNSAFE_CLOSURE_STAR, 1)) {if (op_unknown_a(sc)) goto EVAL; continue;}
	case HOP_CLOSURE_STAR_A: op_closure_star_a(sc, sc->code); goto BEGIN;

	case OP_CLOSURE_STAR_KA: if (!closure_star_is_fine(sc, sc->code, FINE_UNSAFE_CLOSURE_STAR, 1)) {op_unknown_aa(sc); goto EVAL;}
	case HOP_CLOSURE_STAR_KA: op_closure_star_ka(sc, sc->code); goto BEGIN;

	case OP_CLOSURE_STAR_NA:
	  if (!closure_star_is_fine(sc, sc->code, FINE_UNSAFE_CLOSURE_STAR, (is_pair(cdr(sc->code))) ? opt3_arglen(cdr(sc->code)) : 0))
	    {op_unknown_na(sc); goto EVAL;}
	case HOP_CLOSURE_STAR_NA: if (op_closure_star_na(sc, sc->code)) goto EVAL; goto BEGIN;


	  /* these nine are ok */
	case OP_TC_CASE_LA:               if (op_tc_case_la(sc, sc->code, 1))                continue; goto BEGIN;
	case OP_TC_CASE_L2A:              if (op_tc_case_la(sc, sc->code, 2))                continue; goto BEGIN;
	case OP_TC_CASE_L3A:              if (op_tc_case_la(sc, sc->code, 3))                continue; goto BEGIN;
	case OP_TC_WHEN_LA:               sc->value = op_tc_when_la(sc, sc->code);           continue;
	case OP_TC_WHEN_L2A:              sc->value = op_tc_when_l2a(sc, sc->code);          continue;
	case OP_TC_WHEN_L3A:              sc->value = op_tc_when_l3a(sc, sc->code);          continue;
	case OP_TC_IF_A_Z_LA:             if (op_tc_if_a_z_la(sc, sc->code))                 continue; goto EVAL;
	case OP_TC_IF_A_Z_L2A:            if (op_tc_if_a_z_l2a(sc, sc->code))                continue; goto EVAL;
	case OP_TC_IF_A_Z_L3A:            if (op_tc_if_a_z_l3a(sc, sc->code))                continue; goto EVAL;

	case OP_TC_IF_A_Z_IF_A_Z_LA:      if (op_tc_if_a_z_if_a_z_la(sc, sc->code, true))    continue; goto EVAL;
	case OP_TC_IF_A_Z_IF_A_LA_Z:      if (op_tc_if_a_z_if_a_z_la(sc, sc->code, false))   continue; goto EVAL;
 	case OP_TC_AND_A_IF_A_LA_Z:       if (op_tc_if_a_z_if_a_z_la(sc, sc->code, false))   continue; goto EVAL;
 	case OP_TC_AND_A_IF_A_Z_LA:       if (op_tc_if_a_z_if_a_z_la(sc, sc->code, true))    continue; goto EVAL;

	case OP_TC_IF_A_Z_IF_A_Z_L2A:     if (op_tc_if_a_z_if_a_z_l2a(sc, sc->code))         continue; goto EVAL;
	case OP_TC_IF_A_Z_IF_A_L2A_Z:     if (op_tc_if_a_z_if_a_l2a_z(sc, sc->code))         continue; goto EVAL;

	case OP_TC_IF_A_Z_IF_A_Z_L3A:     if (op_tc_if_a_z_if_a_z_l3a(sc, sc->code, true))   continue; goto EVAL;
	case OP_TC_IF_A_Z_IF_A_L3A_Z:     if (op_tc_if_a_z_if_a_z_l3a(sc, sc->code, false))  continue; goto EVAL;

	case OP_TC_AND_A_OR_A_LA:         sc->value = op_tc_and_a_or_a_la(sc, sc->code);     continue;
	case OP_TC_OR_A_AND_A_LA:         sc->value = op_tc_or_a_and_a_la(sc, sc->code);     continue;
	case OP_TC_AND_A_OR_A_L2A:        sc->value = op_tc_and_a_or_a_l2a(sc, sc->code);    continue;
	case OP_TC_OR_A_AND_A_L2A:        sc->value = op_tc_or_a_and_a_l2a(sc, sc->code);    continue;
	case OP_TC_AND_A_OR_A_L3A:        sc->value = op_tc_and_a_or_a_l3a(sc, sc->code);    continue;
	case OP_TC_OR_A_AND_A_L3A:        sc->value = op_tc_or_a_and_a_l3a(sc, sc->code);    continue;
	case OP_TC_OR_A_AND_A_A_LA:       sc->value = op_tc_or_a_and_a_a_la(sc, sc->code);   continue;
	case OP_TC_OR_A_AND_A_A_L3A:      sc->value = op_tc_or_a_and_a_a_l3a(sc, sc->code);  continue;
	case OP_TC_AND_A_OR_A_A_LA:       sc->value = op_tc_and_a_or_a_a_la(sc, sc->code);   continue;
	case OP_TC_OR_A_A_AND_A_A_LA:     sc->value = op_tc_or_a_a_and_a_a_la(sc, sc->code); continue;

	case OP_TC_LET_IF_A_Z_LA:         if (op_tc_let_if_a_z_la(sc, sc->code))             continue; goto EVAL;
	case OP_TC_LET_IF_A_Z_L2A:        if (op_tc_let_if_a_z_l2a(sc, sc->code))            continue; goto EVAL;
	case OP_TC_LET_WHEN_L2A:          sc->value = op_tc_let_when_l2a(sc, sc->code);      continue;

	case OP_TC_COND_A_Z_A_L2A_L2A:    if (op_tc_cond_a_z_a_l2a_l2a(sc, sc->code))        continue; goto EVAL;
	case OP_TC_IF_A_Z_IF_A_L3A_L3A:   if (op_tc_if_a_z_if_a_l3a_l3a(sc, sc->code))       continue; goto EVAL;

	case OP_TC_IF_A_Z_LET_IF_A_Z_L2A: if (op_tc_if_a_z_let_if_a_z_l2a(sc, sc->code))     continue; goto EVAL;
	case OP_TC_LET_COND:              if (op_tc_let_cond(sc, sc->code))                  continue; goto EVAL;
	case OP_TC_COND_N:                if (op_tc_cond_n(sc, sc->code))                    continue; goto EVAL;


	  /* these six are ok */
	case OP_RECUR_IF_A_A_opLA_LAq:          sc->value = op_recur_if_a_a_opla_laq(sc, sc->code);          continue;
	case OP_RECUR_IF_A_A_opL2A_L2Aq:        sc->value = op_recur_if_a_a_opl2a_l2aq(sc, sc->code);        continue;
	case OP_RECUR_IF_A_A_opL3A_L3Aq:        sc->value = op_recur_if_a_a_opl3a_l3aq(sc, sc->code);        continue;
	case OP_RECUR_IF_A_A_opA_LAq:           sc->value = op_recur_if_a_a_opa_laq(sc, sc->code);           continue;
	case OP_RECUR_IF_A_A_opA_L2Aq:          sc->value = op_recur_if_a_a_opa_l2aq(sc, sc->code);          continue;
	case OP_RECUR_IF_A_A_opA_L3Aq:          sc->value = op_recur_if_a_a_opa_l3aq(sc, sc->code);          continue;

	  /* these 3 need 2 true_quit cases */
	case OP_RECUR_IF_A_A_IF_A_A_opLA_LAq:   sc->value = op_recur_if_a_a_if_a_a_opla_laq(sc, sc->code);   continue;
	case OP_RECUR_IF_A_A_IF_A_A_opL2A_L2Aq: sc->value = op_recur_if_a_a_if_a_a_opl2a_l2aq(sc, sc->code); continue;
	case OP_RECUR_IF_A_A_IF_A_A_opL3A_L3Aq: sc->value = op_recur_if_a_a_if_a_a_opl3a_l3aq(sc, sc->code); continue;

	case OP_RECUR_IF_A_A_opA_LA_LAq:        sc->value = op_recur_if_a_a_opa_la_laq(sc, sc->code);        continue;
	case OP_RECUR_IF_A_A_opLA_LA_LAq:       sc->value = op_recur_if_a_a_opla_la_laq(sc, sc->code);       continue;
	case OP_RECUR_IF_A_A_IF_A_L2A_opA_L2Aq: sc->value = op_recur_if_a_a_if_a_l2a_opa_l2aq(sc, sc->code); continue;
	case OP_RECUR_COND_A_A_A_A_opA_L2Aq:    sc->value = op_recur_cond_a_a_a_a_opa_l2aq(sc, sc->code);    continue;
	case OP_RECUR_COND_A_A_A_L2A_LopA_L2Aq: sc->value = op_recur_cond_a_a_a_l2a_lopa_l2aq(sc, sc->code); continue;
	case OP_RECUR_IF_A_A_AND_A_L2A_L2A:     sc->value = op_recur_if_a_a_and_a_l2a_l2a(sc, sc->code);     continue;
	case OP_RECUR_AND_A_OR_A_L2A_L2A:       sc->value = op_recur_and_a_or_a_l2a_l2a(sc, sc->code);       continue;


	case OP_IMPLICIT_VECTOR_REF_A:      if (!inline_op_implicit_vector_ref_a(sc)) {if (op_unknown_a(sc))  goto EVAL;} continue;
	case OP_IMPLICIT_VECTOR_REF_AA:     if (!op_implicit_vector_ref_aa(sc))       {op_unknown_aa(sc); goto EVAL;}     continue;
	case OP_IMPLICIT_STRING_REF_A:      if (!op_implicit_string_ref_a(sc))        {if (op_unknown_a(sc))  goto EVAL;} continue;
	case OP_IMPLICIT_HASH_TABLE_REF_A:  if (!op_implicit_hash_table_ref_a(sc))    {if (op_unknown_a(sc))  goto EVAL;} continue;
	case OP_IMPLICIT_HASH_TABLE_REF_AA: if (!op_implicit_hash_table_ref_aa(sc))   {if (op_unknown_a(sc))  goto EVAL;} continue;
	case OP_IMPLICIT_CONTINUATION_A:    if (!op_implicit_continuation_a(sc))      {if (op_unknown_a(sc))  goto EVAL;} continue;
	case OP_IMPLICIT_ITERATE:           if (!op_implicit_iterate(sc))             {if (op_unknown(sc))    goto EVAL;} continue;
	case OP_IMPLICIT_LET_REF_C:         if (!op_implicit_let_ref_c(sc))           {if ((has_fx(cdr(sc->code))) && (op_unknown_a(sc))) goto EVAL;} continue;
	case OP_IMPLICIT_LET_REF_A:         if (!op_implicit_let_ref_a(sc))           {if (op_unknown_a(sc))  goto EVAL;} continue;
	case OP_IMPLICIT_PAIR_REF_A:        if (!op_implicit_pair_ref_a(sc))          {if (op_unknown_a(sc))  goto EVAL;} continue;
	case OP_IMPLICIT_PAIR_REF_AA:       if (!op_implicit_pair_ref_aa(sc))         {op_unknown_aa(sc); goto EVAL;}     continue;
	case OP_IMPLICIT_C_OBJECT_REF_A:    if (!op_implicit_c_object_ref_a(sc))      {if (op_unknown_a(sc))  goto EVAL;} continue;
	case OP_IMPLICIT_GOTO:              if (!op_implicit_goto(sc))                {if (op_unknown(sc))    goto EVAL;} continue;
	case OP_IMPLICIT_GOTO_A:            if (!op_implicit_goto_a(sc))              {if (op_unknown_a(sc))  goto EVAL;} continue;
	case OP_IMPLICIT_STARLET_REF_S:     sc->value = starlet(sc, opt3_int(sc->code)); continue;
	case OP_IMPLICIT_STARLET_SET_S:     sc->value = starlet_set_1(sc, opt3_sym(sc->code), fx_call(sc, cddr(sc->code))); continue;

	case OP_SYMBOL:      sc->value = lookup_checked(sc, sc->code);     continue;
	case OP_CONSTANT:    sc->value = sc->code;                         continue;
	case OP_PAIR_PAIR:   if (op_pair_pair(sc)) goto EVAL;              continue;         /* car is pair ((if x car cadr) ...) */
	case OP_PAIR_ANY:    sc->value = car(sc->code);                    goto EVAL_ARGS_TOP;
	case OP_PAIR_SYM:    if (op_pair_sym(sc)) goto EVAL_ARGS_TOP;      continue;

	case OP_UNKNOWN:    sc->last_function = lookup_checked(sc, car(sc->code)); if (op_unknown(sc)) goto EVAL; continue;
	case OP_UNKNOWN_NS: sc->last_function = lookup_checked(sc, car(sc->code)); op_unknown_ns(sc); goto EVAL;
	case OP_UNKNOWN_S:  sc->last_function = lookup_checked(sc, car(sc->code)); if (op_unknown_s(sc)) goto EVAL; continue;
	case OP_UNKNOWN_GG: sc->last_function = lookup_checked(sc, car(sc->code)); op_unknown_gg(sc); goto EVAL;
	case OP_UNKNOWN_A:  sc->last_function = lookup_checked(sc, car(sc->code)); if (op_unknown_a(sc)) goto EVAL; continue;
	case OP_UNKNOWN_AA: sc->last_function = lookup_checked(sc, car(sc->code)); op_unknown_aa(sc); goto EVAL;
	case OP_UNKNOWN_NA: sc->last_function = lookup_checked(sc, car(sc->code)); op_unknown_na(sc); goto EVAL;
	case OP_UNKNOWN_NP: sc->last_function = lookup_checked(sc, car(sc->code)); op_unknown_np(sc); goto EVAL;


	case OP_EVAL_SET1_NO_MV:
	  sc->args = list_1(sc, sc->value);
	  goto APPLY; /* args = (val), code = setter */

	case OP_EVAL_SET2_NO_MV: sc->args = pair_append(sc, sc->args, list_1(sc, sc->value)); goto APPLY; /* <val> is a normal value */
	  /* perhaps in_place is safe here: args=list_1(sc->value) if eval_set2, mv if eval_set2_mv */

	case OP_EVAL_SET2_MV: /* <inds> = sc->value is a mv */
	  push_stack(sc, OP_EVAL_SET2_NO_MV, sc->value, sc->code); /* sc->value = inds */
	  goto EVAL_SET2;

	case OP_EVAL_SET2: /* <ind> = sc->value is a normal value */
	  push_stack(sc, OP_EVAL_SET2_NO_MV, list_1(sc, sc->value), sc->code); /* sc->value = ind */
	EVAL_SET2:
	  sc->code = sc->args; /* value */
	  sc->cur_op = optimize_op(sc->code);
	  goto TOP_NO_POP;

	case OP_EVAL_SET3_NO_MV: op_eval_set3_no_mv(sc); goto APPLY; /* <val> is a normal value */

	case OP_EVAL_SET3_MV: /* <inds> = sc->value is a mv */
	  sc->args = (is_null(sc->args)) ? sc->value : pair_append(sc, sc->args, T_Lst(sc->value));
	  goto EVAL_SET3;

	case OP_EVAL_SET3: /* <ind> = sc->value is a normal value */
	  sc->args = (is_null(sc->args)) ? list_1(sc, sc->value) : pair_append(sc, sc->args, list_1(sc, sc->value)); /* not in_place here */
	EVAL_SET3:
	  op_eval_set3(sc);
	  goto TOP_NO_POP;

	case OP_EVAL_ARGS1: op_eval_args1(sc); goto APPLY;
	case OP_EVAL_ARGS2: op_eval_args2(sc); goto APPLY; /* sc->value is the last arg, [so if is_null(cdr(sc->code) and current is pair, push args2] */
	case OP_EVAL_ARGS3: op_eval_args3(sc); goto APPLY; /* sc->value is the next-to-last arg, and the last arg is not a list (so values can't mess us up!) */
	case OP_EVAL_ARGS4: sc->args = cons(sc, sc->value, sc->args); goto EVAL_ARGS_PAIR;
	case OP_EVAL_ARGS5: op_eval_args5(sc); goto APPLY;

	EVAL_ARGS_TOP:
	case OP_EVAL_ARGS:
	  if (dont_eval_args(sc->value))
	    {
	      if (eval_args_no_eval_args(sc)) goto APPLY;
	      goto TOP_NO_POP;
	    }
	  sc->code = cdr(sc->code);
	  /* sc->value is the func (but can be anything if the code is messed up: (#\a 3))
	   *   we don't have to delay lookup of the func because arg evaluation order is not specified, so
	   *     (let ((func +)) (func (let () (set! func -) 3) 2))
	   *   can return 5.
	   */
	  push_op_stack(sc, sc->value);
	  if (sc->op_stack_now >= sc->op_stack_end)
	    resize_op_stack(sc);
	  sc->args = sc->nil;

	EVAL_ARGS:	          /* first time, value = op, args = nil, code is args */
	  if (is_pair(sc->code))  /* evaluate current arg -- must check for pair here, not sc->nil (improper list as args) */
	    {
	      if ((sc->safety > no_safety) && (!is_safety_checked(sc->code)))
		{ /* this can happen */
		  if (tree_is_cyclic(sc, sc->code))
		    syntax_error_nr(sc, "attempt to evaluate a circular list: ~A", 39, sc->code);
		  set_safety_checked(sc->code);
		}
	    EVAL_ARGS_PAIR:
	      if (is_pair(car(sc->code)))
		{
		  eval_args_pair_car(sc);
		  goto EVAL;
		}
	      if (is_pair(cdr(sc->code)))
		{
		  const s7_pointer head = car(sc->code); /* not a pair */
		  sc->code = cdr(sc->code);
		  sc->value = (is_symbol(head)) ? lookup_checked(sc, head) : T_Ext(head);
		  /* sc->value is the current arg's value, sc->code is pointing to the next */

		  /* cdr(sc->code) might not be a pair or nil here! (eq? #f . 1) -> sc->code is 1 */
		  if (is_null(cdr(sc->code)))
		    {
		      if (eval_args_last_arg(sc)) goto EVAL;
		      /* drop into APPLY */
		    }
		  else
		    {
		      /* here we know sc->code is a pair, cdr(sc->code) is not null, sc->value is the previous arg's value */
		      sc->args = cons(sc, sc->value, sc->args);
		      goto EVAL_ARGS_PAIR;
		    }}
	      else eval_last_arg(sc, car(sc->code));
	      /* drop into APPLY */
	    }
	  else                       /* got all args -- go to apply */
	    {
	      /* *(--sc->op_stack_now) is the "function" (sc->value perhaps), sc->code is the arglist end, sc->args might be the preceding args reversed? */
	      if (is_not_null(sc->code))
		improper_arglist_error_nr(sc);
	      sc->code = pop_op_stack(sc);
	      sc->args = proper_list_reverse_in_place(sc, sc->args);
	    }
	  /* turning this into a call on an array of functions was not a complete disaster, but tauto.scm was ~1.5% slower.
	   *   the array-index overhead is the same as the current switch statement's, but there was also the boolean+jump overhead,
	   *   and the function-local overhead currently otherwise 0 if inlined.
	   */
	APPLY:
	case OP_APPLY:
	  if (SHOW_EVAL_OPS) safe_print(fprintf(stderr, "  %s[%d]: %sop_apply%s %s (%s) to %s\n", __func__, __LINE__,
						bold_text, unbold_text, display_truncated(sc->code), s7_type_names[type(sc->code)], display_truncated(sc->args)));
	  /* pulling out T_C_FUNCTION (to avoid the switch) does not gain anything in the timing tests */
	  switch (type(sc->code))
	    {
	    case T_C_FUNCTION:          sc->value = apply_c_function(sc, sc->code, sc->args); continue; /* only call so it does get inlined */
	    case T_C_RST_NO_REQ_FUNCTION: apply_c_rst_no_req_function(sc); continue;
	    case T_C_FUNCTION_STAR:     apply_c_function_star(sc);      continue;
	    case T_CONTINUATION:        call_with_current_continuation(sc); continue;
	    case T_GOTO:	        call_with_exit(sc);	        continue;
	    case T_C_OBJECT:	        apply_c_object(sc);	        continue;
	    case T_STRING:	        apply_string(sc);	        continue;
	    case T_HASH_TABLE:	        apply_hash_table(sc);           continue;
	    case T_ITERATOR:	        apply_iterator(sc);	        continue;
	    case T_LET:	                apply_let(sc);	                continue;
	    case T_INT_VECTOR: case T_BYTE_VECTOR: case T_FLOAT_VECTOR: case T_COMPLEX_VECTOR:
	    case T_VECTOR: 	        apply_vector(sc);	        continue;
	    case T_SYNTAX:	        apply_syntax(sc); 	        goto TOP_NO_POP;
	    case T_PAIR:	        if (apply_pair(sc)) continue;   goto APPLY;
	    case T_CLOSURE:             apply_closure(sc);              goto APPLY_LAMBDA;
	    case T_CLOSURE_STAR:        if (apply_closure_star(sc)) goto EVAL; goto BEGIN;
	    case T_C_MACRO:  	        apply_c_macro(sc);	        goto EVAL;
	    case T_MACRO:               apply_macro(sc);                goto APPLY_LAMBDA;
	    case T_BACRO:               apply_bacro(sc);                goto APPLY_LAMBDA;
	    case T_MACRO_STAR:          apply_macro_star(sc);           goto BEGIN;
	    case T_BACRO_STAR:          apply_bacro_star(sc);           goto BEGIN;
	    default:                    eval_apply_error_nr(sc);
	    }

	case OP_MACRO_STAR_D: if (op_macro_star_d(sc))     goto EVAL_ARGS_TOP; goto BEGIN;
	case OP_MACRO_D:      if (op_macro_d(sc, T_MACRO)) goto EVAL_ARGS_TOP; /* fall through presumably */
	  /* goto EVAL_ARGS_TOP if the "macro" has changed typed in midstream -- normally we fall through */

	APPLY_LAMBDA:
	case OP_APPLY_LAMBDA:
	  inline_apply_lambda(sc);
	  goto BEGIN;

	case OP_LAMBDA_STAR_DEFAULT: if (op_lambda_star_default(sc)) goto EVAL; goto BEGIN;

	case OP_MACROEXPAND_1:
	  switch (op_macroexpand_1(sc)) {case goto_begin: goto BEGIN; case goto_eval: goto EVAL; case goto_start: continue; default: goto APPLY_LAMBDA;}
	case OP_MACROEXPAND:
	  switch (op_macroexpand(sc)) {case goto_begin: goto BEGIN; case goto_eval: goto EVAL; case goto_start: continue; default: goto APPLY_LAMBDA;}


	HEAPSORT: if (op_heapsort(sc)) continue; if (sc->value != sc->F) goto APPLY;
	case OP_SORT1: op_sort1(sc); goto APPLY;
	case OP_SORT2: if (op_sort2(sc)) continue; goto HEAPSORT;
	case OP_SORT:  if (!op_sort(sc)) goto HEAPSORT;
	case OP_SORT3: if (op_sort3(sc)) continue; goto HEAPSORT;
	case OP_SORT_PAIR_END:   sc->value = vector_into_list(sc, sc->value, car(sc->args)); continue;
	case OP_SORT_VECTOR_END: sc->value = vector_into_fi_vector(sc->value, car(sc->args)); continue;
	case OP_SORT_STRING_END: sc->value = vector_into_string(sc->value, car(sc->args)); continue;

#if S7_DEBUGGING
	case OP_MAP_UNWIND: /* this probably can't happen -- left on stack only if opt succeeds then func called */
	  fprintf(stderr, "%s[%d]: op_map_unwind %" ld64 "\n", __func__, __LINE__, sc->map_call_ctr);
	  sc->map_call_ctr--;
	  if (sc->map_call_ctr < 0) {fprintf(stderr, "%s[%d]: map ctr: %" ld64 "\n", __func__, __LINE__, sc->map_call_ctr); sc->map_call_ctr = 0;}
	  continue;
#endif
	case OP_MAP_GATHER: inline_op_map_gather(sc);
	case OP_MAP: if (op_map(sc)) continue; goto APPLY;

	case OP_MAP_GATHER_1: inline_op_map_gather(sc);
	case OP_MAP_1: if (op_map_1(sc)) continue; goto BEGIN;

	case OP_MAP_GATHER_2:
	case OP_MAP_GATHER_3: inline_op_map_gather(sc);
	case OP_MAP_2: if (op_map_2(sc)) continue; goto EVAL;

	case OP_FOR_EACH:   if (op_for_each(sc)) continue;   goto APPLY;
	case OP_FOR_EACH_1: if (inline_op_for_each_1(sc)) continue; goto BEGIN;

	case OP_FOR_EACH_2:
	case OP_FOR_EACH_3: if (inline_op_for_each_2(sc)) continue; goto EVAL;

	case OP_MEMBER_IF:
	case OP_MEMBER_IF1: if (op_member_if(sc)) continue; goto APPLY;

	case OP_ASSOC_IF:
	case OP_ASSOC_IF1:  if (op_assoc_if(sc)) continue;  goto APPLY;


	case OP_SAFE_DOTIMES: /* gen form */
	SAFE_DOTIMES:         /* check_do */
	  switch (op_safe_dotimes(sc))
	    {
	    case goto_safe_do_end_clauses: if (is_null(sc->code)) continue; goto DO_END_CODE;
	    case goto_do_end_clauses: goto DO_END_CLAUSES;
	    case goto_eval:           goto EVAL;
	    case goto_top_no_pop:     goto TOP_NO_POP;
	    default:                  goto BEGIN;
	    }

	case OP_SAFE_DO:
	SAFE_DO:             /* from check_do */
	  switch (op_safe_do(sc)) /* mat */
	    {
	    case goto_safe_do_end_clauses:
	      if (is_null(sc->code)) continue; /* multiple values (as test result) can't happen -- safe do loops involve counters by 1 to some integer end */
	      goto DO_END_CODE;
	    case goto_do_unchecked: goto DO_UNCHECKED;
	    default: goto BEGIN;
	    }

	case OP_DOTIMES_P:
	DOTIMES_P:           /* from check_do */
	  switch (op_dotimes_p(sc))
	    {
	    case goto_do_end_clauses: goto DO_END_CLAUSES;
	    case goto_do_unchecked:   goto DO_UNCHECKED;
	    default:                  goto EVAL;
	    }

	case OP_DOX:
	DOX:                  /* from check_do */
	  switch (op_dox(sc)) /* lg fft exit */
	    {
	    case goto_do_end_clauses: goto DO_END_CLAUSES;
	    case goto_start:          continue;
	    case goto_top_no_pop:     goto TOP_NO_POP; /* includes dox_step_o */
	    default:		      goto BEGIN;
	  }

	DO_NO_BODY:
	case OP_DO_NO_BODY_NA_VARS:        op_do_no_body_na_vars(sc); goto EVAL;
	case OP_DO_NO_BODY_NA_VARS_STEP:   if (op_do_no_body_na_vars_step(sc)) goto DO_END_CLAUSES; goto EVAL;
	case OP_DO_NO_BODY_NA_VARS_STEP_1: if (op_do_no_body_na_vars_step_1(sc)) goto DO_END_CLAUSES; goto EVAL;

	case OP_DO_NO_VARS_NO_OPT:   op_do_no_vars_no_opt(sc); /* fall through */
	case OP_DO_NO_VARS_NO_OPT_1: if (op_do_no_vars_no_opt_1(sc)) goto DO_END_CLAUSES; goto BEGIN;
	case OP_DO_NO_VARS:	     if (op_do_no_vars(sc))          goto DO_END_CLAUSES; goto BEGIN;
	case OP_SAFE_DOTIMES_STEP_O: if (op_safe_dotimes_step_o(sc)) goto DO_END_CLAUSES; goto EVAL;
	case OP_SAFE_DOTIMES_STEP:   if (op_safe_dotimes_step(sc))   goto DO_END_CLAUSES; goto EVAL;
	case OP_SAFE_DO_STEP:        if (op_safe_do_step(sc))        goto DO_END_CLAUSES; goto BEGIN;
	case OP_SIMPLE_DO:           if (op_simple_do(sc))           goto DO_END_CLAUSES; goto BEGIN;
	case OP_SIMPLE_DO_STEP:      if (op_simple_do_step(sc))      goto DO_END_CLAUSES; goto BEGIN;
	case OP_DOTIMES_STEP_O:      if (op_dotimes_step_o(sc))      goto DO_END_CLAUSES; goto EVAL;
	case OP_DOX_INIT:            if (op_dox_init(sc))            goto DO_END_CLAUSES; goto BEGIN;
	case OP_DOX_STEP:            if (op_dox_step_1(sc))          goto DO_END_CLAUSES; op_dox_step(sc);   goto BEGIN;
	case OP_DOX_STEP_O:          if (op_dox_step_1(sc))          goto DO_END_CLAUSES; op_dox_step_o(sc); goto EVAL;
	case OP_DOX_NO_BODY:         op_dox_no_body(sc);             continue;
	case OP_DOX_PENDING_NO_BODY: op_dox_pending_no_body(sc);     goto DO_END_CLAUSES;

	case OP_DO_INIT: if (op_do_init(sc)) goto DO_END; goto EVAL; /* looping if need eval for init */

	case OP_DO:
	  if (is_null(check_do(sc)))
	    switch (optimize_op(sc->code))
	      {
 	      case OP_DOX:	    goto DOX;
 	      case OP_SAFE_DOTIMES: goto SAFE_DOTIMES;
 	      case OP_DOTIMES_P:    goto DOTIMES_P;
 	      case OP_SAFE_DO:	    goto SAFE_DO;
	      case OP_DO_NO_BODY_NA_VARS: goto DO_NO_BODY;
 	      case OP_DO_NO_VARS:   if (op_do_no_vars(sc)) goto DO_END_CLAUSES; goto BEGIN;
	      case OP_DOX_NO_BODY:  op_dox_no_body(sc); continue;
	      case OP_DOX_PENDING_NO_BODY: op_dox_pending_no_body(sc); goto DO_END_CLAUSES;
	      default:              if (op_simple_do(sc)) goto DO_END_CLAUSES; goto BEGIN;
	      }

	case OP_DO_UNCHECKED:
	  op_do_unchecked(sc);
	DO_UNCHECKED:
	  if (do_unchecked(sc)) goto EVAL;

	DO_END:
	case OP_DO_END:
	  if (op_do_end(sc)) goto EVAL;

	case OP_DO_END1:
	  if (is_true(sc, sc->value))
	    {
	      goto_t next = op_do_end_true(sc);
	      if (next == goto_start) continue;
	      if (next == goto_eval) goto EVAL;
	      goto FEED_TO;
	    }
	  else
	    {
	      goto_t next = op_do_end_false(sc);
	      if (next == goto_begin) goto BEGIN;
	      if (next == goto_do_end) goto DO_END;
	      /* fall through */
	    }

	case OP_DO_STEP:  if (op_do_step(sc))  goto DO_END; goto EVAL;
	case OP_DO_STEP2: if (op_do_step2(sc)) goto DO_END; goto EVAL;

	DO_END_CLAUSES:
	  if (do_end_clauses(sc)) continue;
	DO_END_CODE:
	  {
	    goto_t next = do_end_code(sc);
	    if (next == goto_eval) goto EVAL;
	    if (next == goto_start) continue;
	    goto FEED_TO;
	  }


	case OP_BEGIN_UNCHECKED:
	  set_current_code(sc, sc->code);
	  sc->code = T_Pair(cdr(sc->code));
	  goto BEGIN;

	case OP_BEGIN:
	  if (op_begin(sc, sc->code)) continue;
	  sc->code = T_Pair(cdr(sc->code));

	case OP_BEGIN_HOOK:
	  if (sc->begin_hook)
	    {
	      /* call_begin_hook might clobber sc->code? via s7_eval_string probably yes */
	      set_current_code(sc, sc->code);
	      if (call_begin_hook(sc))
		return(sc->F);
	    }
	case OP_BEGIN_NO_HOOK:
	  set_current_code(sc, car(sc->code)); /* better error message if unbound variable: (define (func) (let ((sig 0)) 0) (lcm sig)) (func) */
	  goto BEGIN;

	case OP_BEGIN_2_UNCHECKED:
	  push_stack_no_args(sc, OP_EVAL, caddr(sc->code));
	  sc->code = cadr(sc->code);
	  goto EVAL;

	case OP_BEGIN_AA: sc->value = fx_begin_aa(sc, sc->code); continue;
	case OP_BEGIN_NA: sc->value = fx_begin_na(sc, sc->code); continue;


	case OP_EVAL: goto EVAL;
	case OP_EVAL_STRING: op_eval_string(sc); goto EVAL;

	case OP_QUOTE: sc->value = check_quote(sc, sc->code); continue;
	case OP_QUOTE_UNCHECKED: sc->value = cadr(sc->code); continue;

	case OP_DEFINE_FUNCHECKED: define_funchecked(sc);   continue;
	case OP_DEFINE_CONSTANT1:  op_define_constant1(sc); continue;

	case OP_DEFINE_CONSTANT_UNCHECKED:
	  push_stack_no_args(sc, OP_DEFINE_CONSTANT1, cadr(sc->code));
	  goto DEFCONS;

	case OP_DEFINE_CONSTANT:
	  if (op_define_constant(sc)) continue;

	case OP_DEFINE_STAR: case OP_DEFINE:
	  check_define(sc);

	DEFCONS:
	case OP_DEFINE_STAR_UNCHECKED:
	case OP_DEFINE_UNCHECKED:
	  if (op_define_unchecked(sc)) goto TOP_NO_POP;

	case OP_DEFINE1: if (op_define1(sc)) goto APPLY;
	case OP_DEFINE_WITH_SETTER: op_define_with_setter(sc); continue;

	case OP_SET_opSq_A:     if (op_set_opsq_a(sc))     goto APPLY; continue;
	case OP_SET_opSAq_A:	if (op_set_opsaq_a(sc))    goto APPLY; continue;
	case OP_SET_opSAq_P:    if (op_set_opsaq_p(sc))    goto APPLY; goto EVAL;
	case OP_SET_opSAq_P_1:  if (op_set_opsaq_p_1(sc))  goto APPLY; continue;
	case OP_SET_opSAAq_A:	if (op_set_opsaaq_a(sc))   goto APPLY; continue;
	case OP_SET_opSAAq_P:   if (op_set_opsaaq_p(sc))   goto APPLY; goto EVAL;
	case OP_SET_opSAAq_P_1: if (op_set_opsaaq_p_1(sc)) goto APPLY; continue;

	case OP_INCREMENT_BY_1: inline_op_increment_by_1(sc); continue;
	case OP_DECREMENT_BY_1: op_decrement_by_1(sc); continue;
	case OP_INCREMENT_SS:   op_increment_ss(sc);   continue;
	case OP_INCREMENT_SA:   op_increment_sa(sc);   continue;
	case OP_INCREMENT_SAA:  op_increment_saa(sc);  continue;

	case OP_SET_S_C:        op_set_s_c(sc);  continue;
	case OP_SET_S_S:        op_set_s_s(sc);  continue;
	case OP_SET_S_A:        op_set_s_a(sc);  continue;
	case OP_SET_S_P:        op_set_s_p(sc);  goto EVAL;
	case OP_SET_CONS:       op_set_cons(sc); continue;
 	case OP_SET_SAFE:	op_set_safe(sc); continue;

	case OP_SET_FROM_SETTER: slot_set_value(sc->code, sc->value); continue; /* mv caught in splice_in_values */
	case OP_SET_FROM_LET_TEMP: op_set_from_let_temp(sc); continue;

	case OP_SET2:
	  switch (op_set2(sc)) /* imp */
	    {
	    case goto_eval:       goto EVAL;
	    case goto_top_no_pop: goto TOP_NO_POP;
	    case goto_start:      continue;
	    case goto_apply:      goto APPLY;
	    default:              goto EVAL_ARGS; /* goto_eval_args in funcs called by op_set2, unopt */
	    }

	case OP_SET: check_set(sc);
	case OP_SET_UNCHECKED:
	SET_UNCHECKED:
	  if (is_pair(cadr(sc->code)))             /* has setter */
	    switch (set_implicit(sc))
	      {
	      case goto_top_no_pop: goto TOP_NO_POP;
	      case goto_start:      continue;
	      case goto_apply:      goto APPLY;
	      case goto_eval_args_pair: goto EVAL_ARGS_PAIR;
	      default:              goto EVAL_ARGS; /* very common, op_unopt at this point */
	      }
	case OP_SET_NORMAL: if (op_set_normal(sc)) goto EVAL;
	case OP_SET1:       if (op_set1(sc)) continue; goto APPLY;

	case OP_SET_WITH_LET_1: if (op_set_with_let_1(sc)) goto TOP_NO_POP; goto SET_WITH_LET;
	case OP_SET_WITH_LET_2: if (op_set_with_let_2(sc)) continue;
	SET_WITH_LET:
	  activate_with_let(sc, sc->value);  /* this activates sc->value, so the set! will happen in that environment */
	  if (is_pair(cadr(sc->code)))
	    switch (set_implicit(sc))  /* imp misc */
	      {
	      case goto_top_no_pop: goto TOP_NO_POP;
	      case goto_start:      continue;
	      case goto_apply:      goto APPLY;
	      case goto_eval_args_pair: goto EVAL_ARGS_PAIR;
	      default:              goto EVAL_ARGS; /* unopt */
	      }
	  set_with_let_error_nr(sc);

	case OP_IF:           op_if(sc);           goto EVAL;
	case OP_IF_UNCHECKED: op_if_unchecked(sc); goto EVAL;
	case OP_IF1:	      if (op_if1(sc)) goto EVAL; continue;

	  #define if_a_p(sc) if (is_true(sc, fx_call(sc, cdr(sc->code))))
	  #define if_not_a_p(sc) if (is_false(sc, fx_call(sc, opt3_pair(sc->code)))) /* cdadr(sc->code) */

	case OP_IF_A_C_C:     sc->value = (is_true(sc, fx_call(sc, cdr(sc->code)))) ? opt1_con(sc->code) : opt2_con(sc->code); continue;
	case OP_IF_A_A:       sc->value = (is_true(sc, fx_call(sc, cdr(sc->code)))) ? fx_call(sc, opt1_pair(sc->code)) : sc->unspecified; continue;
	case OP_IF_S_A_A:     sc->value = (is_true(sc, lookup(sc, cadr(sc->code)))) ? fx_call(sc, opt1_pair(sc->code)) : fx_call(sc, opt2_pair(sc->code)); continue;
	case OP_IF_A_A_A:     sc->value = (is_true(sc, fx_call(sc, cdr(sc->code)))) ? fx_call(sc, opt1_pair(sc->code)) : fx_call(sc, opt2_pair(sc->code)); continue;
	case OP_IF_A_A_P:     if_a_p(sc) {sc->value = fx_call(sc, opt1_pair(sc->code)); continue;} sc->code = opt2_any(sc->code); goto EVAL;
	case OP_IF_A_P_A:     if_a_p(sc) {sc->code = opt1_any(sc->code); goto EVAL;} sc->value = fx_call(sc, opt2_pair(sc->code)); continue;
	case OP_IF_NOT_A_A:   sc->value = (is_false(sc, fx_call(sc, opt1_pair(sc->code)))) ? fx_call(sc, opt2_pair(sc->code)) : sc->unspecified; continue;
	case OP_IF_NOT_A_A_A: sc->value = (is_false(sc, fx_call(sc, opt1_pair(sc->code)))) ? fx_call(sc, opt2_pair(sc->code)) : fx_call(sc, opt3_pair(sc->code)); continue;
	case OP_IF_AND2_S_A:  sc->value = fx_if_and2_s_a(sc, sc->code); continue;

	  #define call_bfunc(Sc, Expr) ((s7_bfunc)opt3_any(cdr(Sc->code)))(Sc, Expr)
	case OP_IF_B_A:   sc->value = (call_bfunc(sc, cadr(sc->code))) ? fx_call(sc, opt1_pair(sc->code)) : sc->unspecified; continue;
	case OP_IF_B_A_P: if (call_bfunc(sc, cadr(sc->code))) {sc->value = fx_call(sc, opt1_pair(sc->code)); continue;} sc->code = opt2_any(sc->code); goto EVAL;
	case OP_IF_B_P_A: if (call_bfunc(sc, cadr(sc->code))) {sc->code = opt1_any(sc->code); goto EVAL;} sc->value = fx_call(sc, opt2_pair(sc->code)); continue;
	case OP_IF_B_P_P: if (call_bfunc(sc, cadr(sc->code))) {sc->code = opt1_any(sc->code); goto EVAL;} sc->code = opt2_any(sc->code); goto EVAL;

	  #define if_s_p(sc) if (is_true(sc, lookup(sc, cadr(sc->code))))
	  #define if_not_s_p(sc) if (is_false(sc, lookup(sc, opt1_sym(cdr(sc->code))))) /* cadadr(sc->code) */

	case OP_IF_S_P:   if_s_p(sc) {sc->code = opt1_any(sc->code); goto EVAL;} sc->value = sc->unspecified; continue;
	case OP_IF_S_R:   if_s_p(sc) {sc->value = sc->unspecified; continue;} sc->code = opt1_any(sc->code); goto EVAL;
	case OP_IF_S_P_P: if_s_p(sc) {sc->code = opt1_any(sc->code); goto EVAL;} sc->code = opt2_any(sc->code); goto EVAL;
	case OP_IF_S_N:   if_not_s_p(sc) {sc->code = opt1_any(sc->code); goto EVAL;} sc->value = sc->unspecified; continue;
	case OP_IF_S_N_N: if_not_s_p(sc) {sc->code = opt1_any(sc->code); goto EVAL;} sc->code = opt2_any(sc->code); goto EVAL;
	case OP_IF_S_P_A: if_s_p(sc) {sc->code = opt1_any(sc->code); goto EVAL;} sc->value = fx_call(sc, opt2_pair(sc->code)); continue;
	case OP_IF_S_A_P: if_s_p(sc) {sc->value = fx_call(sc, opt1_pair(sc->code)); continue;} sc->code = opt2_any(sc->code); goto EVAL;

	case OP_IF_A_P:   if_a_p(sc) {sc->code = opt1_any(sc->code); goto EVAL;} sc->value = sc->unspecified; continue;
	case OP_IF_A_R:   if_a_p(sc) {sc->value = sc->unspecified; continue;} sc->code = opt1_any(sc->code); goto EVAL;
	case OP_IF_A_P_P: if_a_p(sc) {sc->code = opt1_any(sc->code); goto EVAL;} sc->code = opt2_any(sc->code); goto EVAL;
	case OP_IF_A_N:   if_not_a_p(sc) {sc->code = opt1_any(sc->code); goto EVAL;} sc->value = sc->unspecified; continue;
	case OP_IF_A_N_N: if_not_a_p(sc) {sc->code = opt1_any(sc->code); goto EVAL;} sc->code = opt2_any(sc->code); goto EVAL;

	case OP_IF_B_P:   if (call_bfunc(sc, cadr(sc->code))) {sc->code = opt1_any(sc->code); goto EVAL;} sc->value = sc->unspecified; continue;
	case OP_IF_B_R:   if (call_bfunc(sc, cadr(sc->code))) {sc->value = sc->unspecified; continue;} sc->code = opt1_any(sc->code); goto EVAL;
	case OP_IF_B_N_N: if (call_bfunc(sc, car(opt3_pair(sc->code)))) {sc->code = opt2_any(sc->code); goto EVAL;} sc->code = opt1_any(sc->code); goto EVAL;

	  #define if_is_type_s_p(sc) if (gen_type_match(sc, lookup(sc, opt2_sym(cdr(sc->code))), opt3_byte(cdr(sc->code))))
	  #define if_is_not_type_s_p(sc) if (!gen_type_match(sc, lookup(sc, opt2_sym(cdr(sc->code))), opt3_byte(cdr(sc->code))))

	case OP_IF_IS_TYPE_S_P:   if_is_type_s_p(sc) {sc->code = opt1_any(sc->code); goto EVAL;} sc->value = sc->unspecified; continue;
	case OP_IF_IS_TYPE_S_R:   if_is_type_s_p(sc) {sc->value = sc->unspecified; continue;} sc->code = opt1_any(sc->code); goto EVAL;
	case OP_IF_IS_TYPE_S_P_P: if_is_type_s_p(sc) {sc->code = opt1_any(sc->code); goto EVAL;} sc->code = opt2_any(sc->code); goto EVAL;
	case OP_IF_IS_TYPE_S_N:   if_is_not_type_s_p(sc) {sc->code = opt1_any(sc->code); goto EVAL;} sc->value = sc->unspecified; continue;
	case OP_IF_IS_TYPE_S_N_N: if_is_not_type_s_p(sc) {sc->code = opt1_any(sc->code); goto EVAL;} sc->code = opt2_any(sc->code); goto EVAL;
	case OP_IF_IS_TYPE_S_A_A: if_is_type_s_p(sc) sc->value = fx_call(sc, opt1_pair(sc->code)); else sc->value = fx_call(sc, opt2_pair(sc->code)); continue;
	case OP_IF_IS_TYPE_S_P_A: if_is_type_s_p(sc) {sc->code = opt1_any(sc->code); goto EVAL;} sc->value = fx_call(sc, opt2_pair(sc->code)); continue;
	case OP_IF_IS_TYPE_S_A_P: if_is_type_s_p(sc) {sc->value = fx_call(sc, opt1_pair(sc->code)); continue;} sc->code = opt2_any(sc->code); goto EVAL;

	  #define if_opsq_p(sc) set_car(sc->t1_1, lookup(sc, opt2_sym(cdr(sc->code)))); if (is_true(sc, fn_proc(cadr(sc->code))(sc, sc->t1_1)))
	  #define if_not_opsq_p(sc) set_car(sc->t1_1, lookup(sc, opt2_sym(cdr(sc->code)))); if (is_false(sc, fn_proc(opt1_pair(cdr(sc->code)))(sc, sc->t1_1))) /* cadadr */

	case OP_IF_opSq_P:   if_opsq_p(sc) {sc->code = opt1_any(sc->code); goto EVAL;} sc->value = sc->unspecified; continue;
	case OP_IF_opSq_R:   if_opsq_p(sc) {sc->value = sc->unspecified; continue;} sc->code = opt1_any(sc->code); goto EVAL;
	case OP_IF_opSq_P_P: if_opsq_p(sc) {sc->code = opt1_any(sc->code); goto EVAL;} sc->code = opt2_any(sc->code); goto EVAL;
	case OP_IF_opSq_N:   if_not_opsq_p(sc) {sc->code = opt1_any(sc->code); goto EVAL;} sc->value = sc->unspecified; continue;
	case OP_IF_opSq_N_N: if_not_opsq_p(sc) {sc->code = opt1_any(sc->code); goto EVAL;} sc->code = opt2_any(sc->code); goto EVAL;

	  #define if_and2_p(sc) if ((is_true(sc, fx_call(sc, opt2_pair(cdr(sc->code))))) && (is_true(sc, fx_call(sc, opt3_pair(cdr(sc->code))))))
	  #define if_not_and2_p(sc) if ((is_false(sc, fx_call(sc, opt2_pair(cdr(sc->code))))) || (is_false(sc, fx_call(sc, opt3_pair(cdr(sc->code))))))

	case OP_IF_AND2_P:   if_and2_p(sc) {sc->code = opt1_any(sc->code); goto EVAL;} sc->value = sc->unspecified; continue;
	case OP_IF_AND2_R:   if_and2_p(sc) {sc->value = sc->unspecified; continue;} sc->code = opt1_any(sc->code); goto EVAL;
	case OP_IF_AND2_P_P: if_and2_p(sc) {sc->code = opt1_any(sc->code); goto EVAL;} sc->code = opt2_any(sc->code); goto EVAL;
	case OP_IF_AND2_N:   if_not_and2_p(sc) {sc->code = opt1_any(sc->code); goto EVAL;} sc->value = sc->unspecified; continue;
	case OP_IF_AND2_N_N: if_not_and2_p(sc) {sc->code = opt1_any(sc->code); goto EVAL;} sc->code = opt2_any(sc->code); goto EVAL;

	  #define if_or2_p(sc) if ((is_true(sc, fx_call(sc, opt2_pair(cdr(sc->code))))) || (is_true(sc, fx_call(sc, opt3_pair(cdr(sc->code))))))
	  #define if_not_or2_p(sc) if ((is_false(sc, fx_call(sc, opt2_pair(cdr(sc->code))))) && (is_false(sc, fx_call(sc, opt3_pair(cdr(sc->code))))))

	case OP_IF_OR2_P:   if_or2_p(sc) {sc->code = opt1_any(sc->code); goto EVAL;} sc->value = sc->unspecified; continue;
	case OP_IF_OR2_R:   if_or2_p(sc) {sc->value = sc->unspecified; continue;} sc->code = opt1_any(sc->code); goto EVAL;
	case OP_IF_OR2_P_P: if_or2_p(sc) {sc->code = opt1_any(sc->code); goto EVAL;} sc->code = opt2_any(sc->code); goto EVAL;
	case OP_IF_OR2_N:   if_not_or2_p(sc) {sc->code = opt1_any(sc->code); goto EVAL;} sc->value = sc->unspecified; continue;
	case OP_IF_OR2_N_N: if_not_or2_p(sc) {sc->code = opt1_any(sc->code); goto EVAL;} sc->code = opt2_any(sc->code); goto EVAL;

	  #define if_and3_p(sc) if ((is_true(sc, fx_call(sc, opt2_pair(cdr(sc->code))))) && \
                                       (is_true(sc, fx_call(sc, opt3_pair(cdr(sc->code))))) && (is_true(sc, fx_call(sc, opt1_pair(cdr(sc->code))))))
	  #define if_not_and3_p(sc) if ((is_false(sc, fx_call(sc, opt2_pair(cdr(sc->code))))) || \
                                          (is_false(sc, fx_call(sc, opt3_pair(cdr(sc->code))))) || (is_false(sc, fx_call(sc, opt1_pair(cdr(sc->code))))))

	case OP_IF_AND3_P:   if_and3_p(sc) {sc->code = opt1_any(sc->code); goto EVAL;} sc->value = sc->unspecified; continue;
	case OP_IF_AND3_R:   if_and3_p(sc) {sc->value = sc->unspecified; continue;} sc->code = opt1_any(sc->code); goto EVAL;
	case OP_IF_AND3_P_P: if_and3_p(sc) {sc->code = opt1_any(sc->code); goto EVAL;} sc->code = opt2_any(sc->code); goto EVAL;
	case OP_IF_AND3_N:   if_not_and3_p(sc) {sc->code = opt1_any(sc->code); goto EVAL;} sc->value = sc->unspecified; continue;
	case OP_IF_AND3_N_N: if_not_and3_p(sc) {sc->code = opt1_any(sc->code); goto EVAL;} sc->code = opt2_any(sc->code); goto EVAL;

	    #define if_p_push(op) do {push_stack_no_args(sc, op, opt2_any(cdr(sc->code)));  sc->code = opt3_any(cdr(sc->code));} while (0)
	case OP_IF_P_P:      if_p_push(OP_IF_PP); goto EVAL;
	case OP_IF_P_N:      if_p_push(OP_IF_PN); goto EVAL;
	case OP_IF_P_P_P:    check_stack_size(sc); if_p_push(OP_IF_PPP); goto EVAL;
	case OP_IF_P_R:      if_p_push(OP_IF_PR); goto EVAL;
	case OP_IF_P_N_N:    if_p_push(OP_IF_PRR); goto EVAL;

	    #define if_bp_push(op) do {push_stack_no_args(sc, op, opt2_any(cdr(sc->code)));  sc->code = opt3_pair(cdr(sc->code));} while (0)
	case OP_IF_ANDP_P:   if_bp_push(OP_IF_PP);  goto AND_P;
	case OP_IF_ANDP_R:   if_bp_push(OP_IF_PR);  goto AND_P;
	case OP_IF_ANDP_P_P: if_bp_push(OP_IF_PPP); goto AND_P;
	case OP_IF_ANDP_N:   if_bp_push(OP_IF_PR);  goto AND_P;
	case OP_IF_ANDP_N_N: if_bp_push(OP_IF_PRR); goto AND_P;

	case OP_IF_ORP_P:    if_bp_push(OP_IF_PP);  goto OR_P;
	case OP_IF_ORP_R:    if_bp_push(OP_IF_PR);  goto OR_P;
	case OP_IF_ORP_P_P:  if_bp_push(OP_IF_PPP); goto OR_P;
	case OP_IF_ORP_N:    if_bp_push(OP_IF_PR);  goto OR_P;
	case OP_IF_ORP_N_N:  if_bp_push(OP_IF_PRR); goto OR_P;

	case OP_IF_PP:       if (sc->value != sc->F) goto EVAL; sc->value = sc->unspecified; continue;
	case OP_IF_PN:
	case OP_IF_PR:       if (sc->value == sc->F) goto EVAL; sc->value = sc->unspecified; continue;
	case OP_IF_PPP:      sc->code = (sc->value != sc->F) ? car(sc->code) : cadr(sc->code); goto EVAL;
	case OP_IF_PRR:      sc->code = (sc->value == sc->F) ? car(sc->code) : cadr(sc->code); goto EVAL;

	case OP_WHEN:        check_when(sc);                   goto EVAL;
	case OP_WHEN_S:      if (op_when_s(sc)) continue;      goto EVAL;
	case OP_WHEN_A:      if (op_when_a(sc)) continue;      goto EVAL;
        case OP_WHEN_P:      op_when_p(sc);                    goto EVAL;
	case OP_WHEN_AND_2A: if (op_when_and_2a(sc)) continue; goto EVAL;
	case OP_WHEN_AND_3A: if (op_when_and_3a(sc)) continue; goto EVAL;
	case OP_WHEN_AND_AP: if (op_when_and_ap(sc)) continue; goto EVAL;
	case OP_WHEN_PP:     if (op_when_pp(sc)) continue;     goto EVAL;

	case OP_UNLESS:      check_unless(sc);                 goto EVAL;
	case OP_UNLESS_S:    if (op_unless_s(sc)) continue;    goto EVAL;
	case OP_UNLESS_A:    if (op_unless_a(sc)) continue;    goto EVAL;
        case OP_UNLESS_P:    op_unless_p(sc);                  goto EVAL;
	case OP_UNLESS_PP:   if (op_unless_pp(sc)) continue;   goto EVAL;


	case OP_COND_FEED:   if (op_cond_feed(sc)) goto EVAL; /* else fall through */
	case OP_COND_FEED_1: if (is_true(sc, sc->value)) {op_cond_feed_1(sc); goto EVAL;} sc->value = sc->unspecified; continue;

	case OP_COND:           check_cond(sc);
	case OP_COND_UNCHECKED: if (op_cond_unchecked(sc)) goto EVAL;
	case OP_COND1:          if (op_cond1(sc)) goto TOP_NO_POP; /* else fall through */
	FEED_TO:
	  if (feed_to(sc)) goto APPLY;
	  goto EVAL;
	case OP_FEED_TO_1:       sc->code = sc->value; goto APPLY;   /* sc->args saved in feed_to via push_stack */

	case OP_COND_SIMPLE:     if (op_cond_simple(sc)) goto EVAL;
	case OP_COND1_SIMPLE:    if (op_cond1_simple(sc)) goto TOP_NO_POP; goto BEGIN;
	case OP_COND_SIMPLE_O:   if (op_cond_simple_o(sc)) goto EVAL;
	case OP_COND1_SIMPLE_O:  if (op_cond1_simple_o(sc)) continue;  goto EVAL;

	case OP_COND_NA_NA:      sc->value = fx_cond_na_na(sc, sc->code); continue;
	case OP_COND_NA_NP:      if (op_cond_na_np(sc)) continue;   goto EVAL;
	case OP_COND_NA_NP_1:    if (op_cond_na_np_1(sc)) continue; goto EVAL;
	case OP_COND_NA_NP_O:    if (inline_op_cond_na_np_o(sc)) continue; goto EVAL;
	case OP_COND_NA_2E:      if (op_cond_na_2e(sc)) continue; goto EVAL;
	case OP_COND_NA_3E:      if (op_cond_na_3e(sc)) continue; goto EVAL;


	case OP_AND:
	  if (check_and(sc, sc->code)) continue;
	case OP_AND_P:
	  sc->code = cdr(sc->code);
	AND_P:                        /* this code (and OR_P below) is ugly, but the pretty version (procedurized) is much slower */
	  if (has_fx(sc->code))       /* all fx_proc's are set via fx_choose which can return nil, but it is not cleared when type is */
	    {                         /*   so, if (fx_proc(sc->code)) here and in OR_P is not safe */
	      sc->value = fx_call(sc, sc->code);
	      if (is_false(sc, sc->value)) continue;
	      sc->code = cdr(sc->code);
	      if (is_null(sc->code)) continue;  /* this order of checks appears to be faster than any of the alternatives */
	      goto AND_P;
	    }
	  if (is_pair(cdr(sc->code)))  /* apparently exactly as fast as is_not_null */
	    push_stack_no_args(sc, OP_AND_P1, cdr(sc->code));
	  sc->code = car(sc->code);
	  goto EVAL;

	case OP_AND_P1:
	  if ((is_false(sc, sc->value)) ||
	      (is_null(sc->code)))
	    continue;
	  goto AND_P;

	case OP_AND_AP:      if (op_and_ap(sc)) continue; goto EVAL;
	case OP_AND_2A:      sc->value = fx_and_2a(sc, sc->code); continue;
	case OP_AND_3A:      sc->value = fx_and_3a(sc, sc->code); continue;
	case OP_AND_N:       sc->value = fx_and_n(sc, sc->code); continue;
	case OP_AND_S_2:     sc->value = fx_and_s_2(sc, sc->code); continue;
	case OP_AND_PAIR_P:  if (op_and_pair_p(sc)) continue; goto EVAL;
	case OP_AND_SAFE_P1: op_and_safe_p1(sc); goto EVAL;
	case OP_AND_SAFE_P2: if (op_and_safe_p2(sc)) continue; goto EVAL;
	case OP_AND_SAFE_P3: if (op_and_safe_p3(sc)) continue; goto EVAL;
	case OP_AND_SAFE_P_REST: if (is_true(sc, sc->value)) sc->value = fx_and_n(sc, sc->code); continue;


	case OP_OR:
	  if (check_or(sc, sc->code)) continue;
	case OP_OR_P:
	  sc->code = cdr(sc->code);
	OR_P:
	  if (has_fx(sc->code))
	    {
	      sc->value = fx_call(sc, sc->code);
	      if (is_true(sc, sc->value)) continue;
	      sc->code = cdr(sc->code);
	      if (is_null(sc->code)) continue;
	      goto OR_P;
	    }
	  if (is_pair(cdr(sc->code)))
	    push_stack_no_args(sc, OP_OR_P1, cdr(sc->code)); /* might need to check stack size here */
	  sc->code = car(sc->code);
	  goto EVAL;

	case OP_OR_P1:
	  if ((is_true(sc, sc->value)) ||
	      (is_null(sc->code)))
	    continue;
	  goto OR_P;

	case OP_OR_AP:       if (op_or_ap(sc)) continue; goto EVAL;
	case OP_OR_2A:       sc->value = fx_or_2a(sc, sc->code);       continue;
	case OP_OR_S_2:      sc->value = fx_or_s_2(sc, sc->code);      continue;
	case OP_OR_S_TYPE_2: sc->value = fx_or_s_type_2(sc, sc->code); continue;
	case OP_OR_3A:       sc->value = fx_or_3a(sc, sc->code);       continue;
	case OP_OR_N:        sc->value = fx_or_n(sc, sc->code);        continue;


	case OP_NAMED_LET_NO_VARS: op_named_let_no_vars(sc);   goto BEGIN;
	case OP_NAMED_LET:	   if (op_named_let(sc))       goto BEGIN; goto EVAL;
	case OP_NAMED_LET_A:       op_named_let_a(sc);         goto BEGIN;
	case OP_NAMED_LET_AA:      op_named_let_aa(sc);        goto BEGIN;
	case OP_NAMED_LET_NA:      op_named_let_na(sc);        goto BEGIN;

	case OP_LET: 	           if (op_let(sc))             goto BEGIN; goto EVAL;
	case OP_LET_UNCHECKED:	   if (op_let_unchecked(sc))   goto BEGIN; goto EVAL;
	case OP_LET1:	           if (op_let_1(sc))           goto BEGIN; goto EVAL;
	case OP_LET_NO_VARS: 	   op_let_no_vars(sc);	       goto BEGIN;

	case OP_LET_A_A_OLD:       op_let_a_a_old(sc);         continue;
	case OP_LET_A_A_NEW:       op_let_a_a_new(sc);         continue;
	case OP_LET_A_NA_OLD:      op_let_a_na_old(sc);        continue;
	case OP_LET_A_NA_NEW:      op_let_a_na_new(sc);        continue;
	case OP_LET_NA_OLD: 	   op_let_na_old(sc);	       goto BEGIN;
	case OP_LET_NA_NEW: 	   inline_op_let_na_new(sc);   goto BEGIN;
	case OP_LET_2A_OLD: 	   op_let_2a_old(sc);	       goto EVAL;
	case OP_LET_2A_NEW: 	   op_let_2a_new(sc);	       goto EVAL;
	case OP_LET_3A_OLD: 	   op_let_3a_old(sc);	       goto EVAL;
	case OP_LET_3A_NEW: 	   op_let_3a_new(sc);	       goto EVAL;
	case OP_LET_ONE_OLD:	   op_let_one_old(sc);	       goto EVAL;
	case OP_LET_ONE_NEW:	   op_let_one_new(sc);	       goto EVAL;
	case OP_LET_ONE_P_OLD: 	   op_let_one_p_old(sc);       goto EVAL;
	case OP_LET_ONE_P_NEW: 	   op_let_one_p_new(sc);       goto EVAL;

	case OP_LET_A_OLD:         op_let_a_old(sc);        sc->code = cdr(sc->code);  goto BEGIN;
	case OP_LET_A_NEW:         inline_op_let_a_new(sc); sc->code = cdr(sc->code);  goto BEGIN;
	case OP_LET_A_OLD_2:       inline_op_let_a_old(sc); push_stack_no_args(sc, OP_EVAL, caddr(sc->code)); sc->code = cadr(sc->code); goto EVAL;
	case OP_LET_A_NEW_2:       inline_op_let_a_new(sc); push_stack_no_args(sc, OP_EVAL, caddr(sc->code)); sc->code = cadr(sc->code); goto EVAL;
	  /* it is slower here to check if has_fx and use fx_call */
	case OP_LET_A_P_OLD:       inline_op_let_a_old(sc); sc->code = cadr(sc->code); goto EVAL;
	case OP_LET_A_P_NEW:       inline_op_let_a_new(sc); sc->code = cadr(sc->code); goto EVAL;
	case OP_LET_ONE_OLD_1:     op_let_one_old_1(sc);    goto BEGIN;
	case OP_LET_ONE_P_OLD_1:   op_let_one_p_old_1(sc);  goto EVAL;
	case OP_LET_ONE_NEW_1:	   set_curlet(sc, inline_make_let_with_slot(sc, sc->curlet, opt2_sym(sc->code), sc->value)); goto BEGIN;
	case OP_LET_ONE_P_NEW_1:   set_curlet(sc, inline_make_let_with_slot(sc, sc->curlet, opt2_sym(sc->code), sc->value)); sc->code = car(sc->code); goto EVAL;
	case OP_LET_opaSSq_OLD:    op_let_opassq_old(sc);   goto BEGIN;
	case OP_LET_opaSSq_NEW:    op_let_opassq_new(sc);   goto BEGIN;

	case OP_LET_STAR_NA:       op_let_star_na(sc);     goto BEGIN;
	case OP_LET_STAR_NA_A:     op_let_star_na_a(sc);   continue;

	case OP_NAMED_LET_STAR:    op_named_let_star(sc);  goto EVAL;
	case OP_LET_STAR2:         op_let_star2(sc);       goto EVAL;
	case OP_LET_STAR:          if (check_let_star(sc)) goto EVAL; goto BEGIN;
	case OP_LET_STAR1:         if (op_let_star1(sc))   goto EVAL; goto BEGIN;
	case OP_LET_STAR_SHADOWED: if (op_let_star_shadowed(sc)) goto EVAL; goto BEGIN;

	case OP_LETREC:            check_letrec(sc, true);
	case OP_LETREC_UNCHECKED:  if (op_letrec_unchecked(sc)) goto EVAL; goto BEGIN;
	case OP_LETREC1:           if (op_letrec1(sc)) goto EVAL; goto BEGIN;

	case OP_LETREC_STAR:           check_letrec(sc, false);
	case OP_LETREC_STAR_UNCHECKED: if (op_letrec_star_unchecked(sc)) goto EVAL; goto BEGIN;
	case OP_LETREC_STAR1:          if (op_letrec_star1(sc)) goto EVAL; goto BEGIN;


	case OP_LET_TEMPORARILY:    check_let_temporarily(sc);
	case OP_LET_TEMP_UNCHECKED: op_let_temp_unchecked(sc); goto LET_TEMP_INIT1;

	case OP_LET_TEMP_INIT1:
	  op_let_temp_init1_1(sc);
	LET_TEMP_INIT1:
	  if (op_let_temp_init1(sc)) goto EVAL;
	case OP_LET_TEMP_INIT2:
	  switch (op_let_temp_init2(sc)) /* let misc obj */
	    {
	    case goto_begin:         goto BEGIN;
	    case goto_eval:          goto EVAL;
	    case goto_set_unchecked: goto SET_UNCHECKED;
	    case fall_through:
	    default:                 break;
	    }

	case OP_LET_TEMP_DONE:
	  sc->code = sc->value;
	  push_stack(sc, OP_GC_PROTECT, sc->args, sc->value);  /* save let-temp body val as sc->code */
	case OP_LET_TEMP_DONE1:
	  if (op_let_temp_done1(sc)) continue;
	  goto SET_UNCHECKED;

	case OP_LET_TEMP_S7:               if (op_let_temp_s7(sc))          goto BEGIN; sc->value = sc->nil; continue;
	case OP_LET_TEMP_S7_OPENLETS:      if (op_let_temp_s7_openlets(sc)) goto BEGIN; sc->value = sc->nil; continue;
	case OP_LET_TEMP_NA:               if (op_let_temp_na(sc))          goto BEGIN; sc->value = sc->nil; continue;
	case OP_LET_TEMP_A:                if (op_let_temp_a(sc))           goto BEGIN; sc->value = sc->nil; continue;
	case OP_LET_TEMP_SETTER:           if (op_let_temp_setter(sc))      goto BEGIN; sc->value = sc->nil; continue;
	case OP_LET_TEMP_A_A:              sc->value = fx_let_temp_a_a(sc, sc->code); continue;

	case OP_LET_TEMP_UNWIND:           op_let_temp_unwind(sc);           continue;
	case OP_LET_TEMP_S7_UNWIND:        op_let_temp_s7_unwind(sc);        continue;
	case OP_LET_TEMP_S7_OPENLETS_UNWIND: op_let_temp_s7_openlets_unwind(sc); continue;
	case OP_LET_TEMP_SETTER_UNWIND:    op_let_temp_setter_unwind(sc);    continue;


	case OP_EVAL_MACRO:    op_eval_macro(sc);                  goto EVAL;
	case OP_EVAL_MACRO_MV: if (op_eval_macro_mv(sc)) continue; goto EVAL;
	case OP_EXPANSION:     op_finish_expansion(sc);            continue;

	case OP_DEFINE_BACRO:     case OP_DEFINE_BACRO_STAR:
	case OP_DEFINE_EXPANSION: case OP_DEFINE_EXPANSION_STAR:
	case OP_DEFINE_MACRO:     case OP_DEFINE_MACRO_STAR:
	  op_define_macro(sc);
	  continue;

	case OP_MACRO: case OP_BACRO: case OP_MACRO_STAR: case OP_BACRO_STAR:
	  op_macro(sc);
	  continue;

	case OP_LAMBDA:                sc->value = op_lambda(sc, sc->code);           continue;
	case OP_LAMBDA_UNCHECKED:      sc->value = op_lambda_unchecked(sc, sc->code); continue;
	case OP_LAMBDA_STAR:           op_lambda_star(sc);                            continue;
	case OP_LAMBDA_STAR_UNCHECKED: op_lambda_star_unchecked(sc);                  continue;


	case OP_CASE:                     /* car(sc->code) is the selector */
	  /* selector A, key type: E=eq (symbol/char), I=integer, G=any, S=single keys and single bodies */
	  if (check_case(sc)) goto EVAL; else goto G_G;  /* selector is a symbol or constant, stupid "else" to shut up the compiler */

	case OP_CASE_A_G_G: sc->value = fx_call(sc, cdr(sc->code));
	G_G: case OP_CASE_G_G: if (op_case_g_g(sc)) goto TOP_NO_POP; goto FEED_TO;
	case OP_CASE_A_E_S: sc->value = fx_call(sc, cdr(sc->code));
	case OP_CASE_E_S:   op_case_e_s(sc); goto EVAL;
	case OP_CASE_P_I_S: push_stack_no_args_direct(sc, OP_CASE_I_S); sc->code = cadr(sc->code); goto EVAL;
	case OP_CASE_A_I_S: sc->value = fx_call(sc, cdr(sc->code));
	case OP_CASE_I_S:   if (op_case_i_s(sc)) continue; goto EVAL;
	case OP_CASE_A_G_S: sc->value = fx_call(sc, cdr(sc->code)); /* this almost never happens? */
	case OP_CASE_G_S:   op_case_g_s(sc); goto EVAL;

	case OP_CASE_A_E_G: sc->value = fx_call(sc, cdr(sc->code));
	case OP_CASE_E_G:   if (op_case_e_g_1(sc, sc->value, is_simple(sc->value))) goto TOP_NO_POP; goto FEED_TO;
	case OP_CASE_A_S_G:  /* splitting this case out matters in lint */
	  sc->value = fx_call(sc, cdr(sc->code));
	  if (op_case_e_g_1(sc, sc->value, is_case_key(sc->value))) goto TOP_NO_POP; else goto FEED_TO;

	case OP_CASE_P_G_G: push_stack_no_args_direct(sc, OP_CASE_G_G); sc->code = cadr(sc->code); goto EVAL;
	case OP_CASE_P_E_S: push_stack_no_args_direct(sc, OP_CASE_E_S); sc->code = cadr(sc->code); goto EVAL;
	case OP_CASE_P_G_S: push_stack_no_args_direct(sc, OP_CASE_G_S); sc->code = cadr(sc->code); goto EVAL;
	case OP_CASE_P_E_G: push_stack_no_args_direct(sc, OP_CASE_E_G); sc->code = cadr(sc->code); goto EVAL;
	case OP_CASE_A_I_S_A: sc->value = fx_case_a_i_s_a(sc, sc->code); continue;
	case OP_CASE_A_E_S_A: sc->value = fx_case_a_e_s_a(sc, sc->code); continue;
	case OP_CASE_A_G_S_A: sc->value = fx_case_a_g_s_a(sc, sc->code); continue;
	case OP_CASE_A_S_G_A: sc->value = fx_case_a_s_g_a(sc, sc->code); continue;


	case OP_ERROR_QUIT:
	  if (sc->stack_end <= sc->stack_start) stack_reset(sc);  /* sets stack_end to stack_start, then pushes op_eval_done, (can <= be <?) */
	  return(sc->F);

	case OP_ERROR_HOOK_QUIT:
	  op_error_hook_quit(sc);

	case OP_EVAL_DONE:
	  return(sc->F);

	case OP_SPLICE_VALUES:         /* if splice_in_values hits eval_done, it needs to continue the splice after returning, so we get here */
	  sc->value = splice_in_values(sc, sc->args);
	  continue;

	case OP_GC_PROTECT: case OP_BARRIER: case OP_NO_VALUES:
	case OP_CATCH_ALL: case OP_CATCH: case OP_CATCH_1: case OP_CATCH_2:
	  if (SHOW_EVAL_OPS) fprintf(stderr, "  flush %s\n", op_names[sc->cur_op]);
	  continue;

	case OP_GET_OUTPUT_STRING:      op_get_output_string(sc); /* from call-with-output-string|with-output-to-string; return the port string directly *//* fall through */
	case OP_UNWIND_OUTPUT:          op_unwind_output(sc);                          continue;
	case OP_UNWIND_INPUT:           op_unwind_input(sc);                           continue;
	case OP_DYNAMIC_UNWIND:         dynamic_unwind(sc, sc->code, sc->args);        continue;
	case OP_PROFILE_IN:             g_profile_in(sc, set_plist_2(sc, cadr(sc->code), sc->curlet)); continue;
	case OP_DYNAMIC_UNWIND_PROFILE: g_profile_out(sc, set_plist_1(sc, sc->args));  continue;
	case OP_DYNAMIC_WIND:           if (op_dynamic_wind(sc)) goto APPLY;           continue;
	case OP_DEACTIVATE_GOTO:        call_exit_active(sc->args) = false;            continue; /* deactivate the exiter */

	case OP_WITH_LET_S:             sc->value = fx_with_let_s(sc, sc->code); continue;
	case OP_WITH_LET:               if (!check_with_let(sc)) continue;
	case OP_WITH_LET_UNCHECKED:     if (op_with_let_unchecked(sc)) goto EVAL;
	case OP_WITH_LET1:              if (sc->value != sc->curlet) activate_with_let(sc, sc->value); goto BEGIN;

	case OP_WITH_BAFFLE:            check_with_baffle(sc);
	case OP_WITH_BAFFLE_UNCHECKED:  if (op_with_baffle_unchecked(sc)) continue; goto BEGIN;


	case OP_READ_INTERNAL:             op_read_internal(sc); continue;
	case OP_READ_DONE:                 op_read_done(sc);     continue;
	case OP_LOAD_RETURN_IF_EOF:        if (op_load_return_if_eof(sc)) goto EVAL; return(sc->F);
	case OP_LOAD_CLOSE_AND_POP_IF_EOF: if (op_load_close_and_pop_if_eof(sc)) goto EVAL; continue;

	POP_READ_LIST:
	  if (pop_read_list(sc)) goto READ_NEXT;

	READ_LIST:
	case OP_READ_LIST:       /* sc->args is sc->nil at first */
	  sc->args = cons(sc, sc->value, sc->args);
	  if ((current_input_port(sc) != sc->standard_input) &&
	      ((!is_pair(sc->args)) || (!has_location(sc->args))))
	    pair_set_current_input_location(sc, sc->args);

	READ_NEXT:
	case OP_READ_NEXT:       /* this is 75% of the token calls, so expanding it saves lots of time */
	  {
	    int32_t c;
	    const s7_pointer port = current_input_port(sc);
	    c = port_read_white_space(port)(sc, port);

	  READ_C:
	    switch (c)
	      {
	      case '(':
		c = port_read_white_space(port)(sc, port);  /* sc->tok = token(sc) */
		switch (c)
		  {
		  case '(':  sc->tok = token_left_paren;                break;
		  case ')':  sc->value = sc->nil; goto READ_LIST;       /* was tok = token_right_paren */
		  case '.':  sc->tok = read_dot(sc, port);              break;
		  case '\'': sc->tok = token_quote;                     break;
		  case ';':  sc->tok = port_read_semicolon(port)(sc, port); break;
		  case '"':  sc->tok = token_double_quote;              break;
		  case '`':  sc->tok = token_back_quote;                break;
		  case ',':  sc->tok = read_comma(sc, port);            break;
		  case '#':  sc->tok = read_sharp(sc, port);            break;
		  case '\0': case EOF: sc->tok = token_eof;             break;

		  default: /* read first element of list (ignore callgrind confusion -- this happens a lot) */
		    c = read_start_list(sc, port, c);
		    goto READ_C;
		  }
		if (sc->tok == token_atom)
		  {
		    c = read_atom(sc, port);
		    goto READ_C;
		  }
		if (sc->tok == token_right_paren)
		  {
		    sc->value = sc->nil;
		    goto READ_LIST;
		  }
		if (sc->tok == token_dot)
		  {
		    do {c = inchar(port);} while ((c != ')') && (c != EOF));
		    read_error_nr(sc, "stray dot after '('?");      /* (car '( . )) */
		  }
		if (sc->tok == token_eof)
		  missing_close_paren_error_nr(sc);

		push_stack_no_let_no_code(sc, OP_READ_LIST, sc->args);
		push_stack_no_let_no_code(sc, OP_READ_LIST, sc->nil);
		/* check_stack_size(sc); */
		sc->value = read_expression(sc);
		if (stack_top_op(sc) == OP_READ_LIST) goto POP_READ_LIST;
		continue;

	      case ')':
		sc->tok = token_right_paren;
		break;

	      case '.':
		sc->tok = read_dot(sc, port); /* dot or atom */
		break;

	      case '\'':
		sc->tok = token_quote;
		/* might need check_stack_size(sc) here */
		push_stack_no_let_no_code(sc, OP_READ_LIST, sc->args);
		sc->value = read_expression(sc);
		continue;

	      case ';':
		sc->tok = port_read_semicolon(port)(sc, port);
		break;

	      case '"':
		sc->tok = token_double_quote;
		read_double_quote(sc);
		goto READ_LIST;

	      case '`':
		sc->tok = token_back_quote;
		push_stack_no_let_no_code(sc, OP_READ_LIST, sc->args);
		sc->value = read_expression(sc);
		if (stack_top_op(sc) == OP_READ_LIST) goto POP_READ_LIST;
		continue;

	      case ',':
		sc->tok = read_comma(sc, port); /* at_mark or comma */
		push_stack_no_let_no_code(sc, OP_READ_LIST, sc->args);
		sc->value = read_expression(sc);
		continue;

	      case '#':
		sc->tok = read_sharp(sc, port);
		break;

	      case '\0':
	      case EOF:
		missing_close_paren_error_nr(sc);

	      default:
		sc->strbuf[0] = (unsigned char)c;
		sc->value = port_read_name(port)(sc, port);
		goto READ_LIST;
	      }}

	READ_TOK:
	  switch (sc->tok)
	    {
	    case token_right_paren: 	      /* sc->args can't be null here */
	      sc->value = proper_list_reverse_in_place(sc, sc->args);
	      if ((is_expansion(car(sc->value))) &&
		  (sc->is_expanding))
		switch (op_expansion(sc))
		  {
		  case goto_begin:        goto BEGIN;
		  case goto_apply_lambda: goto APPLY_LAMBDA;
		  case goto_start:
		  default:                continue;
		  }
	      break;

	    case token_eof:
	      if (S7_DEBUGGING) fprintf(stderr, "%s[%d]: we should not be here\n", __func__, __LINE__);
	      missing_close_paren_error_nr(sc);       /* can't happen, I believe */
	    case token_atom:         sc->value = port_read_name(current_input_port(sc))(sc, current_input_port(sc)); goto READ_LIST;
	    case token_sharp_const:  if (read_sharp_const(sc)) goto READ_TOK; goto READ_LIST;
	    case token_double_quote: read_double_quote(sc); goto READ_LIST;
	    case token_dot:          read_dot_and_expression(sc); break;
	    default:                 read_tok_default(sc); break;
	    }
	  if (stack_top_op(sc) == OP_READ_LIST) goto POP_READ_LIST;
	  continue;

	case OP_READ_DOT:
	  switch (op_read_dot(sc))
	    {
	    case goto_start: continue;
	    case goto_pop_read_list: goto POP_READ_LIST;
	    default: goto READ_TOK;
	    }
	case OP_READ_QUOTE:          if (op_read_quote(sc)) continue;          goto POP_READ_LIST;
	case OP_READ_QUASIQUOTE:     if (op_read_quasiquote(sc)) continue;     goto POP_READ_LIST;
	case OP_READ_UNQUOTE:        if (op_read_unquote(sc)) continue;        goto POP_READ_LIST;
	case OP_READ_APPLY_VALUES:   if (op_read_apply_values(sc)) continue;   goto POP_READ_LIST;
	case OP_READ_VECTOR:         if (op_read_vector(sc)) continue;         goto POP_READ_LIST;
	case OP_READ_INT_VECTOR:     if (op_read_int_vector(sc)) continue;     goto POP_READ_LIST;
	case OP_READ_FLOAT_VECTOR:   if (op_read_float_vector(sc)) continue;   goto POP_READ_LIST;
	case OP_READ_COMPLEX_VECTOR: if (op_read_complex_vector(sc)) continue; goto POP_READ_LIST;
	case OP_READ_BYTE_VECTOR:    if (op_read_byte_vector(sc)) continue;    goto POP_READ_LIST;

	case OP_CLEAR_OPTS:
	  break;
	case OP_UNOPT:
	  goto UNOPT;
	default:
	  if (S7_DEBUGGING) fprintf(stderr, "%s[%d]: eval unknown op: %d\n", __func__, __LINE__, (int)(sc->cur_op));
	  return(sc->F);
	}

      /* this code is reached from OP_CLEAR_OPTS and many others where the optimization has turned out to be incorrect, search for !c_function_is_ok -> break */
      if ((S7_DEBUGGING) && (tree_is_cyclic(sc, sc->code))) fprintf(stderr, "%s[%d]: cyclic %s\n", __func__, __LINE__, display(sc->code)); /* never hit? */
      clear_all_optimizations(sc, sc->code);

    UNOPT:
      if (SHOW_EVAL_OPS) fprintf(stderr, "    %d: unopt trailers %s\n", __LINE__, display_truncated(sc->code));
      set_current_code(sc, sc->code);
      if (is_pair(sc->code))
	{
	  const s7_pointer head = T_Ext(car(sc->code));
	  if (is_symbol(head))                        /* car is a symbol, sc->code a list */
	    {
	      if (is_syntactic_symbol(head))
		{
		  sc->cur_op = (opcode_t)symbol_syntax_op_checked(sc->code);
		  pair_set_syntax_op(sc->code, sc->cur_op);
		  goto TOP_NO_POP;
		}
	      sc->value = lookup_global(sc, head);
	      set_optimize_op(sc->code, OP_PAIR_SYM); /* mostly stuff outside functions (unopt) */
	      goto EVAL_ARGS_TOP;
	    }
	  if (is_pair(head))                          /* ((if x y z) a b) etc */
	    {
	      if (eval_car_pair(sc)) goto TOP_NO_POP;
	      goto EVAL;
	    }
	  if (is_syntax(head))                        /* here we can get syntax objects like quote */
	    {
	      sc->cur_op = syntax_opcode(head);
	      pair_set_syntax_op(sc->code, sc->cur_op);
	      goto TOP_NO_POP;
	    }
	  /* car is the function/sequence to be applied, or (for example) a syntax variable like quote that has been used locally */
	  set_optimize_op(sc->code, OP_PAIR_ANY);     /* usually an error: (#\a) etc, might be (#(0) 0) */
	  sc->value = head;
	  /* here head can be a c_function (#_list-values, #_curlet, etc), a vector constant (etc), a closure (etc)... */
	  /*   this code is rarely called, so no need to pick out these cases here */
	  /* fprintf(stderr, "%s[%d]: %s %s\n", __func__, __LINE__, s7_type_names[type(head)], display(sc->code)); */
	  goto EVAL_ARGS_TOP;
	}
      if (is_normal_symbol(sc->code))
	{
	  sc->value = lookup_checked(sc, sc->code);
	  set_optimize_op(sc->code, OP_SYMBOL);
	}
      else
	{
	  sc->value = sc->code;
	  set_optimize_op(sc->code, OP_CONSTANT);
	}} /* continue */

  if (S7_DEBUGGING) fprintf(stderr, "%s[%d]: we should not be here\n", __func__, __LINE__);
  return(sc->F); /* this never happens (make the compiler happy) */
}

static s7_pointer g_reader_cond(s7_scheme *sc, s7_pointer args) /* (reader-cond clause . clauses) */
{
  for (s7_pointer clauses = args; is_pair(clauses); clauses = cdr(clauses))
    {
      const s7_pointer clause = car(clauses);
      s7_pointer val;
      if (!is_pair(clause))
	error_nr(sc, sc->syntax_error_symbol, set_elist_2(sc, wrap_string(sc, "reader-cond: clause is not a pair, ~S", 37), clause));
      val = s7_eval(sc, car(clause), sc->rootlet);
      if (val != sc->F)
	{
	  if (is_null(cdr(clause)))
	    return(val);
	  if (cadr(clause) == sc->feed_to_symbol)
	    {
	      s7_pointer func = s7_eval(sc, caddr(clause), sc->rootlet);
	      return(s7_apply_function(sc, func, list_1(sc, val)));
	    }
	  if (is_null(cddr(clause)))
	    return(cadr(clause));
	  return(g_apply_values(sc, list_1(sc, cdr(clause))));
	}}
  return(sc->no_value);
}

#if !WITH_PURE_S7
static s7_pointer cond_expand_clause_to_tree(s7_scheme *sc, s7_pointer clause)
{
  if (is_symbol(clause))
    {
      if ((clause == sc->or_symbol) || (clause == sc->and_symbol) || (clause == sc->not_symbol))
	return(clause);
      return(make_boolean(sc, is_a_feature(clause, global_value(sc->features_symbol))));
    }
  if (!is_pair(clause))
    error_nr(sc, sc->syntax_error_symbol, set_elist_2(sc, wrap_string(sc, "cond-expand car(clause) entry is unexpected: ~S", 47), clause));
  return(cons(sc, cond_expand_clause_to_tree(sc, car(clause)),
	      (is_null(cdr(clause))) ? sc->nil : cond_expand_clause_to_tree(sc, cdr(clause))));
}

static s7_pointer g_cond_expand(s7_scheme *sc, s7_pointer args) /* (reader-cond clause . clauses) */
{
  #define H_cond_expand "(cond-expand clauses) is a way to use cond with *features* without writing honest Scheme code."
  if (!is_pair(args))
    error_nr(sc, sc->syntax_error_symbol, set_elist_1(sc, wrap_string(sc, "cond-expand has no clauses?", 27)));
  for (s7_pointer clauses = args; is_pair(clauses); clauses = cdr(clauses))
    {
      const s7_pointer clause = car(clauses);
      if (!is_pair(clause))
	error_nr(sc, sc->syntax_error_symbol, set_elist_2(sc, wrap_string(sc, "cond-expand clause is not a pair: ~S", 36), clause));
      if (((is_symbol(car(clause))) &&
	   ((car(clause) == sc->else_symbol) ||
	    (is_a_feature(car(clause), global_value(sc->features_symbol))))) ||
	  ((is_pair(car(clause))) &&
	   (s7_eval(sc, cond_expand_clause_to_tree(sc, car(clause)), sc->rootlet) == sc->T)))
	{
	  if (is_null(cddr(clause)))
	    return(cadr(clause));
	  return(g_apply_values(sc, list_1(sc, cdr(clause))));
	}
      else
	if ((!is_pair(car(clause))) && (!is_symbol(car(clause))))
	  error_nr(sc, sc->syntax_error_symbol, set_elist_2(sc, wrap_string(sc, "cond-expand car(clause) is not a symbol or a pair: ~S", 53), clause));
    }
  return(sc->no_value);
}
#endif


/* moved to src/s7_debug.c */

#define NUM_INTEGER_WRAPPERS 4
#define NUM_REAL_WRAPPERS 4
#define NUM_COMPLEX_WRAPPERS 4
#define NUM_LET_WRAPPERS 4
#define NUM_SLOT_WRAPPERS 4

/* moved to src/s7_debug.c */


/* -------------------------------- initialization -------------------------------- */
















s7_pointer make_unique(s7_scheme *sc, const char *name, s7_uint typ)
{
  const s7_pointer uniq = alloc_pointer(sc);
  set_full_type(uniq, typ | T_IMMUTABLE | T_UNHEAP);
  if (typ != T_UNUSED) set_optimize_op(uniq, OP_CONSTANT);
  if (typ == T_UNDEFINED) /* sc->undefined here to avoid the undefined_constant_warning */
    {
      undefined_set_name_length(uniq, safe_strlen(name));
      undefined_name(uniq) = copy_string_with_length(name, undefined_name_length(uniq));
    }
  else
    {
      unique_name_length(uniq) = safe_strlen(name);
      unique_name(uniq) = copy_string_with_length(name, unique_name_length(uniq));
      add_saved_pointer(sc, (void *)unique_name(uniq));
    }
  return(uniq);
}

static s7_pointer symbol_set_1(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  const s7_pointer slot = s7_slot(sc, sym);
  if (!is_slot(slot))
    error_nr(sc, sc->wrong_type_arg_symbol, set_elist_2(sc, wrap_string(sc, "set!: '~S is unbound", 20), sym));
  if (is_immutable_slot(slot))
    immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->symbol_symbol, sym));
  slot_set_value(slot, val);
  return(val);
}

s7_pointer g_symbol_set(s7_scheme *sc, s7_pointer args) /* (set! (symbol <lst>) <val>) */
{
  s7_int len;
  s7_pointer lst;
  if (is_null(cddr(args)))
    return(symbol_set_1(sc, g_symbol(sc, set_plist_1(sc, car(args))), cadr(args)));
  len = proper_list_length(args) - 1;
  lst = safe_list_if_possible(sc, len);
  if (in_heap(lst)) gc_protect_via_stack(sc, lst);
  {
    s7_int i = 0;
    for (s7_pointer ap = args, lp = lst; i < len; ap = cdr(ap), lp = cdr(lp), i++) set_car(lp, car(ap));
  }
  {
    s7_pointer val = symbol_set_1(sc, g_symbol(sc, lst), s7_list_ref(sc, args, len));
    if (in_heap(lst)) unstack_gc_protect(sc); else clear_safe_list_in_use(sc, lst);
    return(val);
  }
}



#include "s7_builtin_metadata.h"




void init_rootlet(s7_scheme *sc)
{
  /* most of init_rootlet (the built-in  functions for example), could be shared by all s7 instances.
   *   currently, each s7_init call allocates room for them, then s7_free frees it -- kinda wasteful.
   */
  init_syntax(sc);

  sc->owlet = init_owlet(sc);

  sc->wrong_type_arg_info = semipermanent_list(sc, 6);
  set_car(sc->wrong_type_arg_info, s7_make_semipermanent_string(sc, "~A ~:D argument, ~S, is ~A but should be ~A"));

  sc->sole_arg_wrong_type_info = semipermanent_list(sc, 5);
  set_car(sc->sole_arg_wrong_type_info, s7_make_semipermanent_string(sc, "~A argument, ~S, is ~A but should be ~A"));

  sc->out_of_range_info = semipermanent_list(sc, 5);
  set_car(sc->out_of_range_info, s7_make_semipermanent_string(sc, "~A ~:D argument, ~S, is out of range (~A)"));

  sc->sole_arg_out_of_range_info = semipermanent_list(sc, 4);
  set_car(sc->sole_arg_out_of_range_info, s7_make_semipermanent_string(sc, "~A argument, ~S, is out of range (~A)"));

  sc->gc_off = false;

#define H_integer_length "(integer-length arg) returns the number of bits required to represent the integer arg"
#define Q_integer_length sc->pcl_i
  #define defun(Scheme_Name, C_Name, Req, Opt, Rst) \
    s7_define_typed_function(sc, Scheme_Name, g_ ## C_Name, Req, Opt, Rst, H_ ## C_Name, Q_ ## C_Name)

  #define unsafe_defun(Scheme_Name, C_Name, Req, Opt, Rst) \
    s7_define_unsafe_typed_function(sc, Scheme_Name, g_ ## C_Name, Req, Opt, Rst, H_ ## C_Name, Q_ ## C_Name)

  #define semisafe_defun(Scheme_Name, C_Name, Req, Opt, Rst) \
    s7_define_semisafe_typed_function(sc, Scheme_Name, g_ ## C_Name, Req, Opt, Rst, H_ ## C_Name, Q_ ## C_Name)

  #define bool_defun(Scheme_Name, C_Name, Opt, SymId, Marker, Simple) \
    define_bool_function(sc, Scheme_Name, g_ ## C_Name, Opt, H_ ## C_Name, Q_ ## C_Name, SymId, Marker, Simple, b_ ## C_Name ## _setter)

  /* we need the sc->is_* symbols first for the procedure signature lists */
  sc->is_boolean_symbol = make_symbol(sc, "boolean?", 8);
  sc->pl_bt = s7_make_signature(sc, 2, sc->is_boolean_symbol, sc->T);

  sc->is_symbol_symbol =          bool_defun("symbol?",	         is_symbol,	     0, T_SYMBOL,       mark_symbol_vector, true);
  sc->is_syntax_symbol =          bool_defun("syntax?",	         is_syntax,	     0, T_SYNTAX,       just_mark_vector,   true);
  sc->is_gensym_symbol =          bool_defun("gensym?",	         is_gensym,	     0, T_FREE,         mark_symbol_vector, true);
  sc->is_keyword_symbol =         bool_defun("keyword?",         is_keyword,	     0, T_FREE,         just_mark_vector,   true);
  sc->is_let_symbol =             bool_defun("let?",	         is_let,	     0, T_LET,          mark_vector_1,      false);
  sc->is_openlet_symbol =         bool_defun("openlet?",         is_openlet,	     0, T_FREE,         mark_vector_1,      false);
  sc->is_iterator_symbol =        bool_defun("iterator?",        is_iterator,	     0, T_ITERATOR,     mark_vector_1,      false);
  sc->is_macro_symbol =           bool_defun("macro?",	         is_macro,	     0, T_FREE,         mark_vector_1,      false);
  sc->is_c_pointer_symbol =       bool_defun("c-pointer?",       is_c_pointer,	     1, T_C_POINTER,    mark_vector_1,      false);
  sc->is_input_port_symbol =      bool_defun("input-port?",      is_input_port,	     0, T_INPUT_PORT,   mark_vector_1,      true);
  sc->is_output_port_symbol =     bool_defun("output-port?",     is_output_port,     0, T_OUTPUT_PORT,  mark_simple_vector, true);
  sc->is_eof_object_symbol =      bool_defun("eof-object?",      is_eof_object,	     0, T_EOF,          just_mark_vector,   true);
  sc->is_integer_symbol =         bool_defun("integer?",         is_integer,	     0, T_INTEGER, mark_simple_vector, true);
  sc->is_byte_symbol =            bool_defun("byte?",	         is_byte,	     0, T_FREE,         mark_simple_vector, true);
  sc->is_number_symbol =          bool_defun("number?",	         is_number,	     0, T_FREE,         mark_simple_vector, true);
  sc->is_real_symbol =            bool_defun("real?",	         is_real,	     0, T_FREE,         mark_simple_vector, true);
  sc->is_float_symbol =           bool_defun("float?",           is_float,           0, T_FREE,         mark_simple_vector, true);
  sc->is_complex_symbol =         bool_defun("complex?",         is_complex,	     0, T_FREE,         mark_simple_vector, true);
  sc->is_rational_symbol =        bool_defun("rational?",        is_rational,	     0, T_FREE,         mark_simple_vector, true);
  sc->is_random_state_symbol =    bool_defun("random-state?",    is_random_state,    0, T_RANDOM_STATE, mark_simple_vector, true);
  sc->is_char_symbol =            define_bool_function(sc, "char?", g_is_char, 0,
                                                       "(char? obj) returns #t if obj is a character",
                                                       sc->pl_bt, T_CHARACTER, just_mark_vector, true, b_is_char_setter);
  sc->is_string_symbol =          bool_defun("string?",	         is_string,	     0, T_STRING,       mark_simple_vector, true);
  sc->is_list_symbol =            bool_defun("list?",	         is_list,	     0, T_FREE,         mark_vector_1,      false);
  sc->is_pair_symbol =            bool_defun("pair?",	         is_pair,	     0, T_PAIR,         mark_vector_1,      false);
  sc->is_vector_symbol =          bool_defun("vector?",	         is_vector,	     0, T_FREE,         mark_vector_1,      false);
  sc->is_float_vector_symbol =    bool_defun("float-vector?",    is_float_vector,    0, T_FLOAT_VECTOR, mark_simple_vector, true);
  sc->is_complex_vector_symbol =  bool_defun("complex-vector?",  is_complex_vector,  0, T_COMPLEX_VECTOR, mark_simple_vector, true);
  sc->is_int_vector_symbol =      bool_defun("int-vector?",      is_int_vector,	     0, T_INT_VECTOR,   mark_simple_vector, true);
  sc->is_byte_vector_symbol =     bool_defun("byte-vector?",     is_byte_vector,     0, T_BYTE_VECTOR,  mark_simple_vector, true);

  sc->is_hash_table_symbol =      bool_defun("hash-table?",      is_hash_table,      0, T_HASH_TABLE,   mark_vector_1,      false);
  sc->is_continuation_symbol =    bool_defun("continuation?",    is_continuation,    0, T_CONTINUATION, mark_vector_1,      false);
  sc->is_procedure_symbol =       bool_defun("procedure?",       is_procedure,	     0, T_FREE,         mark_vector_1,      false);
  sc->is_dilambda_symbol =        bool_defun("dilambda?",        is_dilambda,	     0, T_FREE,         mark_vector_1,      false);
  /* set above */                 bool_defun("boolean?",         is_boolean,	     0, T_BOOLEAN,      just_mark_vector,   true);
  sc->is_proper_list_symbol =     bool_defun("proper-list?",     is_proper_list,     0, T_FREE,         mark_vector_1,      false);
  sc->is_sequence_symbol =        bool_defun("sequence?",        is_sequence,	     0, T_FREE,         mark_vector_1,      false);
  sc->is_null_symbol =            bool_defun("null?",	         is_null,	     0, T_NIL,          just_mark_vector,   true);
  sc->is_undefined_symbol =       bool_defun("undefined?",       is_undefined,       0, T_UNDEFINED,    just_mark_vector,   true);
  sc->is_unspecified_symbol =     bool_defun("unspecified?",     is_unspecified,     0, T_UNSPECIFIED,  just_mark_vector,   true);
  sc->is_c_object_symbol =        bool_defun("c-object?",        is_c_object,	     0, T_C_OBJECT,     mark_vector_1,      false);
  sc->is_subvector_symbol =       bool_defun("subvector?",       is_subvector,	     0, T_FREE,         mark_vector_1,      false);
  sc->is_weak_hash_table_symbol = bool_defun("weak-hash-table?", is_weak_hash_table, 0, T_FREE,         mark_vector_1,      false);
  sc->is_goto_symbol =            bool_defun("goto?",	         is_goto,            0, T_GOTO,         mark_vector_1,      true);

  /* these are for signatures */
  sc->not_symbol = defun("not",	not, 1, 0, false);
  sc->is_integer_or_real_at_end_symbol = make_symbol(sc, "integer:real?", 13);
  sc->is_integer_or_number_at_end_symbol = make_symbol(sc, "integer:number?", 15);
  sc->is_integer_or_any_at_end_symbol =  make_symbol(sc, "integer:any?", 12);

  sc->pl_p =   s7_make_signature(sc, 2, sc->T, sc->is_pair_symbol);
  sc->pl_tl =  s7_make_signature(sc, 3,
		  s7_make_signature(sc, 2, sc->is_pair_symbol, sc->not_symbol), sc->T, sc->is_list_symbol); /* memq and memv signature */
  sc->pl_bc =  s7_make_signature(sc, 2, sc->is_boolean_symbol, sc->is_char_symbol);
  sc->pl_bn =  s7_make_signature(sc, 2, sc->is_boolean_symbol, sc->is_number_symbol);
  sc->pl_nn =  s7_make_signature(sc, 2, sc->is_number_symbol, sc->is_number_symbol);
  sc->pl_sf =  s7_make_signature(sc, 3, sc->T, sc->is_string_symbol, s7_make_signature(sc, 2, sc->is_procedure_symbol, sc->is_macro_symbol));
  sc->pcl_bt = s7_make_circular_signature(sc, 1, 2, sc->is_boolean_symbol, sc->T);
  sc->pcl_bc = s7_make_circular_signature(sc, 1, 2, sc->is_boolean_symbol, sc->is_char_symbol);
  sc->pcl_bs = s7_make_circular_signature(sc, 1, 2, sc->is_boolean_symbol, sc->is_string_symbol);
  sc->pcl_i =  s7_make_circular_signature(sc, 0, 1, sc->is_integer_symbol);
  sc->pcl_r =  s7_make_circular_signature(sc, 0, 1, sc->is_real_symbol);
  sc->pcl_f =  s7_make_circular_signature(sc, 0, 1, sc->is_rational_symbol);
  sc->pcl_n =  s7_make_circular_signature(sc, 0, 1, sc->is_number_symbol);
  sc->pcl_s =  s7_make_circular_signature(sc, 0, 1, sc->is_string_symbol);
  sc->pcl_v =  s7_make_circular_signature(sc, 0, 1, sc->is_vector_symbol);
  sc->pcl_c =  s7_make_circular_signature(sc, 0, 1, sc->is_char_symbol);

  sc->values_symbol = make_symbol(sc, "values", 6);

  sc->gensym_symbol =                defun("gensym",		gensym,			0, 1, false);
  sc->symbol_table_symbol =          defun("symbol-table",	symbol_table,		0, 0, false);
  sc->symbol_to_string_symbol =      defun("symbol->string",	symbol_to_string,	1, 0, false);
  sc->string_to_symbol_symbol =      defun("string->symbol",	string_to_symbol,	1, 0, false);
  sc->symbol_symbol =                defun("symbol",		symbol,			1, 0, true);
  sc->symbol_to_value_symbol =       defun("symbol->value",	symbol_to_value,	1, 1, false);
  sc->symbol_to_dynamic_value_symbol = defun("symbol->dynamic-value", symbol_to_dynamic_value, 1, 0, false);
  sc->symbol_initial_value_symbol =  defun("symbol-initial-value", symbol_initial_value, 1, 0, false);
  sc->immutable_symbol =             semisafe_defun("immutable!",immutable,		1, 1, false); set_func_is_definer(sc->immutable_symbol);
  sc->is_immutable_symbol =          defun("immutable?",	is_immutable,		1, 1, false); /* added optional let arg 13-Oct-23 */
  sc->is_constant_symbol =           defun("constant?",	        is_constant,		1, 0, false);
  sc->string_to_keyword_symbol =     defun("string->keyword",	string_to_keyword,      1, 0, false); /* keyword->string is symbol->string */
  sc->symbol_to_keyword_symbol =     defun("symbol->keyword",	symbol_to_keyword,	1, 0, false);
  sc->keyword_to_symbol_symbol =     defun("keyword->symbol",	keyword_to_symbol,	1, 0, false);

  sc->curlet_symbol =                semisafe_defun("curlet",   curlet,			0, 0, false); /* was unsafe 29-Mar-25 */
  set_func_is_definer(sc->curlet_symbol);
  set_is_escaper_function(sc->curlet_symbol);
  set_is_saver(sc->curlet_symbol);

  sc->unlet_symbol =                 defun("unlet",		unlet,			0, 0, false);
  set_local_slot(sc->unlet_symbol, global_slot(sc->unlet_symbol)); /* for set_locals */
  set_immutable(sc->unlet_symbol);
  set_immutable_slot(global_slot(sc->unlet_symbol));

  sc->outlet_symbol =                defun("outlet",	        outlet,		        1, 0, false);
  sc->rootlet_symbol =               defun("rootlet",           rootlet,		0, 0, false);
  sc->is_funclet_symbol =            defun("funclet?",          is_funclet,             1, 0, false);
  sc->sublet_symbol =                defun("sublet",		sublet,			1, 0, true);  set_is_saver(sc->sublet_symbol);
  sc->varlet_symbol =                semisafe_defun("varlet",	varlet,			2, 0, true);
  set_func_is_definer(sc->varlet_symbol);
  set_is_translucent(sc->varlet_symbol);
  sc->cutlet_symbol =                semisafe_defun("cutlet",	cutlet,			2, 0, true);
  set_func_is_definer(sc->cutlet_symbol);
  set_is_translucent(sc->cutlet_symbol);
  sc->inlet_symbol =                 defun("inlet",		inlet,			0, 0, true);  set_is_saver(sc->inlet_symbol);
  sc->owlet_symbol =                 defun("owlet",		owlet,			0, 0, false);
  sc->coverlet_symbol =              defun("coverlet",		coverlet,		1, 0, false); set_is_translucent(sc->coverlet_symbol);
  sc->openlet_symbol =               semisafe_defun("openlet",  openlet,		1, 0, false); set_is_translucent(sc->openlet_symbol);

  sc->let_ref_symbol =               defun("let-ref",		let_ref,		2, 0, false); set_immutable(sc->let_ref_symbol);
  set_immutable_slot(global_slot(sc->let_ref_symbol));
  sc->let_set_symbol =               defun("let-set!",		let_set,		3, 0, false); set_immutable(sc->let_set_symbol);
  set_immutable_slot(global_slot(sc->let_set_symbol));
  sc->let_ref_fallback_symbol = make_symbol(sc, "let-ref-fallback", 16);
  sc->let_set_fallback_symbol = make_symbol(sc, "let-set-fallback", 16);

  sc->make_iterator_symbol =         defun("make-iterator",	make_iterator,		1, 1, false);
  sc->iterate_symbol =               defun("iterate",		iterate,		1, 0, false);
  sc->iterator_sequence_symbol =     defun("iterator-sequence", iterator_sequence,	1, 0, false);
  sc->iterator_is_at_end_symbol =    defun("iterator-at-end?",  iterator_is_at_end,	1, 0, false);

  sc->is_provided_symbol =           defun("provided?",	        is_provided,		1, 0, false);
  sc->provide_symbol =               semisafe_defun("provide",	provide,		1, 0, false); /* can add *features* to curlet */
  set_func_is_definer(sc->provide_symbol);
  sc->is_defined_symbol =            defun("defined?",		is_defined,		1, 2, false);

  sc->c_object_type_symbol =         defun("c-object-type",     c_object_type,		1, 0, false);
  sc->c_object_let_symbol =          defun("c-object-let",      c_object_let,		1, 0, false); /* added 3-Apr-25 */
  c_function_set_setter(global_value(sc->c_object_let_symbol), s7_make_safe_function(sc, "#<c-object-set-let>", g_c_object_set_let, 2, 0, false, "c-object-let setter"));

  sc->c_pointer_symbol =             defun("c-pointer",	        c_pointer,		1, 4, false);
  sc->c_pointer_info_symbol =        defun("c-pointer-info",    c_pointer_info,		1, 0, false);
  sc->c_pointer_type_symbol =        defun("c-pointer-type",    c_pointer_type,		1, 0, false);
  sc->c_pointer_weak1_symbol =       defun("c-pointer-weak1",   c_pointer_weak1,	1, 0, false);
  sc->c_pointer_weak2_symbol =       defun("c-pointer-weak2",   c_pointer_weak2,	1, 0, false);
  sc->c_pointer_to_list_symbol =     defun("c-pointer->list",   c_pointer_to_list,      1, 0, false);

  sc->port_string_symbol =           defun("port-string",       port_string,		1, 0, false);
  sc->port_file_symbol =             defun("port-file",	        port_file,		1, 0, false);
  sc->port_position_symbol =         defun("port-position",	port_position,		1, 0, false);
  sc->port_line_number_symbol =      defun("port-line-number",  port_line_number,	0, 1, false);
  sc->port_filename_symbol =         defun("port-filename",	port_filename,		0, 1, false);
  sc->pair_line_number_symbol =      defun("pair-line-number",  pair_line_number,	1, 0, false);
  sc->pair_filename_symbol =         defun("pair-filename",     pair_filename,	        1, 0, false);
  sc->is_port_closed_symbol =        defun("port-closed?",	is_port_closed,		1, 0, false);

  /* R7RS textual/binary port predicates, C implementations in s7_scheme_predicate.c */
  s7_define_function(sc, "binary-port?", g_is_binary_port, 1, 0, false, "(binary-port? port) returns #t if port is a binary port");
  s7_define_function(sc, "textual-port?", g_is_textual_port, 1, 0, false, "(textual-port? port) returns #t if port is a textual port");
  s7_define_function(sc, "mark-port-binary!", g_mark_port_binary, 1, 0, false, "(mark-port-binary! port) marks port as binary (R7RS bytevector ports)");

  sc->current_input_port_symbol =    defun("current-input-port",  current_input_port,  0, 0, false);
  sc->current_output_port_symbol =   defun("current-output-port", current_output_port, 0, 0, false);
  sc->current_error_port_symbol =    defun("current-error-port", current_error_port,    0, 0, false);
  sc->set_current_error_port_symbol = defun("set-current-error-port", set_current_error_port, 1, 0, false);
#if !WITH_PURE_S7
  sc->let_to_list_symbol =           defun("let->list",	         let_to_list,		1, 0, false);
  sc->set_current_input_port_symbol = defun("set-current-input-port", set_current_input_port, 1, 0, false);
  sc->set_current_output_port_symbol = defun("set-current-output-port", set_current_output_port, 1, 0, false);
  sc->is_char_ready_symbol =         defun("char-ready?",	is_char_ready,		0, 1, false); /* the least-used scheme function */
#endif

  sc->close_input_port_symbol =      defun("close-input-port",   close_input_port,	1, 0, false);
  sc->close_output_port_symbol =     defun("close-output-port",  close_output_port,	1, 0, false);
  sc->flush_output_port_symbol =     defun("flush-output-port",  flush_output_port,	0, 1, false);
  sc->open_input_file_symbol =       defun("open-input-file",    open_input_file,	1, 1, false);
  sc->open_output_file_symbol =      defun("open-output-file",   open_output_file,	1, 1, false);
  sc->open_input_string_symbol =     defun("open-input-string",  open_input_string,	1, 0, false);
  sc->open_output_string_symbol =    defun("open-output-string", open_output_string,	0, 0, false);
  sc->get_output_string_symbol =     defun("get-output-string",  get_output_string,	1, 1, false);
  sc->get_output_string_uncopied =   s7_make_safe_function(sc, "get-output-string", g_get_output_string_uncopied, 1, 1, false, NULL);
  sc->open_input_function_symbol =   defun("open-input-function",open_input_function,	1, 0, false);
  sc->open_output_function_symbol =  defun("open-output-function",open_output_function,	1, 0, false);

  sc->closed_input_function = s7_make_safe_function(sc, "#<closed-input-function>", g_closed_input_function_port, 2, 0, false, "input-function error"),
  sc->closed_output_function = s7_make_safe_function(sc, "#<closed-output-function>", g_closed_output_function_port, 1, 0, false, "output-function error"),

  sc->newline_symbol =               s7_define_typed_function(sc, "newline", g_newline, 0, 1, false, "(newline (port (current-output-port))) writes a carriage return to the port", s7_make_signature(sc, 2, sc->is_char_symbol, s7_make_signature(sc, 2, sc->is_output_port_symbol, sc->not_symbol)));
  sc->write_symbol =                 s7_define_typed_function(sc, "write", g_write, 1, 1, false, "(write obj (port (current-output-port))) writes (object->string obj) to the output port", s7_make_signature(sc, 3, sc->T, sc->T, s7_make_signature(sc, 2, sc->is_output_port_symbol, sc->not_symbol))); set_is_translucent(sc->write_symbol);
  sc->display_symbol =               s7_define_typed_function(sc, "display", g_display, 1, 1, false, "(display obj (port (current-output-port))) prints obj", s7_make_signature(sc, 3, sc->T, sc->T, s7_make_signature(sc, 2, sc->is_output_port_symbol, sc->not_symbol))); set_is_translucent(sc->display_symbol);
  sc->read_char_symbol =             defun("read-char",	        read_char,		0, 1, false);
  sc->peek_char_symbol =             defun("peek-char",	        peek_char,		0, 1, false);
  sc->write_char_symbol =            s7_define_typed_function(sc, "write-char", g_write_char, 1, 1, false, "(write-char char (port (current-output-port))) writes char to the output port", s7_make_signature(sc, 3, sc->is_char_symbol, sc->is_char_symbol, s7_make_signature(sc, 2, sc->is_output_port_symbol, sc->not_symbol)));
  sc->write_string_symbol =          s7_define_typed_function(sc, "write-string", g_write_string, 1, 3, false, "(write-string str port start end) writes str to port.", s7_make_circular_signature(sc, 3, 4, sc->is_string_symbol, sc->is_string_symbol, s7_make_signature(sc, 2, sc->is_output_port_symbol, sc->not_symbol), sc->is_integer_symbol));
  sc->read_byte_symbol =             defun("read-byte",	        read_byte,		0, 1, false);
  sc->write_byte_symbol =            s7_define_typed_function(sc, "write-byte", g_write_byte, 1, 1, false, "(write-byte byte (port (current-output-port))): writes byte to the output port", s7_make_signature(sc, 3, sc->is_byte_symbol, sc->is_byte_symbol, s7_make_signature(sc, 2, sc->is_output_port_symbol, sc->not_symbol)));
  sc->read_line_symbol =             defun("read-line",	        read_line,		0, 2, false);
  sc->read_string_symbol =           defun("read-string",	read_string,		1, 1, false);
  sc->read_symbol =                  semisafe_defun("read",	read,			0, 1, false);
  /* read can't be safe because it messes with the stack, expecting to be all by itself in the call sequence
   *   (not embedded in OP_SAFE_C_opSq for example) -- that is, it pushes OP_READ_INTERNAL, then returns
   *   expecting continue (goto top-of-eval-loop), which would be nonsense if arg=fn|x_proc(read) -> fn|x_proc(arg).
   *   a safe procedure leaves its argument list alone, does not push anything on the stack (except gc protects),
   *   and leaves sc->code|args unscathed (fx_call assumes that is the case).  The stack part can
   *   be hidden: if a c_function calls s7_apply_function (lambda passed as arg as in some clm gens)
   *   then is called with args that use fx*, and the lambda func does the same, the two calls
   *   can step on each other.
   */
  copy_initial_value(sc, sc->read_symbol);

  sc->call_with_input_string_symbol =  semisafe_defun("call-with-input-string",  call_with_input_string,  2, 0, false); /* body unsafe if func=read */
  sc->call_with_input_file_symbol =    semisafe_defun("call-with-input-file",    call_with_input_file,    2, 0, false);
  sc->with_input_from_string_symbol =  semisafe_defun("with-input-from-string",  with_input_from_string,  2, 0, false);
  sc->with_input_from_file_symbol =    semisafe_defun("with-input-from-file",    with_input_from_file,    2, 0, false);

  sc->call_with_output_string_symbol = semisafe_defun("call-with-output-string", call_with_output_string, 1, 0, false);
  sc->call_with_output_file_symbol =   semisafe_defun("call-with-output-file",   call_with_output_file,   2, 0, false);
  sc->with_output_to_string_symbol =   semisafe_defun("with-output-to-string",   with_output_to_string,   1, 0, false);
  sc->with_output_to_file_symbol =     semisafe_defun("with-output-to-file",     with_output_to_file,     2, 0, false);


  sc->real_part_symbol =             s7_define_typed_function(sc, "real-part", g_real_part, 1, 0, false, "(real-part num) returns the real part of num", s7_make_signature(sc, 2, sc->is_real_symbol, sc->is_number_symbol));
  sc->imag_part_symbol =             s7_define_typed_function(sc, "imag-part", g_imag_part, 1, 0, false, "(imag-part num) returns the imaginary part of num", s7_make_signature(sc, 2, sc->is_real_symbol, sc->is_number_symbol));
  sc->numerator_symbol =             s7_define_typed_function(sc, "s7-numerator", g_numerator, 1, 0, false, "(numerator rat) returns the numerator of the rational number rat", s7_make_signature(sc, 2, sc->is_integer_symbol, sc->is_rational_symbol)); set_is_translucent(sc->numerator_symbol);
  sc->denominator_symbol =           s7_define_typed_function(sc, "s7-denominator", g_denominator, 1, 0, false, "(denominator rat) returns the denominator of the rational number rat", s7_make_signature(sc, 2, sc->is_integer_symbol, sc->is_rational_symbol)); set_is_translucent(sc->denominator_symbol);
  sc->is_even_symbol = s7_define_typed_function(sc, "even?", g_even, 1, 0, false, "(even? int) returns #t if the integer int32_t is even", s7_make_signature(sc, 2, sc->is_boolean_symbol, sc->is_integer_symbol));
  sc->is_odd_symbol = s7_define_typed_function(sc, "odd?", g_odd, 1, 0, false, "(odd? int) returns #t if the integer int32_t is odd", s7_make_signature(sc, 2, sc->is_boolean_symbol, sc->is_integer_symbol));
  sc->is_zero_symbol = s7_define_typed_function(sc, "zero?", g_zero, 1, 0, false, "(zero? num) returns #t if the number num is zero", sc->pl_bn);
  sc->is_positive_symbol = s7_define_typed_function(sc, "positive?", g_positive, 1, 0, false, "(positive? num) returns #t if the real number num is positive (greater than 0)", s7_make_signature(sc, 2, sc->is_boolean_symbol, sc->is_real_symbol));
  sc->is_negative_symbol = s7_define_typed_function(sc, "negative?", g_negative, 1, 0, false, "(negative? num) returns #t if the real number num is negative (less than 0)", s7_make_signature(sc, 2, sc->is_boolean_symbol, sc->is_real_symbol));
  sc->is_infinite_symbol =           s7_define_typed_function(sc, "infinite?", g_is_infinite, 1, 0, false, "(infinite? obj) returns #t if obj has an infinite real or imaginary part", sc->pl_bt);
  sc->is_nan_symbol = s7_define_typed_function(sc, "nan?", g_is_nan, 1, 0, false, "(nan? obj) returns #t if obj is a NaN", sc->pl_bt);
  sc->complex_symbol =               s7_define_typed_function(sc, "complex", g_complex, 2, 0, false, "(complex x1 x2) returns a complex number with real-part x1 and imaginary-part x2", s7_make_signature(sc, 3, sc->is_number_symbol, sc->is_real_symbol, sc->is_real_symbol));

  sc->add_symbol =                   defun("+",		        add,			0, 0, true); set_all_integer_and_float(sc->add_symbol);
  sc->subtract_symbol =              defun("-",		        subtract,		1, 0, true); set_all_integer_and_float(sc->subtract_symbol);
  sc->multiply_symbol =              defun("*",		        multiply,		0, 0, true); set_all_integer_and_float(sc->multiply_symbol);
  sc->divide_symbol =                defun("/",		        divide,			1, 0, true); set_all_float(sc->divide_symbol);
  sc->min_symbol =                   s7_define_typed_function(sc, "s7-min", g_min, 1, 0, true, "(min ...) returns the minimum of its arguments", sc->pcl_r); set_all_integer_and_float(sc->min_symbol);
  sc->max_symbol =                   s7_define_typed_function(sc, "s7-max", g_max, 1, 0, true, "(max ...) returns the maximum of its arguments", sc->pcl_r); set_all_integer_and_float(sc->max_symbol);

  sc->quotient_symbol =              defun("quotient",		quotient,		2, 0, false); set_all_integer(sc->quotient_symbol);
  sc->remainder_symbol =             defun("remainder",	        remainder,		2, 0, false); set_all_integer(sc->remainder_symbol);
  sc->modulo_symbol =                defun("s7-modulo",		modulo,			2, 0, false); set_all_integer(sc->modulo_symbol);
  sc->num_eq_symbol =                defun("=",		        num_eq,			2, 0, true);
  sc->lt_symbol =                    defun("<",		        less,			2, 0, true);
  sc->gt_symbol =                    defun(">",		        greater,		2, 0, true);
  sc->leq_symbol =                   defun("<=",		less_or_equal,		2, 0, true);
  sc->geq_symbol =                   defun(">=",		greater_or_equal,	2, 0, true);
  sc->gcd_symbol =                   s7_define_typed_function(sc, "gcd", g_gcd, 0, 0, true, "(gcd ...) returns the greatest common divisor of its rational arguments", sc->pcl_f);
  sc->lcm_symbol =                   s7_define_typed_function(sc, "s7-lcm", g_lcm, 0, 0, true, "(lcm ...) returns the least common multiple of its rational arguments", sc->pcl_f);
  sc->rationalize_symbol =           s7_define_typed_function(sc, "rationalize", g_rationalize, 1, 1, false, "(rationalize x err) returns the ratio with smallest denominator within err of x", s7_make_signature(sc, 3, sc->is_rational_symbol, sc->is_real_symbol, sc->is_real_symbol));
  sc->random_symbol =                defun("random",		random,			1, 1, false); set_all_integer_and_float(sc->random_symbol);
  sc->random_state_symbol =          defun("random-state",      random_state,	        0, 2, false);
  sc->expt_symbol =                  s7_define_typed_function(sc, "expt", g_expt, 2, 0, false, "(expt z1 z2) returns z1^z2", sc->pcl_n);
  sc->log_symbol =                   s7_define_typed_function(sc, "log", g_log, 1, 1, false, "(log z1 (z2 e)) returns log(z1) / log(z2) where z2 (the base) defaults to e: (log 8 2) = 3", sc->pcl_n);
  sc->ash_symbol =                   s7_define_typed_function(sc, "ash", g_ash, 2, 0, false, "(ash i1 i2) returns i1 shifted right or left i2 times, i1 << i2, (ash 1 3) -> 8, (ash 8 -3) -> 1", sc->pcl_i);
  sc->exp_symbol =                   s7_define_typed_function(sc, "exp", g_exp, 1, 0, false, "(exp z) returns e^z, (exp 1) is 2.718281828459", sc->pl_nn); set_all_float(sc->exp_symbol);
  sc->abs_symbol =                   s7_define_typed_function(sc, "abs", g_abs, 1, 0, false, "(abs x) returns the absolute value of the real number x", s7_make_signature(sc, 2, sc->is_real_symbol, sc->is_real_symbol)); set_is_translucent(sc->abs_symbol);
  sc->magnitude_symbol =             s7_define_typed_function(sc, "magnitude", g_magnitude, 1, 0, false, "(magnitude z) returns the magnitude of z", s7_make_signature(sc, 2, sc->is_real_symbol, sc->is_number_symbol)); set_all_integer_and_float(sc->magnitude_symbol);
  sc->angle_symbol =                 s7_define_typed_function(sc, "angle", g_angle, 1, 0, false, "(angle z) returns the angle of z", s7_make_signature(sc, 2, sc->is_real_symbol, sc->is_number_symbol));
  sc->sin_symbol =                   s7_define_typed_function(sc, "sin", g_sin, 1, 0, false, "(sin z) returns sin(z)", sc->pl_nn); set_all_float(sc->sin_symbol);
  sc->cos_symbol =                   s7_define_typed_function(sc, "cos", g_cos, 1, 0, false, "(cos z) returns cos(z)", sc->pl_nn); set_all_float(sc->cos_symbol);
  sc->tan_symbol =                   s7_define_typed_function(sc, "tan", g_tan, 1, 0, false, "(tan z) returns tan(z)", sc->pl_nn); set_all_float(sc->tan_symbol);
  sc->sinh_symbol =                  s7_define_typed_function(sc, "sinh", g_sinh, 1, 0, false, "(sinh z) returns sinh(z)", sc->pl_nn); set_all_float(sc->sinh_symbol);
  sc->cosh_symbol =                  s7_define_typed_function(sc, "cosh", g_cosh, 1, 0, false, "(cosh z) returns cosh(z)", sc->pl_nn); set_all_float(sc->cosh_symbol);
  sc->tanh_symbol =                  s7_define_typed_function(sc, "tanh", g_tanh, 1, 0, false, "(tanh z) returns tanh(z)", sc->pl_nn); set_all_float(sc->tanh_symbol);
  sc->asin_symbol =                  s7_define_typed_function(sc, "asin", g_asin, 1, 0, false, "(asin z) returns asin(z); (sin (asin x)) = x", sc->pl_nn);
  sc->acos_symbol =                  s7_define_typed_function(sc, "acos", g_acos, 1, 0, false, "(acos z) returns acos(z); (cos (acos 1)) = 1", sc->pl_nn);
  sc->atan_symbol =                  s7_define_typed_function(sc, "atan", g_atan, 1, 1, false, "(atan z) returns atan(z), (atan y x) returns atan(y/x)", s7_make_signature(sc, 3, sc->is_number_symbol, sc->is_number_symbol, sc->is_real_symbol));
  sc->asinh_symbol =                 s7_define_typed_function(sc, "asinh", g_asinh, 1, 0, false, "(asinh z) returns asinh(z)", sc->pl_nn);
  sc->acosh_symbol =                 s7_define_typed_function(sc, "acosh", g_acosh, 1, 0, false, "(acosh z) returns acosh(z)", sc->pl_nn);
  sc->atanh_symbol =                 s7_define_typed_function(sc, "atanh", g_atanh, 1, 0, false, "(atanh z) returns atanh(z)", sc->pl_nn);
  sc->sqrt_symbol =                  s7_define_typed_function(sc, "sqrt", g_sqrt, 1, 0, false, "(sqrt z) returns the square root of z", sc->pl_nn);
  sc->floor_symbol =                 s7_define_typed_function(sc, "s7-floor", g_floor, 1, 0, false, "(s7-floor x) returns the integer closest to x toward -inf", s7_make_signature(sc, 2, sc->is_integer_symbol, sc->is_real_symbol)); set_is_translucent(sc->floor_symbol);
  sc->ceiling_symbol =               s7_define_typed_function(sc, "s7-ceiling", g_ceiling, 1, 0, false, "(s7-ceiling x) returns the integer closest to x toward inf", s7_make_signature(sc, 2, sc->is_integer_symbol, sc->is_real_symbol)); set_is_translucent(sc->ceiling_symbol);
  sc->truncate_symbol =              s7_define_typed_function(sc, "s7-truncate", g_truncate, 1, 0, false, "(truncate x) returns the integer closest to x toward 0", s7_make_signature(sc, 2, sc->is_integer_symbol, sc->is_real_symbol)); set_is_translucent(sc->truncate_symbol);
  sc->round_symbol =                 s7_define_typed_function(sc, "s7-round", g_round, 1, 0, false, "(round x) returns the integer closest to x", s7_make_signature(sc, 2, sc->is_integer_symbol, sc->is_real_symbol)); set_is_translucent(sc->round_symbol);
  sc->logand_symbol =                s7_define_typed_function(sc, "logand", g_logand, 0, 0, true, "(logand int32_t ...) returns the AND of its integer arguments (the bits that are on in every argument)", sc->pcl_i);
  sc->logior_symbol =                s7_define_typed_function(sc, "logior", g_logior, 0, 0, true, "(logior int32_t ...) returns the OR of its integer arguments (the bits that are on in any of the arguments)", sc->pcl_i);
  sc->logxor_symbol =                s7_define_typed_function(sc, "logxor", g_logxor, 0, 0, true, "(logxor int32_t ...) returns the XOR of its integer arguments (the bits that are on in an odd number of the arguments)", sc->pcl_i);
  sc->lognot_symbol =                s7_define_typed_function(sc, "lognot", g_lognot, 1, 0, false, "(lognot num) returns the negation of num (its complement, the bits that are not on): (lognot 0) -> -1", sc->pcl_i);
  sc->logbit_symbol =                s7_define_typed_function(sc, "logbit?", g_logbit, 2, 0, false, "(logbit? int index) returns #t if the index-th bit is on in int, otherwise #f.", s7_make_circular_signature(sc, 1, 2, sc->is_boolean_symbol, sc->is_integer_symbol));
  sc->integer_decode_float_symbol =  defun("integer-decode-float", integer_decode_float, 1, 0, false);
  sc->nan_symbol =                   defun("nan",               nan,                    0, 1, false); /* (nan) -> +nan.0, (nan 123) -> +nan.123 */
  sc->nan_payload_symbol =           defun("nan-payload",       nan_payload,            1, 0, false);

#if !WITH_PURE_S7
  sc->integer_length_symbol =        defun("integer-length",	integer_length,		1, 0, false);
  sc->inexact_to_exact_symbol =      s7_define_typed_function(sc, "inexact->exact", g_inexact_to_exact, 1, 0, false, "(inexact->exact num) converts num to an exact number; (inexact->exact 1.5) = 3/2", s7_make_signature(sc, 2, sc->is_real_symbol, sc->is_real_symbol));
  sc->exact_to_inexact_symbol =      s7_define_typed_function(sc, "exact->inexact", g_exact_to_inexact, 1, 0, false, "(exact->inexact num) converts num to an inexact number; (exact->inexact 3/2) = 1.5", s7_make_signature(sc, 2, sc->is_number_symbol, sc->is_number_symbol));
  sc->is_exact_symbol =              s7_define_typed_function(sc, "exact?", g_exact, 1, 0, false, "(exact? num) returns #t if num is exact (an integer or a ratio)", sc->pl_bn);
  sc->is_inexact_symbol =            s7_define_typed_function(sc, "inexact?", g_inexact, 1, 0, false, "(inexact? num) returns #t if num is inexact (neither an integer nor a ratio)", sc->pl_bn);
  sc->make_polar_symbol =            s7_define_typed_function(sc, "make-polar", g_make_polar, 2, 0, false, "(make-polar magnitude angle) returns (complex (* magnitude (cos angle)) (* magnitude (sin angle)))", s7_make_signature(sc, 3, sc->is_number_symbol, sc->is_real_symbol, sc->is_real_symbol));
#endif
  sc->random_state_to_list_symbol =  defun("random-state->list", random_state_to_list,  0, 1, false);
  sc->number_to_string_symbol =      defun("number->string",	number_to_string,	1, 1, false);
  sc->string_to_number_symbol =      defun("string->number",	string_to_number,	1, 1, false);

  sc->char_to_integer_symbol =       s7_define_typed_function(sc, "char->integer", g_char_to_integer, 1, 0, false,
                                                              "(char->integer c) converts the character c to an integer",
                                                              s7_make_signature(sc, 2, sc->is_integer_symbol, sc->is_char_symbol));
  sc->integer_to_char_symbol =       s7_define_typed_function(sc, "integer->char", g_integer_to_char, 1, 0, false,
                                                              "(integer->char i) converts the non-negative integer i to a character",
                                                              s7_make_signature(sc, 2, sc->is_char_symbol, sc->is_integer_symbol));


  sc->char_eq_symbol =               s7_define_typed_function(sc, "char=?", g_chars_are_equal, 2, 0, true,
                                                              "(char=? char ...) returns #t if all the character arguments are equal", sc->pcl_bc);
  sc->char_lt_symbol =               s7_define_typed_function(sc, "char<?", g_chars_are_less, 2, 0, true,
                                                              "(char<? char ...) returns #t if all the character arguments are increasing", sc->pcl_bc);
  sc->char_gt_symbol =               s7_define_typed_function(sc, "char>?", g_chars_are_greater, 2, 0, true,
                                                              "(char>? char ...) returns #t if all the character arguments are decreasing", sc->pcl_bc);
  sc->char_leq_symbol =              s7_define_typed_function(sc, "char<=?", g_chars_are_leq, 2, 0, true,
                                                              "(char<=? char ...) returns #t if all the character arguments are equal or increasing", sc->pcl_bc);
  sc->char_geq_symbol =              s7_define_typed_function(sc, "char>=?", g_chars_are_geq, 2, 0, true,
                                                              "(char>=? char ...) returns #t if all the character arguments are equal or decreasing", sc->pcl_bc);
  sc->char_position_symbol =         s7_define_typed_function(sc, "char-position", g_char_position, 2, 1, false,
                                                              "(char-position char-or-str str (start 0)) returns the position of the first occurrence of char in str, or #f",
                                                              s7_make_signature(sc, 4,
                                                                s7_make_signature(sc, 2, sc->is_integer_symbol, sc->not_symbol),
                                                                s7_make_signature(sc, 2, sc->is_char_symbol, sc->is_string_symbol),
                                                                sc->is_string_symbol, sc->is_integer_symbol));
  sc->string_position_symbol =       defun("string-position",	string_position,	2, 1, false);

  sc->make_string_symbol =           defun("make-string",	make_string,		1, 1, false);
  sc->string_ref_symbol =            s7_define_typed_function(sc, "string-ref", g_string_ref, 2, 0, false,
                                                                    "(string-ref str index) returns the character at the index-th element of the string str",
                                                                    s7_make_signature(sc, 3, sc->is_char_symbol, sc->is_string_symbol, sc->is_integer_symbol));
  sc->string_set_symbol =            s7_define_typed_function(sc, "string-set!", g_string_set, 3, 0, false,
                                                                    "(string-set! str index chr) sets the index-th element of the string str to the character chr",
                                                                    s7_make_signature(sc, 4, sc->is_char_symbol, sc->is_string_symbol, sc->is_integer_symbol, sc->is_char_symbol));

  sc->string_eq_symbol =             defun("string=?",		strings_are_equal,	2, 0, true);
  sc->string_lt_symbol =             defun("string<?",		strings_are_less,	2, 0, true);
  sc->string_gt_symbol =             defun("string>?",		strings_are_greater,	2, 0, true);
  sc->string_leq_symbol =            defun("string<=?",	        strings_are_leq,	2, 0, true);
  sc->string_geq_symbol =            defun("string>=?",	        strings_are_geq,	2, 0, true);

#if !WITH_PURE_S7
  sc->string_fill_symbol =           defun("string-fill!",	string_fill,		2, 2, false);
  sc->list_to_string_symbol =        defun("list->string",	list_to_string,		1, 0, false);
  sc->string_length_symbol =         s7_define_typed_function(sc, "string-length", g_string_length, 1, 0, false, "(string-length str) returns the length of str.", s7_make_signature(sc, 2, sc->is_integer_symbol, sc->is_string_symbol));
  sc->string_to_list_symbol =        defun("string->list",	string_to_list,		1, 2, false);
#endif
  sc->string_copy_symbol =           defun("string-copy",	string_copy,		1, 3, false);

  sc->string_append_symbol =         defun("string-append",	string_append,		0, 0, true);
  sc->substring_symbol =             defun("substring",	        substring,		1, 2, false);
  sc->substring_uncopied_symbol =    defun("substring-uncopied",substring_uncopied,	1, 2, false);
  sc->string_symbol =                defun("string",		string,			0, 0, true);
  sc->object_to_string_symbol =      defun("object->string",	object_to_string,	1, 2, false);
  s7_define_function(sc, "s7-set-bignum-hooks!", g_set_bignum_hooks, 3, 0, false, "(s7-set-bignum-hooks! type-sym from-str write-fn) registers bignum hooks");
  s7_define_function(sc, "s7-bignum-enabled?", g_is_bignum_enabled, 0, 0, false, "(s7-bignum-enabled?) returns #t if bignum mode is enabled");

  sc->format_symbol =                defun("format",		format,			1, 0, true);
  sc->object_to_let_symbol =         defun("object->let",	object_to_let,	        1, 0, false);

  sc->cons_symbol =                  defun("cons",		cons,			2, 0, false); set_is_saver(sc->cons_symbol);
  sc->car_symbol =                   defun("car",		car,			1, 0, false);
  sc->cdr_symbol =                   defun("cdr",		cdr,			1, 0, false);
  sc->set_car_symbol =               defun("set-car!",		set_car,		2, 0, false);
  sc->set_cdr_symbol =               defun("set-cdr!",	        set_cdr,		2, 0, false);
  sc->caar_symbol =                  defun("caar",		caar,			1, 0, false);
  sc->cadr_symbol =                  defun("cadr",		cadr,			1, 0, false);
  sc->cdar_symbol =                  defun("cdar",		cdar,			1, 0, false);
  sc->cddr_symbol =                  defun("cddr",		cddr,			1, 0, false);
  sc->caaar_symbol =                 defun("caaar",		caaar,			1, 0, false);
  sc->caadr_symbol =                 defun("caadr",		caadr,			1, 0, false);
  sc->cadar_symbol =                 defun("cadar",		cadar,			1, 0, false);
  sc->cdaar_symbol =                 defun("cdaar",		cdaar,			1, 0, false);
  sc->caddr_symbol =                 defun("caddr",		caddr,			1, 0, false);
  sc->cdddr_symbol =                 defun("cdddr",		cdddr,			1, 0, false);
  sc->cdadr_symbol =                 defun("cdadr",		cdadr,			1, 0, false);
  sc->cddar_symbol =                 defun("cddar",		cddar,			1, 0, false);
  sc->caaaar_symbol =                defun("caaaar",		caaaar,			1, 0, false);
  sc->caaadr_symbol =                defun("caaadr",		caaadr,			1, 0, false);
  sc->caadar_symbol =                defun("caadar",		caadar,			1, 0, false);
  sc->cadaar_symbol =                defun("cadaar",		cadaar,			1, 0, false);
  sc->caaddr_symbol =                defun("caaddr",		caaddr,			1, 0, false);
  sc->cadddr_symbol =                defun("cadddr",		cadddr,			1, 0, false);
  sc->cadadr_symbol =                defun("cadadr",		cadadr,			1, 0, false);
  sc->caddar_symbol =                defun("caddar",		caddar,			1, 0, false);
  sc->cdaaar_symbol =                defun("cdaaar",		cdaaar,			1, 0, false);
  sc->cdaadr_symbol =                defun("cdaadr",		cdaadr,			1, 0, false);
  sc->cdadar_symbol =                defun("cdadar",		cdadar,			1, 0, false);
  sc->cddaar_symbol =                defun("cddaar",		cddaar,			1, 0, false);
  sc->cdaddr_symbol =                defun("cdaddr",		cdaddr,			1, 0, false);
  sc->cddddr_symbol =                defun("cddddr",		cddddr,			1, 0, false);
  sc->cddadr_symbol =                defun("cddadr",		cddadr,			1, 0, false);
  sc->cdddar_symbol =                defun("cdddar",		cdddar,			1, 0, false);

  sc->assq_symbol =                  defun("assq",		assq,			2, 0, false);
  sc->assv_symbol =                  defun("assv",		assv,			2, 0, false);
  sc->assoc_symbol =                 semisafe_defun("assoc",	assoc,			2, 1, false);
  sc->memq_symbol =                  defun("memq",		memq,			2, 0, false);
  sc->memv_symbol =                  defun("memv",		memv,			2, 0, false);
  sc->member_symbol =                semisafe_defun("member",	member,			2, 1, false);

  sc->list_symbol =                  defun("list",		list,			0, 0, true); set_is_saver(sc->list_symbol);
  sc->list_ref_symbol =              defun("list-ref",		list_ref,		2, 0, true);
  sc->list_set_symbol =              defun("list-set!",	        list_set,		3, 0, true);
  sc->list_tail_symbol =             defun("list-tail",	        list_tail,		2, 0, false);
  sc->make_list_symbol =             defun("make-list",  	make_list,		1, 1, false); set_is_saver(sc->make_list_symbol);

  s7_define_semisafe_typed_function(sc, "g_filter", g_filter, 2, 0, false, H_filter, Q_filter);

  s7_define_semisafe_typed_function(sc, "g_find", g_find, 2, 0, false, H_find, Q_find);

  s7_define_semisafe_typed_function(sc, "g_any", g_any, 2, 0, false, H_any, Q_any);

  s7_define_semisafe_typed_function(sc, "g_every", g_every, 2, 0, false, H_every, Q_every);

  s7_define_semisafe_typed_function(sc, "g_count", g_count, 2, 0, true, H_count, Q_count);

  s7_define_semisafe_typed_function(sc, "g_list_index", g_list_index, 2, 0, true, H_list_index, Q_list_index);

  s7_define_semisafe_typed_function(sc, "g_fold", g_fold, 3, 0, false, H_fold, Q_fold);

  s7_define_semisafe_typed_function(sc, "g_fold_right", g_fold_right, 3, 0, false, H_fold_right, Q_fold_right);

  s7_define_semisafe_typed_function(sc, "g_take", g_take, 2, 0, false, H_take, Q_take);

  /* take-right can return the non-pair tail of a dotted list, hence the #t return signature */
  s7_define_semisafe_typed_function(sc, "g_take_right", g_take_right, 2, 0, false, H_take_right, Q_take_right);

  s7_define_semisafe_typed_function(sc, "g_drop_right", g_drop_right, 2, 0, false, H_drop_right, Q_drop_right);

  s7_define_semisafe_typed_function(sc, "g_vector_filter", g_vector_filter, 2, 0, false, H_vector_filter, Q_vector_filter);

  sc->length_symbol =                defun("length",		length,			1, 0, false);
  sc->copy_symbol =                  defun("copy",		copy,			1, 3, false);
  /* set_is_definer(sc->copy_symbol); */ /* (copy (inlet 'a 1) (curlet)), but this check needs to be smarter */
  sc->fill_symbol =                  defun("fill!",		fill,			2, 2, false);
  sc->reverse_symbol =               defun("reverse",		reverse,		1, 0, false);
  sc->reverseb_symbol =              defun("reverse!",		reverse_in_place,	1, 0, false);
  sc->sort_symbol =                  unsafe_defun("sort!",      sort, 	                2, 0, false); /* not semisafe! */
  sc->append_symbol =                defun("append",		append,			0, 0, true);

#if !WITH_PURE_S7
  sc->vector_append_symbol =         defun("vector-append",	vector_append,		0, 0, true);
  #define H_list_to_vector "(list->vector lst) returns a vector containing the elements of lst; (apply vector lst)"
  #define Q_list_to_vector s7_make_signature(sc, 2, sc->is_vector_symbol, sc->is_proper_list_symbol)
  sc->list_to_vector_symbol =        defun("list->vector",	list_to_vector,		1, 0, false);
  sc->vector_fill_symbol =           defun("vector-fill!",	vector_fill,		2, 2, false);
  #define H_vector_length "(vector-length v) returns the length of vector v"
  #define Q_vector_length s7_make_signature(sc, 2, sc->is_integer_symbol, sc->is_vector_symbol)
  sc->vector_length_symbol =         defun("vector-length",	vector_length,		1, 0, false);
  sc->vector_to_list_symbol =        defun("vector->list",	vector_to_list,		1, 2, false);
#else
  sc->vector_append_symbol = sc->append_symbol;
  sc->vector_fill_symbol = sc->fill_symbol;
  sc->string_fill_symbol = sc->fill_symbol;
#endif
  sc->vector_ref_symbol =            defun("vector-ref",	vector_ref,		2, 0, true);
  sc->vector_set_symbol =            defun("vector-set!",	vector_set,		3, 0, true);
  sc->vector_dimension_symbol =      defun("vector-dimension",  vector_dimension,	2, 0, false);
  sc->vector_dimensions_symbol =     defun("vector-dimensions", vector_dimensions,	1, 0, false);
  sc->vector_rank_symbol =           defun("vector-rank",       vector_rank,	        1, 0, false);
  sc->make_vector_symbol =           defun("make-vector",	make_vector,		1, 2, false); set_is_saver(sc->make_vector_symbol);
  sc->vector_symbol =                defun("vector",		vector,			0, 0, true);  set_is_saver(sc->vector_symbol);
  sc->vector_typer_symbol =          defun("vector-typer",      vector_typer,	        1, 0, false);

  sc->subvector_symbol =             defun("subvector",         subvector,	        1, 3, false); set_is_saver(sc->subvector_symbol);
  sc->subvector_position_symbol =    defun("subvector-position", subvector_position,    1, 0, false);
  sc->subvector_vector_symbol =      defun("subvector-vector",  subvector_vector,       1, 0, false);

  sc->float_vector_symbol =          defun("float-vector",	float_vector,		0, 0, true);
  sc->make_float_vector_symbol =     defun("make-float-vector", make_float_vector,	1, 1, false);
  sc->float_vector_set_symbol =      defun("float-vector-set!", float_vector_set,	3, 0, true);
  sc->float_vector_ref_symbol =      defun("float-vector-ref",  float_vector_ref,	2, 0, true);

  sc->complex_vector_symbol =        defun("complex-vector",	complex_vector,		0, 0, true);
  sc->make_complex_vector_symbol =   defun("make-complex-vector", make_complex_vector,	1, 1, false);
  sc->complex_vector_set_symbol =    defun("complex-vector-set!", complex_vector_set,	3, 0, true);
  sc->complex_vector_ref_symbol =    defun("complex-vector-ref",  complex_vector_ref,	2, 0, true);

  sc->int_vector_symbol =            defun("int-vector",	int_vector,		0, 0, true);
  sc->make_int_vector_symbol =       defun("make-int-vector",	make_int_vector,	1, 1, false);
  sc->int_vector_set_symbol =        defun("int-vector-set!",	int_vector_set,		3, 0, true);
  sc->int_vector_ref_symbol =        defun("int-vector-ref",	int_vector_ref,		2, 0, true);

  sc->byte_vector_symbol =           defun("byte-vector",	byte_vector,		0, 0, true);
  sc->make_byte_vector_symbol =      defun("make-byte-vector",  make_byte_vector,	1, 1, false);
  sc->byte_vector_ref_symbol =       defun("byte-vector-ref",	byte_vector_ref,        2, 0, true);
  sc->byte_vector_set_symbol =       defun("byte-vector-set!",	byte_vector_set,	3, 0, true);
  sc->string_to_byte_vector_symbol = defun("string->byte-vector", string_to_byte_vector, 1, 0, false);
  sc->byte_vector_to_string_symbol = defun("byte-vector->string", byte_vector_to_string, 1, 0, false);

  sc->hash_table_symbol =            defun("hash-table",	hash_table,		0, 0, true);
  set_has_even_args(global_value(sc->hash_table_symbol));
  set_is_saver(sc->hash_table_symbol);
  sc->make_hash_table_symbol =       defun("s7-make-hash-table",	make_hash_table,	0, 3, false);
  sc->make_weak_hash_table_symbol =  defun("make-weak-hash-table", make_weak_hash_table,0, 3, false);
  sc->weak_hash_table_symbol =       defun("weak-hash-table",   weak_hash_table,        0, 0, true);
  set_has_even_args(global_value(sc->weak_hash_table_symbol));
  set_is_saver(sc->weak_hash_table_symbol);
  sc->hash_table_ref_symbol =        defun("hash-table-ref",	hash_table_ref,		2, 0, true);
  sc->hash_table_set_symbol =        defun("s7-hash-table-set!",	hash_table_set,		3, 0, false);
  sc->hash_table_size_symbol =    defun("hash-table-size", hash_table_size,	1, 0, false);
  sc->hash_code_symbol =             defun("hash-code",         hash_code,              1, 1, false);
  sc->dummy_equal_hash_table = make_dummy_hash_table(sc);
  sc->hash_table_key_typer_symbol =  defun("hash-table-key-typer", hash_table_key_typer, 1, 0, false);
  sc->hash_table_value_typer_symbol = defun("hash-table-value-typer", hash_table_value_typer, 1, 0, false);

  sc->cyclic_sequences_symbol =      defun("cyclic-sequences",  cyclic_sequences,	1, 0, false);
  sc->call_cc_symbol =               semisafe_defun("call/cc",	call_cc,		1, 0, false);
  sc->call_with_current_continuation_symbol = semisafe_defun("call-with-current-continuation", call_cc, 1, 0, false);
  sc->call_with_exit_symbol =        semisafe_defun("call-with-exit", call_with_exit,   1, 0, false); /* semisafe: see t101-6.scm, apply on stack */

  sc->load_symbol =                  semisafe_defun("load",	load,			1, 1, false);
  sc->autoload_symbol =              defun("autoload",	        autoload,		2, 0, false);
  sc->eval_symbol =                  semisafe_defun("eval",	eval,			1, 1, false); set_func_is_definer(sc->eval_symbol);
  sc->eval_string_symbol =           semisafe_defun("eval-string", eval_string,		1, 1, false); set_func_is_definer(sc->eval_string_symbol);
  sc->apply_symbol =                 unsafe_defun("apply",      apply,			1, 0, true); /* not semisafe */
  set_func_is_definer(sc->apply_symbol);
  /* yow... (apply (inlet) (f)) in do body where (f) returns '(define...) -- see s7test.scm under apply
   *   perhaps better: if closure returns a definer in some way set its name as a definer? even this is not fool-proof
   */

  sc->for_each_symbol =              semisafe_defun("for-each",	for_each,		2, 0, true);
  sc->map_symbol =                   semisafe_defun("map",	map,			2, 0, true);
  sc->dynamic_wind_symbol =          semisafe_defun("dynamic-wind", dynamic_wind,       3, 0, false);
  sc->dynamic_unwind_symbol =        semisafe_defun("dynamic-unwind", dynamic_unwind,   2, 1, false);
  sc->catch_symbol =                 semisafe_defun("catch",	catch,			3, 0, false);
  sc->throw_symbol =                 semisafe_defun("throw",	throw,			1, 0, true); /* was unsafe 29-Mar-25 (also error) */
  sc->error_symbol =                 semisafe_defun("error",	error,			1, 0, true); /* was 0,0 -- 1-Aug-22 */
  /* unsafe example: catch if macro as error handler, (define-macro (m . args) `(apply ,(car args) ',(cadr args))) (catch #t (lambda () (error abs -1)) m) */
  sc->stacktrace_symbol =            defun("stacktrace",	stacktrace,		0, 5, false);

  /* sc->values_symbol = */          unsafe_defun("values",	values,			0, 0, true); set_is_saver(sc->values_symbol);
  /* calling values a saver rather than translucent slows down tmv.scm by about 6% */
  /* values_symbol set above for signatures, not semisafe! -- many errors in s7test */
  /* set_immutable(c_function_setter(global_value(sc->values_symbol))); */ /* not needed, I think */

  /* quasiquote helper funcs */
#if WITH_IMMUTABLE_UNQUOTE
  sc->unquote_symbol =               make_symbol(sc, "<unquote>", 9); set_immutable(sc->unquote_symbol);
#else
  sc->unquote_symbol =               make_symbol(sc, "unquote", 7);
#endif
  sc->qq_append_symbol =             defun("<list*>",           qq_append,		2, 0, false); set_is_saver(sc->qq_append_symbol); /* occurs via quasiquote as #_<list*> */
  sc->apply_values_symbol =          unsafe_defun("apply-values", apply_values,         0, 1, false); set_is_saver(sc->apply_values_symbol);
  sc->list_values_symbol =           defun("list-values",       list_values,            0, 0, true);  set_is_saver(sc->list_values_symbol);
  copy_initial_value(sc, sc->apply_values_symbol);
  copy_initial_value(sc, sc->list_values_symbol);
  copy_initial_value(sc, sc->list_to_vector_symbol);
  /* are these three names necessary? */

  sc->documentation_symbol =         defun("documentation",     documentation,          1, 0, false);
  sc->signature_symbol =             defun("signature",         signature,	        1, 0, false);
  sc->help_symbol =                  defun("help",		help,			1, 0, false);
  sc->procedure_source_symbol =      defun("procedure-source",  procedure_source,	1, 0, false);
  sc->procedure_arglist_symbol =     defun("procedure-arglist", procedure_arglist,      1, 0, false);
  sc->funclet_symbol =               defun("funclet",		funclet,		1, 0, false);
  sc->_function__symbol =            defun("*function*",        function,	        0, 2, false);
  sc->dilambda_symbol =              defun("dilambda",          dilambda,               2, 0, false);
  {
    s7_pointer get_func;
    get_func = s7_typed_dilambda(sc, "setter", g_setter, 1, 1, g_set_setter, 2, 1, H_setter, Q_setter, NULL);
    set_immutable(c_function_setter(get_func));
  }
  sc->arity_symbol =                 defun("arity",		arity,			1, 0, false);
  sc->is_aritable_symbol =           defun("aritable?",	        is_aritable,		2, 0, false);

  sc->is_eq_symbol =                 defun("eq?",		is_eq,			2, 0, false);
  sc->is_eqv_symbol =                defun("eqv?",		is_eqv,			2, 0, false);
  sc->is_equal_symbol =              defun("equal?",		is_equal,		2, 0, false);
  sc->is_equivalent_symbol =         defun("equivalent?",	is_equivalent,	2, 0, false);
  sc->type_of_symbol =               defun("type-of",		type_of,		1, 0, false);

  sc->gc_symbol =                    semisafe_defun("gc",	gc,			0, 1, false);
                                     defun("emergency-exit",	emergency_exit,		0, 1, false);
  sc->exit_symbol =                  defun("exit",		exit,			0, 2, false);

#if WITH_GCC
  s7_define_function(sc, "abort", g_abort, 0, 0, false, "drop into gdb I hope");
#endif
#if S7_DEBUGGING
  defun("heap-scan", heap_scan, 1, 0, false);
  defun("heap-analyze", heap_analyze, 0, 0, false);
  defun("heap-holder", heap_holder, 1, 0, false);
  defun("heap-holders", heap_holders, 1, 0, false);

  defun("show-stack", show_stack, 0, 1, false);
  defun("show-op-stack", show_op_stack, 0, 0, false);
  defun("op-stack?", is_op_stack, 0, 0, false);
#endif
  s7_define_function(sc, "s7-optimize", g_optimize, 1, 0, false, "short-term debugging aid");
  sc->c_object_set_function = s7_make_safe_function(sc, "#<c-object-setter>", g_c_object_set, 1, 0, true, "c-object setter");
  /* c_function_set_signature(sc->c_object_set_function, s7_make_circular_signature(sc, 2, 3, sc->T, sc->is_c_object_symbol, sc->T)); */

  set_scope_safe(global_value(sc->call_with_input_string_symbol));
  set_scope_safe(global_value(sc->call_with_input_file_symbol));
  set_scope_safe(global_value(sc->call_with_output_string_symbol));
  set_scope_safe(global_value(sc->call_with_output_file_symbol));
  set_scope_safe(global_value(sc->with_input_from_string_symbol));
  set_scope_safe(global_value(sc->with_input_from_file_symbol));
  set_scope_safe(global_value(sc->with_output_to_string_symbol));
  set_scope_safe(global_value(sc->with_output_to_file_symbol));
  set_maybe_safe(global_value(sc->assoc_symbol));
  set_scope_safe(global_value(sc->assoc_symbol));
  set_maybe_safe(global_value(sc->member_symbol));
  set_scope_safe(global_value(sc->member_symbol));
  set_scope_safe(global_value(sc->sort_symbol));
  set_scope_safe(global_value(sc->call_with_exit_symbol));
  set_scope_safe(global_value(sc->for_each_symbol));
  set_maybe_safe(global_value(sc->for_each_symbol));
  set_scope_safe(global_value(sc->map_symbol));
  set_maybe_safe(global_value(sc->map_symbol));
  /* dynamic-wind is not scope-safe: an enclosing let could otherwise be
   * optimized into reusing a semipermanent let (OP_LET_*_OLD). If dynamic-wind
   * is called nestedly / re-entrantly, the inner invocation overwrites the
   * semipermanent let's slots in-place, causing the outer after-thunk to
   * observe the inner values rather than its own captured values (#1514).
   */
  set_scope_safe(global_value(sc->catch_symbol));
  set_scope_safe(global_value(sc->throw_symbol));
  set_scope_safe(global_value(sc->error_symbol));
  set_scope_safe(global_value(sc->apply_values_symbol));

  sc->tree_leaves_symbol =    defun("tree-leaves",   tree_leaves,    1, 0, false);
  sc->tree_memq_symbol =      defun("tree-memq?",    tree_memq,      2, 0, false);
  sc->tree_member_symbol =    defun("tree-member?",  tree_member,    2, 1, false);
  sc->tree_set_memq_symbol =  defun("tree-set-memq", tree_set_memq,  2, 0, false);
  sc->tree_count_symbol =     defun("tree-count",    tree_count,     2, 1, false);
  sc->tree_is_cyclic_symbol = defun("tree-cyclic?",  tree_is_cyclic, 1, 0, false);

  sc->hook_functions_symbol = defun("hook-functions", hook_functions, 1, 0, false);

  sc->quasiquote_symbol = s7_define_macro(sc, "quasiquote", g_quasiquote, 1, 0, false, H_quasiquote); /* is this considered syntax? r7rs says yes; also unquote */
  copy_initial_value(sc, sc->quasiquote_symbol);
  sc->quasiquote_function = initial_value(sc->quasiquote_symbol);

  sc->reader_cond_symbol = s7_define_expansion(sc, "reader-cond", g_reader_cond, 1, 0, true, H_reader_cond);
#if !WITH_PURE_S7
  sc->cond_expand_symbol = s7_define_expansion(sc, "cond-expand", g_cond_expand, 1, 0, true, H_cond_expand);
#endif

#if WITH_R7RS
  sc->r7rs_inited = false;
  sc->global_is_eq = global_value(sc->is_eq_symbol); /* for later restore ('r7rs -> 's7) */
  sc->global_memq = global_value(sc->memq_symbol);
  sc->global_assq = global_value(sc->assq_symbol);
  sc->initial_is_eq = initial_value(sc->is_eq_symbol);
  sc->initial_memq = initial_value(sc->memq_symbol);
  sc->initial_assq = initial_value(sc->assq_symbol);
#endif

  sc->profile_in_symbol = unsafe_defun("profile-in", profile_in, 2, 0, false); /* calls dynamic-unwind */
  sc->profile_out = NULL;

  /* -------- *features* -------- */
  sc->features_symbol = s7_define_variable_with_documentation(sc, "*features*", sc->nil, "list of currently available features ('complex-numbers, etc)");
  s7_set_setter(sc, sc->features_symbol, sc->features_setter = s7_make_safe_function(sc, "#<set-*features*>", g_features_set, 2, 0, false, "*features* setter"));

  /* -------- *load-path* -------- */
  sc->load_path_symbol = s7_define_variable_with_documentation(sc, "*load-path*", sc->nil, /* list_1(sc, make_string_with_length(sc, ".", 1)), */ /* not plist! */
			   "*load-path* is a list of directories (strings) that the load function searches if it is passed an incomplete file name");
  s7_set_setter(sc, sc->load_path_symbol, s7_make_safe_function(sc, "#<set-*load-path*>", g_load_path_set, 2, 0, false, "*load-path* setter"));

#ifdef CLOAD_DIR
  sc->cload_directory_symbol = s7_define_variable(sc, "*cload-directory*", s7_make_string(sc, (char *)CLOAD_DIR));
  s7_add_to_load_path(sc, (const char *)CLOAD_DIR);
#else
  sc->cload_directory_symbol = s7_define_variable(sc, "*cload-directory*", nil_string);
#endif
  s7_set_setter(sc, sc->cload_directory_symbol,
		s7_make_safe_function(sc, "#<set-*cload-directory*>", g_cload_directory_set, 2, 0, false, "*cload-directory* setter"));

  /* -------- *autoload* -------- this pretends to be a hash-table or environment, but it's actually a function */
  sc->autoloader_symbol = s7_define_typed_function(sc, "*autoload*", g_autoloader, 1, 0, false, H_autoloader, Q_autoloader);
  c_function_set_setter(global_value(sc->autoloader_symbol), global_value(sc->autoload_symbol)); /* (set! (*autoload* x) y) */

  sc->libraries_symbol = s7_define_variable_with_documentation(sc, "*libraries*", sc->nil, "list of currently loaded libraries (libc.scm, etc)");
  s7_set_setter(sc, sc->libraries_symbol, s7_make_safe_function(sc, "#<set-*libraries*>", g_libraries_set, 2, 0, false, "*libraries* setter"));

  s7_autoload(sc, make_symbol(sc, "cload.scm", 9),        s7_make_semipermanent_string(sc, "cload.scm"));
  s7_autoload(sc, make_symbol(sc, "lint.scm", 8),         s7_make_semipermanent_string(sc, "lint.scm"));
  s7_autoload(sc, make_symbol(sc, "stuff.scm", 9),        s7_make_semipermanent_string(sc, "stuff.scm"));
  s7_autoload(sc, make_symbol(sc, "mockery.scm", 11),     s7_make_semipermanent_string(sc, "mockery.scm"));
  s7_autoload(sc, make_symbol(sc, "write.scm", 9),        s7_make_semipermanent_string(sc, "write.scm"));
  s7_autoload(sc, make_symbol(sc, "reactive.scm", 12),    s7_make_semipermanent_string(sc, "reactive.scm"));
  s7_autoload(sc, make_symbol(sc, "repl.scm", 8),         s7_make_semipermanent_string(sc, "repl.scm"));
  s7_autoload(sc, make_symbol(sc, "r7rs.scm", 8),         s7_make_semipermanent_string(sc, "r7rs.scm"));
  s7_autoload(sc, make_symbol(sc, "profile.scm", 11),     s7_make_semipermanent_string(sc, "profile.scm"));
  s7_autoload(sc, make_symbol(sc, "debug.scm", 9),        s7_make_semipermanent_string(sc, "debug.scm"));
  s7_autoload(sc, make_symbol(sc, "case.scm", 8),         s7_make_semipermanent_string(sc, "case.scm"));

  s7_autoload(sc, make_symbol(sc, "libc.scm", 8),         s7_make_semipermanent_string(sc, "libc.scm"));
  s7_autoload(sc, make_symbol(sc, "libm.scm", 8),         s7_make_semipermanent_string(sc, "libm.scm"));    /* repl.scm adds *libm* */
  s7_autoload(sc, make_symbol(sc, "libdl.scm", 9),        s7_make_semipermanent_string(sc, "libdl.scm"));
  s7_autoload(sc, make_symbol(sc, "libgsl.scm", 10),      s7_make_semipermanent_string(sc, "libgsl.scm"));  /* repl.scm adds *libgsl* -- why? */
  s7_autoload(sc, make_symbol(sc, "libgdbm.scm", 11),     s7_make_semipermanent_string(sc, "libgdbm.scm"));
  s7_autoload(sc, make_symbol(sc, "libutf8proc.scm", 15), s7_make_semipermanent_string(sc, "libutf8proc.scm"));

  sc->require_symbol = s7_define_macro(sc, "require", g_require, 1, 0, true, H_require);
  sc->stacktrace_defaults = s7_list(sc, 5, small_int(ST_MAX_FRAMES), small_int(ST_CODE_COLS),
				    small_int(ST_TOTAL_COLS), small_int(ST_NOTES_START_COL), (ST_AS_COMMENT) ? sc->T : sc->F);

  /* -------- *#readers* -------- */
  {
    s7_pointer sym = s7_define_variable_with_documentation(sc, "*#readers*", sc->nil, "list of current reader macros");
    sc->sharp_readers = global_slot(sym);
    s7_set_setter(sc, sym, s7_make_safe_function(sc, "#<set-*#readers*>", g_sharp_readers_set, 2, 0, false, "*#readers* setter"));
  }
  sc->local_documentation_symbol = make_symbol(sc, "+documentation+", 15);
  sc->local_signature_symbol =     make_symbol(sc, "+signature+", 11);
  sc->local_setter_symbol =        make_symbol(sc, "+setter+", 8);
  sc->local_iterator_symbol =      make_symbol(sc, "+iterator+", 10);

  init_features(sc);
  init_setters(sc);
}

#if !MS_WINDOWS
pthread_mutex_t init_lock = PTHREAD_MUTEX_INITIALIZER;
#endif

s7_pointer s7i_star_alloc_pointer(s7_scheme *sc) { return (s7_pointer)alloc_pointer(sc); }
bool s7i_star_number_sep_char(char c) { return t_number_separator_p[(uint8_t)c]; }
s7_pointer s7i_star_profile_out_fn(s7_scheme *sc, s7_pointer args) { return g_profile_out(sc, args); }

/* -------------------------------- s7_free -------------------------------- */

/* -------------------------------- repl -------------------------------- */
#ifndef USE_SND
  #define USE_SND 0
#endif
#ifndef WITH_MAIN
  #define WITH_MAIN 0
#endif

#if WITH_MAIN && WITH_NOTCURSES
  #include "nrepl.c"
  /* gcc -o nrepl s7.c -O2 -I. -Wl,-export-dynamic -lm -ldl -DWITH_MAIN -DWITH_NOTCURSES -lnotcurses-core */
#else

#if WITH_MAIN && (!USE_SND)

#if (!MS_WINDOWS) && WITH_C_LOADER
static char *realdir(const char *filename) /* this code courtesy Lassi Kortela 4-Nov-19 */
{
  char *path;
  char *p;
  /* s7_repl wants to load libc_s7.o (for tcsetattr et al), but if it is started in a directory other than the libc_s7.so
   *   directory, it fails (it tries to build the library but that requires s7.h and libc.scm).  So here we are trying to
   *   guess the libc_s7 directory from the command line program name.  This can't work in general, but it works often
   *   enough to be worth the effort.  If S7_LOAD_PATH is set, it is used instead.
   */
  if (!strchr(filename, '/'))
    return(NULL);

  if (!(path = realpath(filename, NULL))) /* in Windows maybe GetModuleFileName(NULL, buffer, buffer_size) */
    {
      fprintf(stderr, "%s: %s\n", strerror(errno), filename);
      exit(2);
    }
  if (!(p = strrchr(path, '/')))
    {
      free(path);
      fprintf(stderr, "please provide the full pathname for %s\n", filename);
      exit(2);
    }
  if (p > path) *p = '\0'; else p[1] = 0;
  return(path);
}
#endif

int main(int argc, char **argv)
{
  s7_scheme *sc = s7_init();
  fprintf(stderr, "s7: %s\n", S7_DATE);

  if (argc == 2)
    {
      fprintf(stderr, "load %s\n", argv[1]);
      if (!s7_load(sc, argv[1]))
	{
	  fprintf(stderr, "can't load %s\n", argv[1]);
	  return(2);
	}}
  else
    {
#if MS_WINDOWS || (!WITH_C_LOADER) || ((defined(__linux__)) && (!defined(__GLIBC__))) /* musl? */
      dumb_repl(sc);
#else
  #ifdef S7_LOAD_PATH
      s7_add_to_load_path(sc, S7_LOAD_PATH);
  #else
      char *dir = realdir(argv[0]);
      if (dir)
	{
	  s7_add_to_load_path(sc, dir);
	  free(dir);
	}
  #endif
      s7_repl(sc);
#endif
    }
  return(0);
}

/* in Linux:  gcc s7.c -o repl -DWITH_MAIN -I. -O2 -g -ldl -lm -Wl,-export-dynamic ; also need libc.scm cload.scm repl.scm to get a decent repl
 * in *BSD:   gcc s7.c -o repl -DWITH_MAIN -I. -O2 -g -lm -Wl,-export-dynamic
 * in OSX:    clang s7.c -o repl -DWITH_MAIN -I. -O2 -g -lm
 * in msys2:  gcc s7.c -o s7 -DWITH_MAIN -I. -O2 -g -ldl -lm -Wl,-export-all-symbols,--out-implib,s7.lib
 * for tcc:   tcc -o s7 s7.c -I. -lm -DWITH_MAIN -ldl -rdynamic -DWITH_C_LOADER
 * for nrepl: gcc s7.c -o repl -DWITH_MAIN -DWITH_NOTCURSES -I. -O2 -g -lnotcurses-core -ldl -lm -Wl,-export-dynamic
 * according to callgrind, clang is noticeably slower than gcc
 *
 * (s7.c compile time 49 secs on x86 Linux, 16 secs on M4 OSX)
 * musl works, but there is some problem in libgsl.scm with gsl/gsl_blas.h I think
 *
 * g++ s7.c -c -I. -g -O2 -Wall -Wextra -Wno-unused-parameter -Wno-implicit-fallthrough
 * valgrind --leak-check=full --show-reachable=no --suppressions=/home/bil/cl/free.supp repl s7test.scm
 * addr2line -e repl 0xd7237 -> s7.c:29697
 * 6-May-25: cloc: blank 8773, comment 4007, code 88585, [gmp: ~5600, s7_debugging: ~2900 see search.scm] -> ca 80000 lines of code normally
 */
#endif
#endif

/* ----------------------------------------------
 *             19.0   21.0   23.0   25.0   25.4
 * ----------------------------------------------
 * tpeak        148    114    105    109    110
 * tref        1081    687    459    412    405
 * tlimit      3936   5371   5371    783    774
 * index              1016    967    988    987   998
 * tmock              1145   1042   1031   1033
 * tvect       3408   2464   1669   1457   1482
 * thook       7651   ----   2030   1731   1744
 * tauto                     2048   1760   1792
 * texit                     3094   3093   1831
 * lt          2222   2172   2185   1892   1896
 * s7test             1831   1829   1849   1913  1925
 * dup                3788   2239   2012   1989  2003 [bool_optimize]
 * tread              2421   2408   2241   2251
 * tcopy              5546   2375   2352   2358
 * tload                     2404   2506   2679  2694
 * trclo       8248   2782   2634   2499   2490
 * fbench      2933   2583   2430   2536   2545
 * tmat               3042   2578   2522   2624  2634
 * tsort       3683   3104   2804   2858   2857
 * titer       4550   3349   2985   2917   2929
 * tio                3752   3620   3127   3135
 * tbit        3836   3305   3261   3181   3186
 * tobj               3970   3577   3434   3453
 * teq                4045   3486   3556   3564
 * tmac               4373   4193   4024   3948
 * tcomplex           3869   3844   4215   4212
 * tcase              4793   4430   4376   4387
 * tmap               8774   4541   4380   4375
 * tlet        11.0   6974   5980   4470   4478
 * tfft               7729   4476   4538   4585  4576
 * tshoot             5447   5055   4833   4836
 * tstar              7121   5565   5237   5249  5260 [starlet_set_1]
 * tnum               6013   5396   5402   5394
 * concordance 10.0   6095   5165   5345   5422
 * tlist       9219   7546   6240   5770   5793
 * tari        14.3   12.5   6662   6292   5997  6085 [gc opt_if_b7p opt_p_pi_ss_fvref_direct]
 * trec        19.6   6980   6656   6015   6074
 * tgsl               7802   6282   6208   6221
 * tset                      6260   6278   6284
 * tleft       12.2   9753   7331   6393   6419
 * tmisc                     7614   7130   7131
 * tgc                10.4   7579   7619   7659
 * tclo               8025   8809   7627   7657
 * tlamb                     8003   7920   7926
 * tform                     9992   9626   9034
 * thash              11.7   9479   9283   9192
 * cb          12.9   11.0   9564   9657   9667
 * tmap-hash                        10.3   10.2
 * tgen               11.4   12.1   12.4   12.5  12.6 [malloc?]
 * tall        15.9   15.6   15.6   15.1   15.1
 * timp               24.4   19.6   15.5   15.6
 * tmv                21.9   20.7   16.6   17.7
 * calls              37.5   37.5   37.1   37.4  38.4 [unknown: mus_tap_dpd negate_p_p mus_rand_interp mus_table_lookup_dv -> 0]
 * sg                        55.8   55.3   55.4  56.4 [same?]
 * tbig              175.8  148.1  145.5  145.2
 * ----------------------------------------------
 *
 * t883 -> s7test:
 *    (define (f11) (do ((x 3) (y 2) (i 0 (+ i 1))) ((= i 2) x) (set! x (make-int-vector x y)))): opt_p_ii_ss
 *        not an integer but an int-vector (debugger), but if run #i(2 2 2)!!
 *    type mixup above to t725, if loop_end large -> opt?
 *    maybe no b_i_s if func not restricted to int arg, or if only ints in expr (b_d_s -> b_D_s if float+int as above)
 *
 * if safe func + s7_value -> sc->code clobbered error -- can we use this to warn user? this is misleading -- not itself a bug (apply_mv).
 *   in s7test we're using unsafe functions here even though they claim to be safe, why does the safe case work?
 *   bits for values/eval/eval_c/load_c + flag set if encountered, report if safe_proc (see unsafe-s7.c) but how to avoid check if s7_eval from scheme eval?
 *     use wrappers
 *
 * tmethod? why the (quote ...) in t725 output (not '...)
 *
 * (*s7* scheme-version) possible unnecessary load_string/inits, check #_ funcs via t884, lint
 *   r7rs: string-copy needs to be protected/restored, as does delay, rtst->s7test
 *         problematic: guard (wrong return type)
 *         promise.scm has tests, provide for local?
 *         #;<> is supposed to return nothing(?), what is #;#;? #;3 reads more than it should
 *
 * build-in a repl as in nrepl, so WITH_MAIN is less stupid, maybe nrepl if not too onerous
 *    repl.scm is ca 4 times bigger, and will require libc -> s7.c for shell control etc
 *
 * [do_tree again -- instrumented...]
 *
 * old, maybe someday:
 *   fx_chooser can't depend on is_defined_global because it sees args before possible local bindings, get rid of these if possible
 *   the fx_tree->fx_tree_in etc routes are a mess (redundant and flags get set at pessimal times)
 *   use optn pointers for if branches (also on existing cases -- many ops can be removed)
 *     the rec_p1 swap can collapse funcs in oprec_if_a_opla_aq_a and presumably elsewhere
 *     extend oprec_i* and also to oprec_p[air]* where base p is protected but locals need not be?
 *     tc_if_a_z_la et al in check_tc_cond et al need code merge
 *     recur_if_a_a_if_a_a_la_la needs the 3 other choices (true_quits etc) and combined
 *     op_recur_if_a_a_opa_la_laq op_recur_if_a_a_opla_la_laq can use existing if_and_cond blocks, need cond cases
 *   see s7-ffi.html 2631 -- needs rewrite!
 *     unsafe: apply-values values sort! apply [maybe because fx* does not protect against values, sc->code change in apply syntax etc]
 *     unsafe: s7_apply_function s7_values s7_call s7_eval s7_eval_c_string, only phase-vocoder is unsafe in clm2xen.c
 *     ffitest examples of unsafe funcs, for-each/map/member/assoc with push?
 *     t101-5|6|13|16 trouble fx_safe_thunk_a opt_p_pp_ff etc if unsafe->semisafe or safe (see 29-Mar)
 *   tree_set_memq et al with #_*? also begin_set* [search is done by hand -- can c_funcs have a tag? what about big_symbol tag]
 *     there's room for int32_t in cell func
 */


/* ========================================== format bridge functions ========================================== */

void s7i_add_format_column(s7_scheme *sc, s7_int val) { sc->format_column += val; }
s7_int s7i_format_column(s7_scheme *sc) { return sc->format_column; }
void s7i_set_format_column(s7_scheme *sc, s7_int val) { sc->format_column = val; }
void s7i_inc_format_column(s7_scheme *sc) { sc->format_column++; }

s7_int s7i_format_depth(s7_scheme *sc) { return sc->format_depth; }
void s7i_inc_format_depth(s7_scheme *sc) { sc->format_depth++; }
void s7i_dec_format_depth(s7_scheme *sc) { sc->format_depth--; }

int32_t s7i_num_fdats(s7_scheme *sc) { return sc->num_fdats; }
void s7i_set_num_fdats(s7_scheme *sc, int32_t val) { sc->num_fdats = val; }

format_data_t **s7i_fdats(s7_scheme *sc) { return sc->fdats; }
void s7i_set_fdats(s7_scheme *sc, format_data_t **val) { sc->fdats = val; }

/* -------- exact complex bridges (used by the s7_scheme_*.c files) -------- */

bool s7i_is_t_exact_complex(s7_pointer p) {return(is_t_exact_complex(p));}

/* rl and im must be exact reals (integer or ratio); NULL if not, or on overflow */
s7_pointer s7i_make_exact_complex(s7_scheme *sc, s7_pointer rl, s7_pointer im)
{
  return(xc_make_from_numbers(sc, rl, im));
}

s7_pointer s7i_exact_complex_real_part(s7_scheme *sc, s7_pointer z)
{
  s7_rat r;
  r.num = exact_complex_rl_num(z);
  r.den = exact_complex_rl_den(z);
  return(xc_make_rat(sc, r));
}

s7_pointer s7i_exact_complex_imag_part(s7_scheme *sc, s7_pointer z)
{
  s7_rat r;
  r.num = exact_complex_im_num(z);
  r.den = exact_complex_im_den(z);
  return(xc_make_rat(sc, r));
}

s7_pointer s7i_exact_complex_to_inexact(s7_scheme *sc, s7_pointer z)
{
  return(xc_to_inexact(sc, z));
}

/* T_COMPLEX -> exact complex; NULL if a part is NaN/infinite or cannot be made exact */
s7_pointer s7i_inexact_complex_to_exact(s7_scheme *sc, s7_pointer z)
{
  s7_double rl, im;
  s7_pointer erl, eim;
  if (!is_t_complex(z)) return(NULL);
  rl = real_part(z);
  im = imag_part(z);
  if ((is_NaN(rl)) || (is_inf(rl)) || (is_NaN(im)) || (is_inf(im))) return(NULL);
  erl = s7_rationalize(sc, rl, 1.0e-12);
  eim = s7_rationalize(sc, im, 1.0e-12);
  return(xc_make_from_numbers(sc, erl, eim));
}

static bool xc_perfect_sqrt(s7_int n, s7_int *out)      /* n >= 0 */
{
  s7_int r, sq, r1, sq1;
  if (n < 0) return(false);
  if (n == 0) {*out = 0; return(true);}
  r = (s7_int)sqrt((s7_double)n);
  if (r < 0) return(false);
  if (s7i_xc_mul_checked(r, r, &sq)) return(false);
  while (sq > n)
    {
      r--;
      if (r < 0) return(false);
      if (s7i_xc_mul_checked(r, r, &sq)) return(false);
    }
  while (true)
    {
      r1 = r + 1;
      if (s7i_xc_mul_checked(r1, r1, &sq1)) break;
      if (sq1 > n) break;
      r = r1;
      sq = sq1;
    }
  if (sq == n) {*out = r; return(true);}
  return(false);
}

/* (magnitude z) for an exact complex: exact when the norm is a perfect square of a rational */
s7_pointer s7i_exact_complex_magnitude(s7_scheme *sc, s7_pointer z)
{
  s7_exact_cx a;
  s7_rat rr, ii, sum;
  s7_int rn, rd;
  xc_parts(z, &a);
  if ((xc_rat_mul(a.rl, a.rl, &rr)) && (xc_rat_mul(a.im, a.im, &ii)) && (xc_rat_add(rr, ii, &sum)))
    {
      if ((sum.num >= 0) && (xc_perfect_sqrt(sum.num, &rn)) && (xc_perfect_sqrt(sum.den, &rd)))
	{
	  s7_rat res;
	  res.num = rn;
	  res.den = rd;
	  return(xc_make_rat(sc, res));
	}
    }
  return(s7_make_real(sc, hypot(s7_real_part(z), s7_imag_part(z))));
}

/* exact (expt n pw) when an exact complex is involved and pw is an exact integer;
 * NULL if not applicable or if the exact computation overflows */
s7_pointer s7i_expt_exact_complex(s7_scheme *sc, s7_pointer n, s7_pointer pw)
{
  s7_int y;
  s7_pointer result, base;
  bool negative;
  if ((!xc_is_exact(n)) || (!is_t_integer(pw))) return(NULL);
  y = integer(pw);
  if (y == 0) return(make_integer(sc, 1));
  if (y == S7_INT64_MIN) return(NULL);
  negative = (y < 0);
  if (negative) y = -y;
  result = int_one;
  base = n;
  while (y > 0)
    {
      if (y & 1)
	{
	  s7_pointer t = xc_arith(sc, XC_OP_MUL, result, base);
	  if (!t) return(NULL);
	  result = t;
	}
      y >>= 1;
      if (y > 0)
	{
	  s7_pointer t = xc_arith(sc, XC_OP_MUL, base, base);
	  if (!t) return(NULL);
	  base = t;
	}
    }
  if (negative)
    {
      s7_pointer t = xc_arith(sc, XC_OP_DIV, int_one, result);
      if (!t) return(NULL);
      result = t;
    }
  return(result);
}

bool s7i_has_openlets(s7_scheme *sc) { return sc->has_openlets; }
void s7i_set_has_openlets(s7_scheme *sc, bool val) { sc->has_openlets = val; }

s7_int s7i_print_length(s7_scheme *sc) { return sc->print_length; }

char *s7i_strbuf(s7_scheme *sc) { return sc->strbuf; }
s7_int s7i_strbuf_size(s7_scheme *sc) { return sc->strbuf_size; }

s7_pointer s7i_F(s7_scheme *sc) { return sc->F; }
s7_pointer s7i_T(s7_scheme *sc) { return sc->T; }
s7_pointer s7i_nil(s7_scheme *sc) { return sc->nil; }
s7_pointer s7i_undefined(s7_scheme *sc) { return sc->undefined; }

s7_pointer s7i_format_symbol(s7_scheme *sc) { return sc->format_symbol; }
s7_pointer s7i_format_error_symbol(s7_scheme *sc) { return sc->format_error_symbol; }
s7_pointer s7i_format_f(s7_scheme *sc) { return sc->format_f; }
s7_pointer s7i_format_as_objstr(s7_scheme *sc) { return sc->format_as_objstr; }
s7_pointer s7i_format_just_control_string(s7_scheme *sc) { return sc->format_just_control_string; }
s7_pointer s7i_format_no_column(s7_scheme *sc) { return sc->format_no_column; }

s7_pointer s7i_an_output_port_string(void) { return an_output_port_string; }
s7_pointer s7i_a_format_port_string(void) { return a_format_port_string; }
s7_pointer s7i_a_random_state_object_string(void) { return a_random_state_object_string; }
s7_pointer s7i_a_number_string(void) { return a_number_string; }
s7_pointer s7i_it_is_negative_string(void) { return it_is_negative_string; }
s7_int s7i_opt3_int(s7_pointer p) { return opt3_int(p); }
void s7i_set_sc_value(s7_scheme *sc, s7_pointer val) { sc->value = val; }

s7_int s7i_FORMAT_PORT_LENGTH(void) { return FORMAT_PORT_LENGTH; }

const int32_t *s7i_digits(void) { return digits; }
const bool *s7i_white_space(void) { return white_space; }

s7_pointer s7i_format_string_1(s7_scheme *sc) { (void)sc; return format_string_1; }
s7_pointer s7i_format_string_2(s7_scheme *sc) { (void)sc; return format_string_2; }
s7_pointer s7i_format_string_3(s7_scheme *sc) { (void)sc; return format_string_3; }
s7_pointer s7i_format_string_4(s7_scheme *sc) { (void)sc; return format_string_4; }

bool s7i_is_string_port(s7_pointer port) { return is_string_port(port); }
s7_int s7i_port_position(s7_pointer port) { return port_position(port); }
void s7i_set_port_position(s7_pointer port, s7_int val) { port_position(port) = val; }
s7_int s7i_port_data_size(s7_pointer port) { return port_data_size(port); }
void s7i_set_port_data_size(s7_pointer port, s7_int val) { port_data_size(port) = val; }
uint8_t *s7i_port_data(s7_pointer port) { return port_data(port); }
void s7i_set_port_data(s7_pointer port, uint8_t *val) { port_data(port) = val; }
block_t *s7i_port_data_block(s7_pointer port) { return port_data_block(port); }
void s7i_set_port_data_block(s7_pointer port, block_t *val) { port_data_block(port) = val; }

int32_t s7i_type(s7_pointer p) { return type(p); }
int32_t s7i_T_INTEGER(void) { return T_INTEGER; }
int32_t s7i_T_RATIO(void) { return T_RATIO; }
int32_t s7i_T_STRING(void) { return T_STRING; }

s7_int s7i_string_length(s7_pointer str) { return string_length(str); }
void s7i_set_string_length(s7_pointer str, s7_int len) { string_length(str) = len; }
const char *s7i_string_value(s7_pointer str) { return string_value(str); }
s7_int s7i_safe_strlen(const char *str) { return safe_strlen(str); }
void *s7i_block_data(block_t *b) { return block_data(b); }

s7_pointer s7i_current_output_port(s7_scheme *sc) { return current_output_port(sc); }
void s7i_close_format_port(s7_scheme *sc, s7_pointer port) { close_format_port(sc, port); }

void s7i_error_nr(s7_scheme *sc, s7_pointer type, s7_pointer info) { error_nr(sc, type, info); }
s7_pointer s7i_wrap_string(s7_scheme *sc, const char *str, s7_int len) { return wrap_string(sc, str, len); }
s7_pointer s7i_wrap_integer(s7_scheme *sc, s7_int n) { return wrap_integer(sc, n); }

s7_pointer s7i_set_elist_2(s7_scheme *sc, s7_pointer x1, s7_pointer x2) { return set_elist_2(sc, x1, x2); }
s7_pointer s7i_set_elist_3(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3) { return set_elist_3(sc, x1, x2, x3); }
s7_pointer s7i_set_elist_4(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer x4) { return set_elist_4(sc, x1, x2, x3, x4); }
s7_pointer s7i_set_elist_5(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer x4, s7_pointer x5) { return set_elist_5(sc, x1, x2, x3, x4, x5); }
s7_pointer s7i_set_plist_3(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3) { return set_plist_3(sc, x1, x2, x3); }

bool s7i_is_elist(s7_scheme *sc, s7_pointer p) { (void)sc; return is_elist(p); }
bool s7i_is_one(s7_pointer x) { return is_one(x); }
bool s7i_digitp(int32_t c) { return digitp(c); }

void s7i_rd_push_stack(s7_scheme *sc, opcode_t op) { push_stack_op(sc, op); }

void s7i_gc_free_hash_table(s7_scheme *sc, s7_pointer table) { free_hash_table(sc, table); }
void s7i_gc_remove_gensym(s7_scheme *sc, s7_pointer sym) { remove_gensym_from_symbol_table(sc, sym); }
void s7i_gc_cull_weak_hash_table(s7_scheme *sc, s7_pointer table) { cull_weak_hash_table(sc, table); }
s7_pointer s7i_gc_sole_arg_method_or_bust(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer args, s7_pointer typ) { return sole_arg_method_or_bust(sc, obj, method, args, typ); }
block_t *s7i_gc_reallocate(s7_scheme *sc, block_t *b, s7_int size) { return reallocate(sc, b, size); }
void s7i_gc_add_saved_pointer(s7_scheme *sc, void *p) { add_saved_pointer(sc, p); }
/* bridges for s7_load.c (keeps underlying helpers static) */
s7_pointer s7i_ld_eval(s7_scheme *sc, int32_t first_op) { return eval(sc, (opcode_t)first_op); }
s7_pointer s7i_ld_open_input_string(s7_scheme *sc, const char *s, s7_int len) { return open_input_string(sc, s, len); }
s7_pointer s7i_ld_lookup_slot_from(s7_pointer symbol, s7_pointer let) { return lookup_slot_from(symbol, let); }
s7_pointer s7i_ld_make_symbol_with_strlen(s7_scheme *sc, const char *name) { return make_symbol_with_strlen(sc, name); }
s7_pointer s7i_ld_open_and_protect_input_string(s7_scheme *sc, s7_pointer str) { return open_and_protect_input_string(sc, str); }

s7_pointer s7i_err_eval(s7_scheme *sc, int32_t first_op) { return eval(sc, (opcode_t)first_op); }
void s7i_err_show_stack(s7_scheme *sc) { s7_show_stack(sc); }
s7_pointer s7i_err_object_to_string_truncated(s7_scheme *sc, s7_pointer obj) { return object_to_string_truncated(sc, obj); }

bool s7i_hash_xc_parts_equal_b(s7_pointer x, s7_pointer y) { return xc_parts_equal(x, y); }
bool s7i_hash_is_nan_b(s7_scheme *sc, s7_pointer x) { return is_nan_b_7p(sc, x); }
void s7i_hash_add_hash_table(s7_scheme *sc, s7_pointer p) { add_hash_table(sc, p); }

double s7i_hash_creal(s7_complex z) { return creal(z); }
s7_uint s7i_sym_raw_string_hash(const uint8_t *key, s7_int len) { return raw_string_hash(key, len); }

/* bridges for s7_symbol.c (keep underlying helpers static/inline) */
s7_cell *s7i_sym_alloc_pointer(s7_scheme *sc) { return alloc_pointer(sc); }
void s7i_sym_remove_gensym_from_heap(s7_scheme *sc, s7_pointer x) { remove_gensym_from_heap(sc, x); }
s7_pointer s7i_sym_sole_arg_method_or_bust(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer args, s7_pointer typ) { return sole_arg_method_or_bust(sc, obj, method, args, typ); }
void s7i_sym_add_gensym(s7_scheme *sc, s7_pointer p) { add_gensym(sc, p); }
s7_pointer s7i_sym_g_string_to_symbol_1(s7_scheme *sc, s7_pointer str, s7_pointer caller) { return g_string_to_symbol_1(sc, str, caller); }
s7_pointer s7i_sym_inline_make_symbol(s7_scheme *sc, const char *name, s7_int len) { return inline_make_symbol(sc, name, len); }
void s7i_sym_add_semipermanent_object(s7_scheme *sc, s7_pointer obj) { add_semipermanent_object(sc, obj); }

void *s7i_sym_permalloc(s7_scheme *sc, s7_int bytes) { return permalloc(sc, bytes); }
void s7i_sym_add_saved_pointer(s7_scheme *sc, void *p) { add_saved_pointer(sc, p); }
void s7i_resize_port_data(s7_scheme *sc, s7_pointer port, s7_int len) { resize_port_data(sc, port, len); }

s7_uint s7i_hash_raw_string_hash(const uint8_t *key, s7_int len) { return raw_string_hash(key, len); }
s7_uint s7i_hash_xc_abs_u(s7_int x) { return xc_abs_u(x); }
bool s7i_hash_scheme_strequal_ci(s7_pointer s1, s7_pointer s2) { return scheme_strequal_ci(s1, s2); }
s7_pointer s7i_hash_type_name_string(s7_scheme *sc, s7_pointer arg) { return type_name_string(sc, arg); }
s7_pointer s7i_hash_implicit_pair_index_checked(s7_scheme *sc, s7_pointer obj, s7_pointer in_obj, s7_pointer indices) { return implicit_pair_index_checked(sc, obj, in_obj, indices); }
const char *s7i_hash_make_type_name(s7_scheme *sc, const char *name, article_t article) { return make_type_name(sc, name, article); }
s7_pointer s7i_hash_mutable_method_or_bust_ppp(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer typ, int32_t num) { return mutable_method_or_bust_ppp(sc, obj, method, x1, x2, x3, typ, num); }
bool s7i_hash_is_proper_list_3(s7_scheme *sc, s7_pointer p) { return is_proper_list_3(sc, p); }
s7_pointer s7i_hash_wrap_integer(s7_scheme *sc, s7_int x) { return wrap_integer(sc, x); }
s7_pointer s7i_hash_wrap_string(s7_scheme *sc, const char *s, s7_int len) { return wrap_string(sc, s, len); }
int32_t s7i_sort_scheme_strcmp(s7_pointer a, s7_pointer b) { return scheme_strcmp(a, b); }
void s7i_sort_clear_all_optimizations(s7_scheme *sc, s7_pointer p) { clear_all_optimizations(sc, p); }
bool s7i_sort_arglist_has_rest(s7_scheme *sc, s7_pointer args) { return arglist_has_rest(sc, args); }
bool s7i_sort_c_function_is_ok(s7_scheme *sc, s7_pointer x) { return c_function_is_ok(sc, x); }
s7_pointer s7i_sort_make_let_two(s7_scheme *sc, s7_pointer ol, s7_pointer s1, s7_pointer v1, s7_pointer s2, s7_pointer v2) { return make_let_with_two_slots(sc, ol, s1, v1, s2, v2); }
s7_pointer s7i_sort_inline_make_let_two(s7_scheme *sc, s7_pointer ol, s7_pointer s1, s7_pointer v1, s7_pointer s2, s7_pointer v2) { return inline_make_let_with_two_slots(sc, ol, s1, v1, s2, v2); }
void s7i_sort_push_no_args(s7_scheme *sc, int32_t op, s7_pointer code) { push_stack_no_args(sc, (opcode_t)op, code); }
void s7i_sort_gc_protect2(s7_scheme *sc, s7_pointer x, s7_pointer y) { gc_protect_2_via_stack(sc, x, y); }
void s7i_sort_add_vector(s7_scheme *sc, s7_pointer p) { add_vector(sc, p); }
void s7i_sort_vector_fill(s7_pointer vec, s7_pointer obj) { t_vector_fill(vec, obj); }
block_t *s7i_mallocate(s7_scheme *sc, s7_int size) { return mallocate(sc, size); }
void s7i_liberate(s7_scheme *sc, block_t *b) { liberate(sc, b); }

s7_pointer s7i_object_to_list(s7_scheme *sc, s7_pointer obj) { return object_to_list(sc, obj); }
s7_pointer s7i_inline_block_to_string(s7_scheme *sc, block_t *block, s7_int len) { return inline_block_to_string(sc, block, len); }
block_t *s7i_inline_mallocate(s7_scheme *sc, s7_int size) { return inline_mallocate(sc, size); }

s7_pointer s7i_make_string_with_length(s7_scheme *sc, const char *str, s7_int len) { return make_string_with_length(sc, str, len); }

s7_int s7i_integer_clamped_if_gmp(s7_scheme *sc, s7_pointer p) { (void)sc; return s7_integer(p); }

const char *s7i_integer_to_string(s7_scheme *sc, s7_int num, s7_int *nlen) { return integer_to_string(sc, num, nlen); }

char *s7i_number_to_string_base_10(s7_scheme *sc, s7_pointer obj, s7_int width, s7_int precision, char float_choice, s7_int *nlen, s7i_use_write_t choice)
{ return number_to_string_base_10(sc, obj, width, precision, float_choice, nlen, (use_write_t)choice); }

block_t *s7i_number_to_string_with_radix(s7_scheme *sc, s7_pointer obj, int32_t radix, s7_int width, s7_int precision, char float_choice, s7_int *nlen)
{ return number_to_string_with_radix(sc, obj, radix, width, precision, float_choice, nlen); }

s7_pointer s7i_open_format_port(s7_scheme *sc) { return open_format_port(sc); }
/* ========================================== */

s7_cell *s7i_alloc_pointer_for_init(s7_scheme *sc) { return alloc_pointer(sc); }
s7_pointer s7i_new_symbol_libc(s7_scheme *sc) { s7_uint hash = raw_string_hash((const uint8_t *)"*libc*", 6); return new_symbol(sc, "*libc*", 6, hash, hash % SYMBOL_TABLE_SIZE); }
#if S7_DEBUGGING || ((DISABLE_FILE_OUTPUT || POINTER_32) && (!WITH_GCC))
s7_scheme *s7i_get_cur_sc(void) { return cur_sc; }
void s7i_set_cur_sc(s7_scheme *sc) { cur_sc = sc; }
void s7i_restore_cur_sc(void) { cur_sc = original_cur_sc; }
#endif
#if S7_DEBUGGING || ((DISABLE_FILE_OUTPUT || POINTER_32) && (!WITH_GCC))
void s7i_save_cur_sc(void) { original_cur_sc = cur_sc; }
void s7i_set_original_cur_sc(s7_scheme *sc) { original_cur_sc = sc; }
#endif

void s7i_vec_update_mark_function(bool is_tv, int32_t typ) { if (is_tv) mark_function[T_VECTOR] = mark_vector_possibly_shared; else mark_function[typ] = mark_int_or_float_vector_possibly_shared; }
const char *s7i_vc_make_type_name(s7_scheme *sc, const char *name, int32_t art) { return make_type_name(sc, name, (article_t)art); }
void s7i_vc_local_memset(void *s, uint8_t val, size_t n) { local_memset(s, val, n); }
bool s7i_vc_is_byte(s7_pointer x) { return is_byte(x); }
s7_pointer s7i_vc_vector_method_or_bust(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer args, s7_pointer typ, int32_t num) { return vector_method_or_bust(sc, obj, method, args, typ, num); }
s7_pointer s7i_vc_start_and_end(s7_scheme *sc, s7_pointer caller, s7_pointer args, int32_t position, s7_pointer index_args, s7_int *start, s7_int *end) { return start_and_end(sc, caller, args, position, index_args, start, end); }
void s7i_vc_check_free_heap_size(s7_scheme *sc, s7_int size) { check_free_heap_size(sc, size); }
s7_pointer s7i_vc_complex_at(s7_scheme *sc, s7_pointer vect, s7_int i) { s7_complex z = complex_vector(vect, i); return make_complex_unchecked(sc, creal(z), cimag(z)); }
void s7i_vc_check_list_validity(s7_scheme *sc, const char *caller, s7_pointer lst) { check_list_validity(sc, caller, lst); }
s7_pointer s7i_vc_implicit_index(s7_scheme *sc, s7_pointer obj, s7_pointer indices) { return implicit_index(sc, obj, indices); }
s7_pointer s7i_vc_implicit_pair_index_checked(s7_scheme *sc, s7_pointer obj, s7_pointer in_obj, s7_pointer indices) { return implicit_pair_index_checked(sc, obj, in_obj, indices); }
s7_pointer s7i_vc_copy_proper_list(s7_scheme *sc, s7_pointer lst) { return copy_proper_list(sc, lst); }
void s7i_vc_wrong_num_args(s7_scheme *sc, const char *msg, s7_int len, s7_pointer args) { wrong_number_of_arguments_error_nr(sc, msg, len, args); }
void s7i_num_sole_arg_oor(s7_scheme *sc, s7_pointer caller, s7_pointer arg, s7_pointer descr) { sole_arg_out_of_range_error_nr(sc, caller, arg, descr); }
s7_uint s7i_num_xc_abs_u(s7_int x) { return xc_abs_u(x); }
void s7i_num_local_memset(void *s, uint8_t val, size_t n) { local_memset(s, val, n); }
block_t *s7i_num_string_to_block(s7_scheme *sc, const char *p, s7_int len) { return string_to_block(sc, p, len); }
block_t *s7i_num_inline_mallocate(s7_scheme *sc, s7_int bytes) { return inline_mallocate(sc, bytes); }
double s7i_num_dpow(int32_t x, int32_t y) { return dpow(x, y); }
s7_pointer s7i_letc_alloc_pointer(s7_scheme *sc) { return alloc_pointer(sc); }
void s7i_letc_add_semipermanent_let_or_slot(s7_scheme *sc, s7_pointer obj) { add_semipermanent_let_or_slot(sc, obj); }
void s7i_letc_remove_from_heap(s7_scheme *sc, s7_pointer x) { remove_from_heap(sc, x); }
s7_pointer s7i_letc_petrify(s7_scheme *sc, s7_pointer x) { return petrify(sc, x); }
void s7i_letc_remove_gensym_from_heap(s7_scheme *sc, s7_pointer x) { remove_gensym_from_heap(sc, x); }
/* s7i_lc_ bridges for static s7.c helpers called from s7_list_core.c */
void s7i_lc_check_free_heap_size(s7_scheme *sc, s7_int sz) { check_free_heap_size(sc, sz); }
s7_pointer s7i_lc_method_or_bust_ppp(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer typ, int32_t num) { return method_or_bust_ppp(sc, obj, method, x1, x2, x3, typ, num); }
s7_pointer s7i_lc_mutable_method_or_bust(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer args, s7_pointer typ, int32_t num) { return mutable_method_or_bust(sc, obj, method, args, typ, num); }
s7_pointer s7i_lc_methods_or_bust_pp(s7_scheme *sc, s7_pointer obj, s7_pointer m1, s7_pointer m2, s7_pointer x1, s7_pointer x2, s7_pointer typ, s7_int num) { return methods_or_bust_pp(sc, obj, m1, m2, x1, x2, typ, num); }
bool s7i_lc_scheme_strings_are_equal(s7_pointer x, s7_pointer y) { return scheme_strings_are_equal(x, y); }
s7_pointer s7i_lc_make_let_two_slots(s7_scheme *sc, s7_pointer ol, s7_pointer s1, s7_pointer v1, s7_pointer s2, s7_pointer v2) { return make_let_with_two_slots(sc, ol, s1, v1, s2, v2); }
void s7i_lc_clear_all_optimizations(s7_scheme *sc, s7_pointer p) { clear_all_optimizations(sc, p); }
bool s7i_lc_xc_parts_equal(s7_pointer x, s7_pointer y) { return xc_parts_equal(x, y); }
s7_pointer s7i_lc_find_method_with_let(s7_scheme *sc, s7_pointer let, s7_pointer sym) { return find_method_with_let(sc, let, sym); }
s7_int s7i_lc_sequence_length(s7_scheme *sc, s7_pointer obj) { return sequence_length(sc, obj); }
bool s7i_lc_sequence_is_empty(s7_scheme *sc, s7_pointer obj) { return sequence_is_empty(sc, obj); }
s7_pointer s7i_lc_wrong_num_args(s7_scheme *sc, const char *msg, s7_int len, s7_pointer args) { wrong_number_of_arguments_error_nr(sc, msg, len, args); return sc->F; }
s7_pointer s7i_lc_copy_1(s7_scheme *sc, s7_pointer caller, s7_pointer args) { return s7_copy_1(sc, caller, args); }
const char *s7i_lc_ordinal(int i) { return ordinal[i]; }
void s7i_ar_sole_arg_oor(s7_scheme *sc, s7_pointer caller, s7_pointer arg, s7_pointer descr) { sole_arg_out_of_range_error_nr(sc, caller, arg, descr); }
s7_pointer s7i_ar_make_nan_payload(s7_scheme *sc, s7_int p) { return make_nan_with_payload(sc, p); }
bool s7i_ar_is_zero(s7_pointer x) { return is_zero(x); }
no_return void s7i_ar_div_by_zero_2(s7_scheme *sc, s7_pointer caller, s7_pointer x, s7_pointer y) { division_by_zero_error_2_nr(sc, caller, x, y); }
s7_cell *s7i_lc_alloc_pointer(s7_scheme *sc) { return alloc_pointer(sc); }

s7_pointer fx_unsafe_s(s7_scheme *sc, s7_pointer arg) {return(lookup_checked(sc, T_Sym(arg)));}

s7_pointer fx_c_aa(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer result;
  /* check_stack_size(sc); */
  gc_protect_2_via_stack(sc, fx_call(sc, cdr(arg)), fx_call(sc, opt3_pair(arg))); /* opt3_pair = cddr(arg) */
  set_car(sc->t2_1, T_Ext(gc_protected1(sc)));
  set_car(sc->t2_2, gc_protected2(sc));
  result = fn_proc(arg)(sc, sc->t2_1);
  unstack_gc_protect(sc);
  /* (define (f0) (write (vector 1.0) (openlet (inlet 'write for-each)))) or worse,
   *   (define L (openlet (inlet 'write for-each))) (define (f) (write (vector 1.0) L))
   *   will segfault (probably) because the for-each pushes an operator on the stack, expecting to continue in eval, but
   *   write is a safe function that the optimizer thinks can ignore such stuff.  s7.html warns about this -- the signatures should be compatible.
   *   Maybe openlet (or inlet?) should warn about for-each, map, member, and assoc.
   * We could check first that stack_top_op == OP_GC_PROTECT and not unstack if it isn't, but there is nothing special to fx_c_aa in that regard.
   */
  return(result);
}

s7_pointer s7i_fx_a_sequence_string(void) { return a_sequence_string; }
/* s7i_fx_ bridges for s7_fx.c */
s7_pointer s7i_fx_lookup_global(s7_scheme *sc, s7_pointer sym) { return lookup_global(sc, sym); }
s7_pointer s7i_fx_wrap_integer(s7_scheme *sc, s7_int n) { return wrap_integer(sc, n); }
s7_int s7i_fx_let_length(s7_scheme *sc, s7_pointer let) { return let_length(sc, let); }
s7_pointer s7i_fx_remainder_p_pi(s7_scheme *sc, s7_pointer x, s7_int y) { return remainder_p_pi(sc, x, y); }
s7_pointer s7i_fx_leq_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y) { return leq_p_pp(sc, x, y); }
s7_pointer s7i_fx_lt_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y) { return lt_p_pp(sc, x, y); }
s7_pointer s7i_fx_gt_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y) { return gt_p_pp(sc, x, y); }
s7_pointer s7i_fx_geq_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y) { return geq_p_pp(sc, x, y); }
s7_pointer s7i_fx_make_ratio(s7_scheme *sc, s7_int a, s7_int b) { return make_ratio(sc, a, b); }
s7_int s7i_fx_remainder_i_7ii(s7_scheme *sc, s7_int x, s7_int y) { return remainder_i_7ii(sc, x, y); }
s7_pointer s7i_fx_remainder_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y) { return remainder_p_pp(sc, x, y); }
s7_pointer s7i_fx_let_ref_p_pp(s7_scheme *sc, s7_pointer let, s7_pointer sym) { return let_ref_p_pp(sc, let, sym); }
s7_pointer s7i_fx_hash_table_ref_p_pp(s7_scheme *sc, s7_pointer table, s7_pointer key) { return hash_table_ref_p_pp(sc, table, key); }
s7_pointer s7i_fx_t_vector_fill(s7_pointer vec, s7_pointer obj) { t_vector_fill(vec, obj); return vec; }
s7_pointer s7i_fx_gc_protected1(s7_scheme *sc) { return gc_protected1(sc); }
s7_pointer s7i_fx_gc_protected2(s7_scheme *sc) { return gc_protected2(sc); }
s7_pointer s7i_fx_gc_protected3(s7_scheme *sc) { return gc_protected3(sc); }
void s7i_fx_set_gc_protected2(s7_scheme *sc, s7_pointer p) { set_gc_protected2(sc, p); }
void s7i_fx_set_gc_protected3(s7_scheme *sc, s7_pointer p) { set_gc_protected3(sc, p); }
bool s7i_fxb_num_eq_b_7pp(s7_scheme *sc, s7_pointer x, s7_pointer y) { return num_eq_b_7pp(sc, x, y); }
s7_pointer s7i_fxb_g_add_xf(s7_scheme *sc, s7_pointer x, s7_double y, int32_t loc) { return g_add_xf(sc, x, y, loc); }
s7_pointer s7i_fxb_g_add_x1_1(s7_scheme *sc, s7_pointer x, int32_t pos) { return g_add_x1_1(sc, x, pos); }
s7_pointer s7i_fxb_minus_c1(s7_scheme *sc, s7_pointer x) { return minus_c1(sc, x); }
s7_pointer s7i_fxb_g_subtract_2f(s7_scheme *sc, s7_pointer args) { return g_subtract_2f(sc, args); }
int32_t s7i_fxb_closure_length(s7_scheme *sc, s7_pointer clo) { return closure_length(sc, clo); }
s7_pointer s7i_fxb_g_mul_xf(s7_scheme *sc, s7_pointer x, s7_double y, int32_t num) { return g_mul_xf(sc, x, y, num); }
s7_pointer s7i_fxb_g_mul_xi(s7_scheme *sc, s7_pointer x, s7_int n, int32_t loc) { return g_mul_xi(sc, x, n, loc); }
s7_pointer s7i_fxb_multiply_if_overflow_to_real_wrapped(s7_scheme *sc, s7_int x, s7_int y) { return multiply_if_overflow_to_real_wrapped(sc, x, y); }
s7_pointer s7i_fxb_wrap_complex(s7_scheme *sc, s7_double rl, s7_double im) { return wrap_complex(sc, rl, im); }
s7_pointer s7i_fxb_add_p_pp_wrapped(s7_scheme *sc, s7_pointer x, s7_pointer y) { return add_p_pp_wrapped(sc, x, y); }
s7_pointer s7i_fxb_g_greater_xi(s7_scheme *sc, s7_pointer args) { return g_greater_xi(sc, args); }
s7_pointer s7i_fxb_g_leq_xi(s7_scheme *sc, s7_pointer args) { return g_leq_xi(sc, args); }
bool s7i_fxb_lt_b_7pp(s7_scheme *sc, s7_pointer x, s7_pointer y) { return lt_b_7pp(sc, x, y); }
s7_pointer s7i_fxb_g_less_xf(s7_scheme *sc, s7_pointer args) { return g_less_xf(sc, args); }
s7_pointer s7i_fxb_g_less_xi(s7_scheme *sc, s7_pointer args) { return g_less_xi(sc, args); }
s7_pointer s7i_fxb_g_geq_xf(s7_scheme *sc, s7_pointer args) { return g_geq_xf(sc, args); }
s7_pointer s7i_fxb_g_geq_xi(s7_scheme *sc, s7_pointer args) { return g_geq_xi(sc, args); }
s7_pointer s7i_fxb_x_hash_table_ref_ss(s7_scheme *sc, s7_pointer table, s7_pointer key) { return x_hash_table_ref_ss(sc, table, key); }
s7_pointer s7i_fxb_find_method_with_let(s7_scheme *sc, s7_pointer let, s7_pointer symbol) { return find_method_with_let(sc, let, symbol); }
bool s7i_fxb_geq_b_7pp(s7_scheme *sc, s7_pointer x, s7_pointer y) { return geq_b_7pp(sc, x, y); }
s7_pointer s7i_fxb_multiply_p_pp_wrapped(s7_scheme *sc, s7_pointer x, s7_pointer y) { return multiply_p_pp_wrapped(sc, x, y); }
s7_pointer s7i_fxb_subtract_p_pp_wrapped(s7_scheme *sc, s7_pointer x, s7_pointer y) { return subtract_p_pp_wrapped(sc, x, y); }
s7_pointer s7i_fxb_g_add_xi(s7_scheme *sc, s7_pointer x, s7_int y, int32_t loc) { return g_add_xi(sc, x, y, loc); }
s7_pointer s7i_fxb_g_sub_xi(s7_scheme *sc, s7_pointer x, s7_int y) { return g_sub_xi(sc, x, y); }
s7_pointer s7i_fxb_subtract_if_overflow_to_real_or_big_integer(s7_scheme *sc, s7_int x, s7_int y) { return subtract_if_overflow_to_real_or_big_integer(sc, x, y); }
s7_pointer s7i_fxb_add_if_overflow_to_real_or_big_integer(s7_scheme *sc, s7_int x, s7_int y) { return add_if_overflow_to_real_or_big_integer(sc, x, y); }
s7_pointer s7i_fxb_add_slot_unchecked_no_local_slot(s7_scheme *sc, s7_pointer let, s7_pointer symbol, s7_pointer value) { return add_slot_unchecked_no_local_slot(sc, let, symbol, value); }
s7_pointer s7i_fxb_add_slot_at_end_no_local(s7_scheme *sc, s7_pointer last_slot, s7_pointer symbol, s7_pointer value) { return add_slot_at_end_no_local(sc, last_slot, symbol, value); }
bool s7i_fxb_gen_type_match(s7_scheme *sc, s7_pointer val, uint8_t typ) { return gen_type_match(sc, val, typ); }
s7_pointer s7i_fxb_update_let_with_slot(s7_scheme *sc, s7_pointer let, s7_pointer val) { return update_let_with_slot(sc, let, val); }
s7_pointer s7i_fxb_update_let_with_two_slots(s7_scheme *sc, s7_pointer let, s7_pointer val1, s7_pointer val2) { return update_let_with_two_slots(sc, let, val1, val2); }
s7_pointer s7i_fxb_update_let_with_three_slots(s7_scheme *sc, s7_pointer let, s7_pointer val1, s7_pointer val2, s7_pointer val3) { return update_let_with_three_slots(sc, let, val1, val2, val3); }
s7_pointer s7i_fxb2_s7_length(s7_scheme *sc, s7_pointer obj) { return s7_length(sc, obj); }
s7_int s7i_fxb2_c_object_length_to_int(s7_scheme *sc, s7_pointer obj) { return c_object_length_to_int(sc, obj); }
s7_pointer s7i_fxb2_let_ref(s7_scheme *sc, s7_pointer let, s7_pointer sym) { return let_ref(sc, let, sym); }
s7_pointer s7i_fxb2_safe_list_if_possible(s7_scheme *sc, s7_int num_args) { return safe_list_if_possible(sc, num_args); }
s7_pointer s7i_fxb2_make_list(s7_scheme *sc, s7_int len, s7_pointer init) { return make_list(sc, len, init); }
double s7i_fx_s7_next_random(s7_pointer r) { return s7_next_random(r); }
bool s7i_do_is_safe(s7_scheme *sc, s7_pointer body, s7_pointer stepper, s7_pointer var_list, s7_pointer step_vars, bool *has_set) {return(do_is_safe(sc, body, stepper, var_list, step_vars, has_set));}
s7_pointer s7i_do_add_slot_checked(s7_scheme *sc, s7_pointer let, s7_pointer sym, s7_pointer val) { return add_slot_checked(sc, let, sym, val); }
s7_pointer s7i_do_t_lookup(s7_scheme *sc, s7_pointer sym, s7_pointer expr) { return t_lookup(sc, sym, expr); }
s7_pointer s7i_it_is_too_large_string_obj(void) { return it_is_too_large_string; }

static bool arg_findable(s7_scheme *sc, s7_pointer arg1, s7_pointer let_or_list);
static inline s7_pointer find_uncomplicated_symbol(s7_scheme *sc, s7_pointer symbol, s7_pointer symbols);
bool s7i_safe_arg_findable(s7_scheme *sc, s7_pointer a, s7_pointer l) { return arg_findable(sc, a, l); }
s7_pointer s7i_safe_find_uncomplicated_symbol(s7_scheme *sc, s7_pointer s, s7_pointer l) { return find_uncomplicated_symbol(sc, s, l); }

bool s7i_is_goto(s7_pointer p) {return(is_goto(p));}
bool s7i_is_continuation(s7_pointer p) {return(is_continuation(p));}

#ifndef S7_NO_COMPLEX_BRIDGE
s7_double s7i_complex_vector_real(s7_pointer vec, s7_int index) { return creal(complex_vector(vec, index)); }
s7_double s7i_complex_vector_imag(s7_pointer vec, s7_int index) { return cimag(complex_vector(vec, index)); }
#endif

s7_pointer s7_make_function_star(s7_scheme *sc, const char *name, s7_function fnc, const char *arglist, const char *doc)
{
  const s7_int len = safe_strlen(arglist);
  s7_pointer local_args;
  s7_int gc_loc, n_args;
  {
    block_t *b = inline_mallocate(sc, len + 4);
    char *internal_arglist = (char *)block_data(b);
    internal_arglist[0] = '\'';
    internal_arglist[1] = '(';
    memcpy((void *)(internal_arglist + 2), (const void *)arglist, len);
    internal_arglist[len + 2] = ')';
    internal_arglist[len + 3] = '\0';
    local_args = s7_eval_c_string(sc, internal_arglist);
    gc_loc = gc_protect_1(sc, local_args);
    liberate(sc, b);
  }
  n_args = s7_list_length(sc, local_args);
  if (n_args < 0)
    {
      s7_warn(sc, 256, "%s rest argument is not supported in C-side define*: %s\n", name, arglist);
      n_args = -n_args;
    }
  {
    const s7_pointer func = s7_make_function(sc, NULL, fnc, 0, n_args, false, doc); /* null name to turn off the c_function_symbol stuff */
    c_function_name(func) = name;            /* (procedure-name proc) => (format #f "~A" proc) */
    c_function_name_length(func) = safe_strlen(name);

    if (n_args > 0)
      {
	s7_pointer p = local_args;
	s7_pointer *names = (s7_pointer *)permalloc(sc, n_args * sizeof(s7_pointer));
	s7_pointer *defaults = (s7_pointer *)permalloc(sc, n_args * sizeof(s7_pointer));

	set_full_type(func, T_C_FUNCTION_STAR | T_UNHEAP); /* unheap from s7_make_function */
	c_function_call_args(func) = NULL;
	c_function_par_names(func) = names;
	c_function_arg_defaults(func) = defaults;
	c_func_set_simple_defaults(func);                  /* mark that the defaults need GC protection */
	/* (define* (f :allow-other-keys) 32) -> :allow-other-keys can't be the only parameter: (:allow-other-keys) */

	for (s7_int i = 0; i < n_args; p = cdr(p), i++)
	  {
	    const s7_pointer arg = car(p);
	    if (arg == sc->allow_other_keys_keyword)
	      {
		if (is_not_null(cdr(p)))
		  s7_warn(sc, 256, "%s :allow-other-keys should be the last parameter: %s\n", name, arglist);
		if (p == local_args)
		  s7_warn(sc, 256, "%s :allow-other-keys can't be the only parameter: %s\n", name, arglist);
		c_function_set_allow_other_keys(func); /* local_args is local, so it can't carry the bit */
		n_args--;
		c_function_optional_args(func) = n_args;
		c_function_max_args(func) = n_args;    /* apparently not counting keywords */
	      }
	    else
	      if (is_pair(arg))                        /* there is a default */
		{
		  names[i] = car(arg);                 /* key can be passed at runtime as :key or key: so we need both or the symbol */
		  defaults[i] = cadr(arg);
		  remove_from_heap(sc, cadr(arg)); /* ?? this is the default expr */
		  if ((is_pair(defaults[i])) ||
		      (is_normal_symbol(defaults[i])))
		    {
		      c_func_clear_simple_defaults(func);
		      mark_function[T_C_FUNCTION_STAR] = mark_c_proc_star;
		    }}
	      else
		{
		  if (arg == sc->rest_keyword)
		    s7_warn(sc, 256, "%s :rest is not supported in C-side define*: %s\n", name, arglist);
		  names[i] = arg;
		  defaults[i] = sc->F;
		}}}
    else set_full_type(func, T_C_FUNCTION | T_UNHEAP);
    s7_gc_unprotect_at(sc, gc_loc);
    return(func);
  }
}

s7_pointer s7_make_safe_function_star(s7_scheme *sc, const char *name, s7_function fnc, const char *arglist, const char *doc)
{
  s7_pointer func = s7_make_function_star(sc, name, fnc, arglist, doc);
  set_full_type(func, full_type(func) | T_SAFE_PROCEDURE); /* don't step on the c_func_has_simple_defaults flag */
  if (is_c_function_star(func))                            /* thunk -> c_function */
    c_function_call_args(func) = semipermanent_list(sc, c_function_optional_args(func));
  return(func);
}
