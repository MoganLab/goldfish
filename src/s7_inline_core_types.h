/* Inline translation-unit fragment: s7_inline_core_types.h (moved verbatim from src/s7.c).
 * Included at original position; single translation unit and symbol linkage preserved. */
#line 77
#line 124 "s7.c"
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
#include "s7_cond_expand.h"
  #define H_cond_expand "(cond-expand clauses) is a way to use cond with *features* without writing honest Scheme code."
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
#include "s7_slot_lookup.h"
#include "s7_op_cond.h"
#include "s7_rec_tc.h"
#include "s7_op_tc.h"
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
#include "s7_cl_meta.h"
#include "s7_vec_api2.h"
#include "s7_vec_api.h"
#include "s7_macro_exec_v2.h"
#include "s7_equiv_aux.h"
#include "s7_define1.h"
#include "s7_letrec_gr.h"
#include "s7_fx_tc.h"
#include "s7_let_temp.h"
#include "s7_fb.h"
#include "s7_op_define.h"
#include "s7_cond_ops.h"
#include "s7_eval_args.h"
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
#include "s7_do_exec.h"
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

s7_pointer wrap_let(s7_scheme *sc, s7_pointer old_let)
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

s7_pointer wrap_slot(s7_scheme *sc, s7_pointer symbol, s7_pointer value)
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
#include "s7_macro_part2_03.h"
#line 1067 "s7.c"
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













