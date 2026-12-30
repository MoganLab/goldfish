#include "s7_internal.h"
#include "s7_choosers_init.h"
s7_pointer g_restore_setter(s7_scheme *sc, s7_pointer args);
#include "s7_apply.h"
#include "s7_continuation.h"
#include "s7_object_seq_ops.h"
#include "s7_hash.h"
#include "s7_list_core.h"
#include "s7_vector_core.h"
#include "s7_port.h"
#include "s7_scheme_let.h"
#include "s7_string.h"
#include "s7_scheme_read.h"
#include "s7_symbol.h"
#include "s7_arith.h"
#include "s7_arith_submul.h"
#include "library_liii_random.h"
#include "s7_arith_add.h"
#include "s7_tvec_ops.h"









s7_pointer g_add_1x(s7_scheme *sc, s7_pointer args);
s7_pointer g_add_x1(s7_scheme *sc, s7_pointer args);
s7_pointer g_subtract_x1(s7_scheme *sc, s7_pointer args);
s7_pointer g_subtract_2f(s7_scheme *sc, s7_pointer args);
s7_pointer g_subtract_f2(s7_scheme *sc, s7_pointer args);
s7_pointer multiply_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer divide_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer g_invert_x(s7_scheme *sc, s7_pointer args);
s7_pointer g_divide_by_2(s7_scheme *sc, s7_pointer args);
s7_pointer min_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr);
s7_pointer max_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr);
s7_pointer less_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer g_less_xi(s7_scheme *sc, s7_pointer args);
s7_pointer g_less_x0(s7_scheme *sc, s7_pointer args);
s7_pointer g_less_xf(s7_scheme *sc, s7_pointer args);
s7_pointer greater_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer g_greater_xi(s7_scheme *sc, s7_pointer args);
s7_pointer g_greater_xf(s7_scheme *sc, s7_pointer args);
s7_pointer g_greater_2(s7_scheme *sc, s7_pointer args);
s7_pointer leq_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer g_leq_xi(s7_scheme *sc, s7_pointer args);
s7_pointer g_leq_ixx(s7_scheme *sc, s7_pointer args);
s7_pointer geq_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer g_geq_xi(s7_scheme *sc, s7_pointer args);
s7_pointer g_geq_xf(s7_scheme *sc, s7_pointer args);
s7_pointer log_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer random_chooser (s7_scheme* sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer g_random_1 (s7_scheme* sc, s7_pointer args);
s7_pointer g_random_i (s7_scheme* sc, s7_pointer args);
s7_pointer g_random_f (s7_scheme* sc, s7_pointer args);
s7_pointer char_equal_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer char_greater_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr);
s7_pointer char_less_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr);
s7_pointer g_read_char_1(s7_scheme *sc, s7_pointer args);
s7_pointer char_position_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer string_greater_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer string_less_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer string_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer string_append_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer string_substring_chooser(s7_scheme *sc, s7_pointer func, int32_t unused_args, s7_pointer expr);
s7_pointer string_copy_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer write_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer vector_ref_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr);
s7_pointer vector_set_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr);
s7_pointer complex_vector_ref_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr);
s7_pointer complex_vector_set_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr);
s7_pointer float_vector_ref_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr);
s7_pointer float_vector_set_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr);
s7_pointer int_vector_ref_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr);
s7_pointer int_vector_set_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr);
s7_pointer byte_vector_ref_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr);
s7_pointer byte_vector_set_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr);
s7_pointer hash_table_set_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer hash_table_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr);
s7_pointer list_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr);
s7_pointer list_ref_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer assoc_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer member_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer memq_chooser(s7_scheme *sc, s7_pointer func, int32_t unused_args, s7_pointer expr);
s7_pointer g_dynamic_wind_unchecked(s7_scheme *sc, s7_pointer args);
s7_pointer g_dynamic_wind_body(s7_scheme *sc, s7_pointer args);
s7_pointer g_dynamic_wind_init(s7_scheme *sc, s7_pointer args);
s7_pointer outlet_chooser(s7_scheme *sc, s7_pointer func, int32_t num_args, s7_pointer expr);
s7_pointer inlet_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer g_simple_inlet(s7_scheme *sc, s7_pointer args);
s7_pointer sublet_chooser(s7_scheme *sc, s7_pointer func, int32_t num_args, s7_pointer expr);
s7_pointer g_sublet_curlet(s7_scheme *sc, s7_pointer args);
s7_pointer let_ref_chooser(s7_scheme *sc, s7_pointer func, int32_t unused_args, s7_pointer expr);
s7_pointer g_cdr_let_ref(s7_scheme *sc, s7_pointer args);
s7_pointer g_starlet_ref(s7_scheme *sc, s7_pointer args);
s7_pointer g_rootlet_ref(s7_scheme *sc, s7_pointer args);
s7_pointer let_set_chooser(s7_scheme *sc, s7_pointer func, int32_t unused_args, s7_pointer expr);
s7_pointer g_cdr_let_set(s7_scheme *sc, s7_pointer args);
s7_pointer g_unlet_set(s7_scheme *sc, s7_pointer args);
s7_pointer g_starlet_set(s7_scheme *sc, s7_pointer args);
s7_pointer list_values_chooser(s7_scheme *sc, s7_pointer func, int32_t unused_args, s7_pointer expr);
s7_pointer g_simple_list_values(s7_scheme *sc, s7_pointer args);

s7_pointer make_function_with_class(s7_scheme *sc, s7_pointer cls, const char *name, s7_function f,
					   int32_t required_args, int32_t optional_args, bool rest_arg)
{
  s7_pointer func = s7_make_safe_function(sc, name, f, required_args, optional_args, rest_arg, NULL);
  s7_function_set_class(sc, func, cls);
  c_function_set_signature(func, c_function_signature(cls));
  return(func);
}

s7_pointer make_unsafe_function_with_class(s7_scheme *sc, s7_pointer cls, const char *name, s7_function f,
						  int32_t required_args, int32_t optional_args, bool rest_arg)
{
  s7_pointer func = s7_make_function(sc, name, f, required_args, optional_args, rest_arg, NULL);
  s7_function_set_class(sc, func, cls);
  c_function_set_signature(func, c_function_signature(cls));
  return(func);
}

s7_pointer set_function_chooser(s7_pointer sym, s7_pointer (*chooser)(s7_scheme *sc, s7_pointer f, int32_t args, s7_pointer expr))
{
  s7_pointer func = global_value(sym);
  c_function_chooser(func) = chooser;
  return(func);
}

void init_choosers(s7_scheme *sc)
{
  s7_pointer func;

  /* + */
  func = set_function_chooser(sc->add_symbol, add_chooser);
  sc->add_class = c_function_class(func);
  sc->add_2 = make_function_with_class(sc, func, "+", g_add_2, 2, 0, false);
  sc->add_3 = make_function_with_class(sc, func, "+", g_add_3, 3, 0, false);
  sc->add_4 = make_function_with_class(sc, func, "+", g_add_4, 4, 0, false);
  sc->add_1x = make_function_with_class(sc, func, "+", g_add_1x, 2, 0, false);
  sc->add_x1 = make_function_with_class(sc, func, "+", g_add_x1, 2, 0, false);
  sc->add_i_random = make_function_with_class(sc, func, "+", g_add_i_random, 2, 0, false);

  /* - */
  func = set_function_chooser(sc->subtract_symbol, subtract_chooser);
  sc->subtract_class = c_function_class(func);
  sc->subtract_1 = make_function_with_class(sc, func, "-", g_subtract_1, 1, 0, false);
  sc->subtract_2 = make_function_with_class(sc, func, "-", g_subtract_2, 2, 0, false);
  sc->subtract_3 = make_function_with_class(sc, func, "-", g_subtract_3, 3, 0, false);
  sc->subtract_x1 = make_function_with_class(sc, func, "-", g_subtract_x1, 2, 0, false);
  sc->subtract_2f = make_function_with_class(sc, func, "-", g_subtract_2f, 2, 0, false);
  sc->subtract_f2 = make_function_with_class(sc, func, "-", g_subtract_f2, 2, 0, false);

  /* * */
  func = set_function_chooser(sc->multiply_symbol, multiply_chooser);
  sc->multiply_class = c_function_class(func);
  sc->multiply_2 = make_function_with_class(sc, func, "*", g_multiply_2, 2, 0, false);
  sc->multiply_3 = make_function_with_class(sc, func, "*", g_multiply_3, 3, 0, false);

  /* / */
  func = set_function_chooser(sc->divide_symbol, divide_chooser);
  sc->invert_1 = make_function_with_class(sc, func, "/", g_invert_1, 1, 0, false);
  sc->divide_2 = make_function_with_class(sc, func, "/", g_divide_2, 2, 0, false);
  sc->invert_x = make_function_with_class(sc, func, "/", g_invert_x, 2, 0, false);
  sc->divide_by_2 = make_function_with_class(sc, func, "/", g_divide_by_2, 2, 0, false);

  /* = */
  func = set_function_chooser(sc->num_eq_symbol, num_eq_chooser);
  sc->num_eq_class = c_function_class(func);
  sc->num_eq_2 = make_function_with_class(sc, func, "=", g_num_eq_2, 2, 0, false);
  sc->num_eq_xi = make_function_with_class(sc, func, "=", g_num_eq_xi, 2, 0, false);
  sc->num_eq_ix = make_function_with_class(sc, func, "=", g_num_eq_ix, 2, 0, false);

  /* min */
  func = set_function_chooser(sc->min_symbol, min_chooser);
  sc->min_2 = make_function_with_class(sc, func, "s7-min", g_min_2, 2, 0, false);
  sc->min_3 = make_function_with_class(sc, func, "s7-min", g_min_3, 3, 0, false);

  /* max */
  func = set_function_chooser(sc->max_symbol, max_chooser);
  sc->max_2 = make_function_with_class(sc, func, "s7-max", g_max_2, 2, 0, false);
  sc->max_3 = make_function_with_class(sc, func, "s7-max", g_max_3, 3, 0, false);

  /* < */
  func = set_function_chooser(sc->lt_symbol, less_chooser);
  sc->less_xi = make_function_with_class(sc, func, "<", g_less_xi, 2, 0, false);
  sc->less_x0 = make_function_with_class(sc, func, "<", g_less_x0, 2, 0, false);
  sc->less_xf = make_function_with_class(sc, func, "<", g_less_xf, 2, 0, false);
  sc->less_2 = make_function_with_class(sc, func, "<", g_less_2, 2, 0, false);

  /* > */
  func = set_function_chooser(sc->gt_symbol, greater_chooser);
  sc->greater_xi = make_function_with_class(sc, func, ">", g_greater_xi, 2, 0, false);
  sc->greater_xf = make_function_with_class(sc, func, ">", g_greater_xf, 2, 0, false);
  sc->greater_2 = make_function_with_class(sc, func, ">", g_greater_2, 2, 0, false);

  /* <= */
  func = set_function_chooser(sc->leq_symbol, leq_chooser);
  sc->leq_xi = make_function_with_class(sc, func, "<=", g_leq_xi, 2, 0, false);
  sc->leq_2 = make_function_with_class(sc, func, "<=", g_leq_2, 2, 0, false);
  sc->leq_ixx = make_function_with_class(sc, func, "<=", g_leq_ixx, 3, 0, false);

  /* >= */
  func = set_function_chooser(sc->geq_symbol, geq_chooser);
  sc->geq_xi = make_function_with_class(sc, func, ">=", g_geq_xi, 2, 0, false);
  sc->geq_xf = make_function_with_class(sc, func, ">=", g_geq_xf, 2, 0, false);
  sc->geq_2 = make_function_with_class(sc, func, ">=", g_geq_2, 2, 0, false);

  /* log */
  func = set_function_chooser(sc->log_symbol, log_chooser);
  sc->int_log2 = make_function_with_class(sc, func, "log", g_int_log2, 2, 0, false);

  /* logior */
  func = set_function_chooser(sc->logior_symbol, logior_chooser);
  sc->logior_2 = make_function_with_class(sc, func, "logior", g_logior_2, 2, 0, false);
  sc->logior_ii = make_function_with_class(sc, func, "logior", g_logior_ii, 2, 0, false);

  /* logand */
  func = set_function_chooser(sc->logand_symbol, logand_chooser);
  sc->logand_2 = make_function_with_class(sc, func, "logand", g_logand_2, 2, 0, false);
  sc->logand_ii = make_function_with_class(sc, func, "logand", g_logand_ii, 2, 0, false);

  /* logxor */
  func = set_function_chooser(sc->logxor_symbol, logxor_chooser);
  sc->logxor_2 = make_function_with_class(sc, func, "logxor", g_logxor_2, 2, 0, false);

  /* ash */
  func = set_function_chooser(sc->ash_symbol, ash_chooser);
  sc->ash_ii = make_function_with_class(sc, func, "ash", g_ash_ii, 2, 0, false);
  sc->ash_ic = make_function_with_class(sc, func, "ash", g_ash_ic, 2, 0, false);

  /* random */
  func = set_function_chooser(sc->random_symbol, random_chooser);
  sc->random_1 = make_function_with_class(sc, func, "random", g_random_1, 1, 0, false);
  sc->random_i = make_function_with_class(sc, func, "random", g_random_i, 1, 0, false);
  sc->random_f = make_function_with_class(sc, func, "random", g_random_f, 1, 0, false);

  /* defined? */
  func = set_function_chooser(sc->is_defined_symbol, is_defined_chooser);
  sc->is_defined_in_rootlet = make_function_with_class(sc, func, "defined?", g_is_defined_in_rootlet, 2, 0, false);
  sc->is_defined_in_unlet = make_function_with_class(sc, func, "defined?", g_is_defined_in_unlet, 2, 0, false);

  /* char=? */
  func = set_function_chooser(sc->char_eq_symbol, char_equal_chooser);
  sc->simple_char_eq = make_function_with_class(sc, func, "char=?", g_simple_char_eq, 2, 0, false);
  sc->simple_char_eq1 = make_function_with_class(sc, func, "char=?", g_simple_char_eq1, 2, 0, false);
  sc->simple_char_eq2 = make_function_with_class(sc, func, "char=?", g_simple_char_eq2, 2, 0, false);
  sc->char_equal_2 = make_function_with_class(sc, func, "char=?", g_char_equal_2, 2, 0, false);

  /* char>? */
  func = set_function_chooser(sc->char_gt_symbol, char_greater_chooser);
  sc->char_greater_2 = make_function_with_class(sc, func, "char>?", g_char_greater_2, 2, 0, false);

  /* char<? */
  func = set_function_chooser(sc->char_lt_symbol, char_less_chooser);
  sc->char_less_2 = make_function_with_class(sc, func, "char<?", g_char_less_2, 2, 0, false);

  /* read-char */
  func = set_function_chooser(sc->read_char_symbol, read_char_chooser);
  sc->read_char_1 = make_function_with_class(sc, func, "read-char", g_read_char_1, 1, 0, false);

  /* char-position */
  func = set_function_chooser(sc->char_position_symbol, char_position_chooser);
  sc->char_position_csi = make_function_with_class(sc, func, "char-position", g_char_position_csi, 2, 1, false);

  /* string=? */
  func = set_function_chooser(sc->string_eq_symbol, string_equal_chooser);
  sc->string_equal_2 = make_function_with_class(sc, func, "string=?", g_string_equal_2, 2, 0, false);
  sc->string_equal_2c = make_function_with_class(sc, func, "string=?", g_string_equal_2c, 2, 0, false);

  /* substring */
  /* sc->substring_uncopied = s7_make_safe_function(sc, "substring", g_substring_uncopied, 1, 2, false, NULL); */ /* now exported to Scheme 28-May-24 */
  sc->substring_uncopied = global_value(sc->substring_uncopied_symbol);
  s7_function_set_class(sc, sc->substring_uncopied, global_value(sc->substring_symbol));

  /* string>? */
  func = set_function_chooser(sc->string_gt_symbol, string_greater_chooser);
  sc->string_greater_2 = make_function_with_class(sc, func, "string>?", g_string_greater_2, 2, 0, false);

  /* string<? */
  func = set_function_chooser(sc->string_lt_symbol, string_less_chooser);
  sc->string_less_2 = make_function_with_class(sc, func, "string<?", g_string_less_2, 2, 0, false);

  /* string */
  func = set_function_chooser(sc->string_symbol, string_chooser);
  sc->string_c1 = make_function_with_class(sc, func, "string", s7i_string_c1, 1, 0, false);

  /* string-append */
  func = set_function_chooser(sc->string_append_symbol, string_append_chooser);
  sc->string_append_2 = make_function_with_class(sc, func, "string-append", g_string_append_2, 2, 0, false);

  /* string-ref et al */
  set_function_chooser(sc->string_ref_symbol, string_substring_chooser);
  set_function_chooser(sc->string_to_symbol_symbol, string_substring_chooser); /* not string_to_number here (not const char*??) */
  set_function_chooser(sc->string_to_keyword_symbol, string_substring_chooser);
  set_function_chooser(sc->string_position_symbol, string_substring_chooser);
  set_function_chooser(sc->string_geq_symbol, string_substring_chooser);
  set_function_chooser(sc->string_leq_symbol, string_substring_chooser);
  set_function_chooser(sc->string_copy_symbol, string_copy_chooser);
  set_function_chooser(sc->eval_string_symbol, string_substring_chooser);
  set_function_chooser(sc->symbol_symbol, string_substring_chooser);
  set_function_chooser(sc->string_to_byte_vector_symbol, string_substring_chooser);
  /* if the function assumes a null-terminated string, substring needs to return a copy (which assume this?) */
#if !WITH_PURE_S7
  set_function_chooser(sc->string_length_symbol, string_substring_chooser);
  set_function_chooser(sc->string_to_list_symbol, string_substring_chooser);
#endif

  /* also: directory->list substring with-input-from-file with-input-from-string with-output-to-file open-output-file open-input-file
   *   system load getenv file-mtime gensym directory? call-with-output-file delete-file call-with-input-file call-with-input-string open-input-string
   *   length et al?
   */

  /* symbol->string */
  func = global_value(sc->symbol_to_string_symbol);
  sc->symbol_to_string_uncopied = s7_make_safe_function(sc, "symbol->string", g_symbol_to_string_uncopied, 1, 0, false, NULL);
  s7_function_set_class(sc, sc->symbol_to_string_uncopied, func);

  /* symbol->value */
  func = global_value(sc->symbol_to_value_symbol);
  set_function_chooser(sc->symbol_to_value_symbol, symbol_to_value_chooser);
  sc->sv_unlet_ref = make_function_with_class(sc, func, "symbol->value", g_sv_unlet_ref, 1, 1, false);

  /* display */
  func = set_function_chooser(sc->display_symbol, display_chooser);
  sc->display_f = make_function_with_class(sc, func, "display", g_display_f, 2, 0, false);
  sc->display_2 = make_function_with_class(sc, func, "display", g_display_2, 2, 0, false);

  /* write */
  func = set_function_chooser(sc->write_symbol, write_chooser);
  sc->write_2 = make_function_with_class(sc, func, "write", g_write_2, 2, 0, false);

  /* vector */
  func = set_function_chooser(sc->vector_symbol, vector_chooser);
  sc->vector_2 = make_function_with_class(sc, func, "vector", g_vector_2, 2, 0, false);
  sc->vector_3 = make_function_with_class(sc, func, "vector", g_vector_3, 3, 0, false);

  /* vector-ref */
  func = set_function_chooser(sc->vector_ref_symbol, vector_ref_chooser);
  sc->vector_ref_2 = make_function_with_class(sc, func, "vector-ref", g_vector_ref_2, 2, 0, false);
  sc->vector_ref_3 = make_function_with_class(sc, func, "vector-ref", g_vector_ref_3, 3, 0, false);

  /* vector-set! */
  func = set_function_chooser(sc->vector_set_symbol, vector_set_chooser);
  sc->vector_set_3 = make_function_with_class(sc, func, "vector-set!", g_vector_set_3, 3, 0, false);
  sc->vector_set_4 = make_function_with_class(sc, func, "vector-set!", g_vector_set_4, 4, 0, false);

  /* complex-vector-ref */
  func = set_function_chooser(sc->complex_vector_ref_symbol, complex_vector_ref_chooser);
  sc->cv_ref_2 = make_function_with_class(sc, func, "complex-vector-ref", g_cv_ref_2, 2, 0, false);

  /* complex-vector-set */
  func = set_function_chooser(sc->complex_vector_set_symbol, complex_vector_set_chooser);
  sc->cv_set_3 = make_function_with_class(sc, func, "complex-vector-set!", g_cv_set_3, 3, 0, false);
  sc->complex_wrapped = make_function_with_class(sc, func, "complex", g_complex_wrapped, 2, 0, false); /* not used currently? */

  /* float-vector-ref */
  func = set_function_chooser(sc->float_vector_ref_symbol, float_vector_ref_chooser);
  sc->fv_ref_2 = make_function_with_class(sc, func, "float-vector-ref", g_fv_ref_2, 2, 0, false);
  sc->fv_ref_3 = make_function_with_class(sc, func, "float-vector-ref", g_fv_ref_3, 3, 0, false);

  /* float-vector-set */
  func = set_function_chooser(sc->float_vector_set_symbol, float_vector_set_chooser);
  sc->fv_set_3 = make_function_with_class(sc, func, "float-vector-set!", g_fv_set_3, 3, 0, false);

  /* int-vector-ref */
  func = set_function_chooser(sc->int_vector_ref_symbol, int_vector_ref_chooser);
  sc->iv_ref_2 = make_function_with_class(sc, func, "int-vector-ref", g_iv_ref_2, 2, 0, false);
  sc->iv_ref_3 = make_function_with_class(sc, func, "int-vector-ref", g_iv_ref_3, 3, 0, false);

  /* int-vector-set */
  func = set_function_chooser(sc->int_vector_set_symbol, int_vector_set_chooser);
  sc->iv_set_3 = make_function_with_class(sc, func, "int-vector-set!", g_iv_set_3, 3, 0, false);

  /* byte-vector-ref */
  func = set_function_chooser(sc->byte_vector_ref_symbol, byte_vector_ref_chooser);
  sc->bv_ref_2 = make_function_with_class(sc, func, "byte-vector-ref", g_bv_ref_2, 2, 0, false);
  sc->bv_ref_3 = make_function_with_class(sc, func, "byte-vector-ref", g_bv_ref_3, 3, 0, false);

  /* byte-vector-set */
  func = set_function_chooser(sc->byte_vector_set_symbol, byte_vector_set_chooser);
  sc->bv_set_3 = make_function_with_class(sc, func, "byte-vector-set!", g_bv_set_3, 3, 0, false);

  /* list-set! */
  func = set_function_chooser(sc->list_set_symbol, list_set_chooser);
  sc->list_set_i = make_function_with_class(sc, func, "list-set!", g_list_set_i, 3, 0, false);

  /* hash-table-ref */
  func = set_function_chooser(sc->hash_table_ref_symbol, hash_table_ref_chooser);
  sc->hash_table_ref_2 = make_function_with_class(sc, func, "hash-table-ref", g_hash_table_ref_2, 2, 0, false);

  /* hash-table-set! */
  set_function_chooser(sc->hash_table_set_symbol, hash_table_set_chooser);

  /* hash-table */
  func = set_function_chooser(sc->hash_table_symbol, hash_table_chooser);
  sc->hash_table_2 = make_function_with_class(sc, func, "hash-table", g_hash_table_2, 2, 0, false);

  /* format */
  func = set_function_chooser(sc->format_symbol, format_chooser);
  sc->format_f = make_function_with_class(sc, func, "format", g_format_f, 1, 0, true);
  /* sc->format_nr = make_function_with_class(sc, func, "format", g_format_nr, 1, 0, true); */
  sc->format_no_column = make_function_with_class(sc, func, "format", g_format_no_column, 1, 0, true);
  sc->format_just_control_string = make_function_with_class(sc, func, "format", g_format_just_control_string, 2, 0, false);
  sc->format_as_objstr = make_function_with_class(sc, func, "format", g_format_as_objstr, 3, 0, true);

  /* list */
  func = set_function_chooser(sc->list_symbol, list_chooser);
  sc->list_0 = make_function_with_class(sc, func, "list", g_list_0, 0, 0, false);
  sc->list_1 = make_function_with_class(sc, func, "list", g_list_1, 1, 0, false);
  sc->list_2 = make_function_with_class(sc, func, "list", g_list_2, 2, 0, false);
  sc->list_3 = make_function_with_class(sc, func, "list", g_list_3, 3, 0, false);
  sc->list_4 = make_function_with_class(sc, func, "list", g_list_4, 4, 0, false);

  /* append */
  func = set_function_chooser(sc->append_symbol, append_chooser);
  sc->append_2 = make_function_with_class(sc, func, "append", g_append_2, 2, 0, false);

  /* list-ref */
  func = set_function_chooser(sc->list_ref_symbol, list_ref_chooser);
  sc->list_ref_at_0 = make_function_with_class(sc, func, "list", g_list_ref_at_0, 2, 0, false);
  sc->list_ref_at_1 = make_function_with_class(sc, func, "list", g_list_ref_at_1, 2, 0, false);
  sc->list_ref_at_2 = make_function_with_class(sc, func, "list", g_list_ref_at_2, 2, 0, false);

  /* assoc */
  set_function_chooser(sc->assoc_symbol, assoc_chooser);

  /* member */
  set_function_chooser(sc->member_symbol, member_chooser);

  /* memq */
  func = set_function_chooser(sc->memq_symbol, memq_chooser);  /* in pure-s7, use member here */
  sc->memq_2 = make_function_with_class(sc, func, "memq", g_memq_2, 2, 0, false);
  sc->memq_3 = make_function_with_class(sc, func, "memq", g_memq_3, 2, 0, false);
  sc->memq_4 = make_function_with_class(sc, func, "memq", g_memq_4, 2, 0, false);
  sc->memq_any = make_function_with_class(sc, func, "memq", g_memq_any, 2, 0, false);

  /* tree-set-memq */
  func = set_function_chooser(sc->tree_set_memq_symbol, tree_set_memq_chooser);
  sc->tree_set_memq_syms = make_function_with_class(sc, func, "tree-set-memq", g_tree_set_memq_syms, 2, 0, false);

  /* dynamic-wind */
  func = set_function_chooser(sc->dynamic_wind_symbol, dynamic_wind_chooser);
  sc->dynamic_wind_unchecked = make_unsafe_function_with_class(sc, func, "dynamic-wind", g_dynamic_wind_unchecked, 3, 0, false);
  sc->dynamic_wind_body = make_unsafe_function_with_class(sc, func, "dynamic-wind", g_dynamic_wind_body, 3, 0, false);
  sc->dynamic_wind_init = make_unsafe_function_with_class(sc, func, "dynamic-wind", g_dynamic_wind_init, 3, 0, false);

  /* unlet */
  sc->unlet_disabled = make_function_with_class(sc, global_value(sc->unlet_symbol), "unlet", g_unlet_disabled, 0, 0, false);

  /* outlet */
  func = set_function_chooser(sc->outlet_symbol, outlet_chooser);
  sc->outlet_unlet = make_function_with_class(sc, func, "outlet", g_outlet_unlet, 1, 0, false);

  /* inlet */
  func = set_function_chooser(sc->inlet_symbol, inlet_chooser);
  sc->simple_inlet = make_function_with_class(sc, func, "inlet", g_simple_inlet, 0, 0, true);

  /* sublet */
  func = set_function_chooser(sc->sublet_symbol, sublet_chooser);
  sc->sublet_curlet = make_function_with_class(sc, func, "sublet", g_sublet_curlet, 3, 0, false);

  /* let-ref */
  func = set_function_chooser(sc->let_ref_symbol, let_ref_chooser);
  sc->cdr_let_ref = make_function_with_class(sc, func, "let-ref", g_cdr_let_ref, 2, 0, false);
  sc->starlet_ref = make_function_with_class(sc, func, "let-ref", g_starlet_ref, 2, 0, false);
  sc->rootlet_ref = make_function_with_class(sc, func, "let-ref", g_rootlet_ref, 2, 0, false);
  sc->curlet_ref = make_function_with_class(sc, func, "let-ref", g_curlet_ref, 2, 0, false);
  sc->unlet_ref = make_function_with_class(sc, func, "let-ref", g_unlet_ref, 2, 0, false);

  /* let-set */
  func = set_function_chooser(sc->let_set_symbol, let_set_chooser);
  sc->cdr_let_set = make_function_with_class(sc, func, "let-set!", g_cdr_let_set, 3, 0, false);
  sc->unlet_set = make_function_with_class(sc, func, "let-set!", g_unlet_set, 3, 0, false);
  sc->starlet_set = make_function_with_class(sc, func, "let-set!", g_starlet_set, 3, 0, false);

  /* values */
  func = set_function_chooser(sc->values_symbol, values_chooser);
  sc->values_uncopied = make_unsafe_function_with_class(sc, func, "values", splice_in_values, 0, 0, true);

  /* list-values */
  func = set_function_chooser(sc->list_values_symbol, list_values_chooser);
  sc->simple_list_values = make_function_with_class(sc, func, "list-values", g_simple_list_values, 0, 0, true);

  sc->restore_setter = s7_make_function(sc, "#<restore-setter>", g_restore_setter, 1, 0, false, "map closure-setter restoration (for dynamic-unwind)");
}
