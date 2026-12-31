/* Inline translation-unit fragment: s7_inline_field_bridges.h (moved verbatim from src/s7.c).
 * Included at original position; single translation unit and symbol linkage preserved. */
#line 10389
#line 12114 "s7.c"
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
s7_pointer find_uncomplicated_symbol(s7_scheme *sc, s7_pointer symbol, s7_pointer symbols);
bool s7i_safe_arg_findable(s7_scheme *sc, s7_pointer a, s7_pointer l) { return arg_findable(sc, a, l); }
s7_pointer s7i_safe_find_uncomplicated_symbol(s7_scheme *sc, s7_pointer s, s7_pointer l) { return find_uncomplicated_symbol(sc, s, l); }

bool s7i_is_goto(s7_pointer p) {return(is_goto(p));}
bool s7i_is_continuation(s7_pointer p) {return(is_continuation(p));}

#ifndef S7_NO_COMPLEX_BRIDGE
s7_double s7i_complex_vector_real(s7_pointer vec, s7_int index) { return creal(complex_vector(vec, index)); }
s7_double s7i_complex_vector_imag(s7_pointer vec, s7_int index) { return cimag(complex_vector(vec, index)); }
#endif


