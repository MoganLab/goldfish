/* s7_sort.c - extracted from s7.c
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "s7_internal.h"
#include "s7_sort.h"
int32_t s7i_sort_scheme_strcmp(s7_pointer a, s7_pointer b);
void s7i_sort_clear_all_optimizations(s7_scheme *sc, s7_pointer p);
bool s7i_sort_arglist_has_rest(s7_scheme *sc, s7_pointer args);
bool s7i_sort_c_function_is_ok(s7_scheme *sc, s7_pointer x);
s7_pointer s7i_sort_make_let_two(s7_scheme *sc, s7_pointer ol, s7_pointer s1, s7_pointer v1, s7_pointer s2, s7_pointer v2);
s7_pointer s7i_sort_inline_make_let_two(s7_scheme *sc, s7_pointer ol, s7_pointer s1, s7_pointer v1, s7_pointer s2, s7_pointer v2);
s7_pointer s7i_ld_eval(s7_scheme *sc, int32_t first_op);
void s7i_sort_push_no_args(s7_scheme *sc, int32_t op, s7_pointer code);
void s7i_sort_gc_protect2(s7_scheme *sc, s7_pointer x, s7_pointer y);
void s7i_sort_add_vector(s7_scheme *sc, s7_pointer p);
#include "s7_internal_helpers.h"
#include "s7_optimizer_internal.h"
extern s7_pointer an_eq_func_string, a_sequence_string;
#ifndef FILLED
#define FILLED true
#endif

#include "s7_scheme_base.h"
#include "s7_scheme_inexact.h"
#include "s7_scheme_complex.h"
#include "s7_scheme_char.h"
#include "s7_scheme_cxr.h"
#include "s7_scheme_format.h"
#include "s7_scheme_let.h"
#include "s7_scheme_read.h"
#include "s7_scheme_write.h"
#include "s7_scheme_symbol.h"
#include "s7_scheme_predicate.h"
#include "s7_liii_bitwise.h"
#include "s7_liii_list.h"
#include "s7_liii_string.h"
#include "s7_liii_vector.h"
#include "s7_liii_hash_table.h"
#include "s7_liii_tree.h"
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
s7_pointer make_vector_1(s7_scheme *sc, s7_int len, bool filled, uint8_t typ);
s7_pointer c_complex_to_s7(s7_scheme *sc, s7_complex z);
void s7i_sort_vector_fill(s7_pointer vec, s7_pointer obj);
void s7i_check_free_heap_size(s7_scheme *sc, s7_int size);
s7_complex s7i_to_c_complex(s7_pointer z);

/* -------------------------------- sort! -------------------------------- */
static int32_t dbl_less(const void *x1, const void *x2)
{
  if ((*((const s7_double *)x1)) < (*((const s7_double *)x2))) return(-1);
  return(((*((const s7_double *)x1)) > (*((const s7_double *)x2))) ? 1 : 0);
}

static int32_t int_less(const void *x1, const void *x2)
{
  if ((*((const s7_int *)x1)) < (*((const s7_int *)x2))) return(-1);
  return(((*((const s7_int *)x1)) > (*((const s7_int *)x2))) ? 1 : 0);
}

static int32_t dbl_greater(const void *x1, const void *x2) {return(-dbl_less(x1, x2));}
static int32_t int_greater(const void *x1, const void *x2) {return(-int_less(x1, x2));}

static int32_t byte_less(const void *x1, const void *x2)
{
  if ((*((const uint8_t *)x1)) < (*((const uint8_t *)x2))) return(-1);
  return(((*((const uint8_t *)x1)) > (*((const uint8_t *)x2))) ? 1 : 0);
}

static int32_t byte_greater(const void *x1, const void *x2) {return(-byte_less(x1, x2));}

static int32_t dbl_less_2(const void *x1, const void *x2)
{
  s7_double x = real(*((const s7_pointer *)x1));
  s7_double y = real(*((const s7_pointer *)x2));
  if (x < y) return(-1);
  return((x > y) ? 1 : 0);
}

static int32_t int_less_2(const void *x1, const void *x2)
{
  s7_int i1 = integer(*((const s7_pointer *)x1));
  s7_int i2 = integer(*((const s7_pointer *)x2));
  if (i1 < i2) return(-1);
  return((i1 > i2) ? 1 : 0);
}

static int32_t dbl_greater_2(const void *x1, const void *x2) {return(-dbl_less_2(x1, x2));}
static int32_t int_greater_2(const void *x1, const void *x2) {return(-int_less_2(x1, x2));}

static int32_t str_less_2(const void *s1, const void *s2)
{
  s7_pointer str1 = (*((const s7_pointer *)s1));
  s7_pointer str2 = (*((const s7_pointer *)s2));
  return(s7i_sort_scheme_strcmp(str1, str2));
}

static int32_t str_greater_2(const void *s1, const void *s2) {return(-str_less_2(s1, s2));}

static int32_t chr_less_2(const void *p1, const void *p2)
{
  uint8_t c1 = character(*((const s7_pointer *)p1));
  uint8_t c2 = character(*((const s7_pointer *)p2));
  if (c1 < c2) return(-1);
  return((c1 > c2) ? 1 : 0);
}

static int32_t chr_greater_2(const void *c1, const void *c2) {return(-chr_less_2(c1, c2));}

#if MS_WINDOWS || defined(__APPLE__) || defined(__FreeBSD__)
struct sort_r_data {void *arg; int32_t (*compar)(const void *a1, const void *a2, void *aarg);};

static int32_t sort_r_arg_swap(void *s, const void *aa, const void *bb)
{
  struct sort_r_data *ss = (struct sort_r_data*)s;
  return (ss->compar)(aa, bb, ss->arg);
}
#endif

/* qsort_r in Linux requires _GNU_SOURCE and is different from q_sort_r in FreeBSD, neither matches qsort_s in Windows
 *   this code tested only in Linux and the mac -- my virtualbox freebsd died, netbsd and openbsd run using fallback code.
 *
 *   qsort_r allocates an internal array (msort.c line 221) if the original array is > 1024 elements (or whatever),
 *   then calls the sort comparison function in a loop, after which it frees its temporary array.  This is an unavoidable
 *   memory leak if the comparison function calls s7_error (or its equivalent) which longjmps to the nearest catch
 *   (or, sigh, segfaults if none exists).  I can't see any way to hack around this memory leak -- don't raise
 *   an error in the sort function!
 */
static void local_qsort_r(void *base, size_t nmemb, size_t size, int32_t (*compar)(const void *, const void *, void *), void *arg)
{
#if (defined(__linux__)) && (defined(__GLIBC__)) /* __GLIBC__ because musl does not have qsort_r and has no way to detect it */
  qsort_r(base, nmemb, size, compar, arg);
#else
#if defined(__APPLE__) || defined(__FreeBSD__) /* not in OpenBSD or NetBSD as far as I can tell */
  struct sort_r_data tmp = {arg, compar};
  qsort_r(base, nmemb, size, &tmp, &sort_r_arg_swap);
#else
#if MS_WINDOWS
  struct sort_r_data tmp = {arg, compar};
  qsort_s(base, nmemb, size, sort_r_arg_swap, &tmp);
#else
    /* from the Net somewhere, by "Pete", about 25 times slower than libc's qsort_r in this context */
  if (nmemb > 1)
    {
      uint8_t *array = (uint8_t *)base;
      const uint8_t *after = (uint8_t *)(nmemb * size + array);
      size_t h, t;
      nmemb /= 4;
      h = nmemb + 1;
      for (t = 1; nmemb != 0; nmemb /= 4)
	t *= 2;
      do {
	size_t bytes = h * size;
	uint8_t *i = (uint8_t *)(array + bytes);
	uint8_t *k;
	do {
	  uint8_t *j = (uint8_t *)(i - bytes);
	  if (compar(j, i, arg) > 0)
	    {
	      k = i;
	      do {
		uint8_t *p1 = j, *p2 = k;
		const uint8_t *end = (uint8_t *)(p2 + size);
		do {
		  uint8_t swap = *p1;
		  *p1++ = *p2;
		  *p2++ = swap;
		} while (p2 != end);
		if (bytes + array > j)
		  break;
		k = j;
		j -= bytes;
	      } while (compar(j, k, arg) > 0);
	    }
	  i += size;
	} while (i != after);
	t /= 2;
	h = t * t - t * 3 / 2 + 1;
      } while (t != 0);
    }
#endif
#endif
#endif
}

static int32_t vector_sort(const void *v1, const void *v2, void *arg)
{
  s7_scheme *sc = (s7_scheme *)arg;
  return(((*(sc->sort_f))(sc, (*(const s7_pointer *)v1), (*(const s7_pointer *)v2))) ? -1 : 1);
}

static int32_t vector_sort_lt(const void *v1, const void *v2, void *arg) /* for qsort_r */
{
  s7_pointer i1 = (*(const s7_pointer *)v1);
  s7_pointer i2 = (*(const s7_pointer *)v2);
  if ((is_t_integer(i1)) && (is_t_integer(i2)))
    return((integer(i1) < integer(i2)) ? -1 : 1);
  return((lt_b_7pp((s7_scheme *)arg, i1, i2)) ? -1 : 1);
}

static int32_t vector_car_sort(const void *v1, const void *v2, void *arg)
{
  s7_scheme *sc = (s7_scheme *)arg;
  s7_pointer a = (*(const s7_pointer *)v1);
  s7_pointer b = (*(const s7_pointer *)v2);
  a = (is_pair(a)) ? car(a) : g_car(sc, set_plist_1(sc, a));
  b = (is_pair(b)) ? car(b) : g_car(sc, set_plist_1(sc, b));
  return(((*(sc->sort_f))(sc, a, b)) ? -1 : 1);
}

static int32_t vector_cdr_sort(const void *v1, const void *v2, void *arg)
{
  s7_scheme *sc = (s7_scheme *)arg;
  s7_pointer a = (*(const s7_pointer *)v1);
  s7_pointer b = (*(const s7_pointer *)v2);
  a = (is_pair(a)) ? cdr(a) : g_cdr(sc, set_plist_1(sc, a));
  b = (is_pair(b)) ? cdr(b) : g_cdr(sc, set_plist_1(sc, b));
  return(((*(sc->sort_f))(sc, a, b)) ? -1 : 1);
}

static int32_t opt_bool_sort(const void *v1, const void *v2, void *arg)
{
  s7_scheme *sc = (s7_scheme *)arg;
  slot_set_value(sc->sort_v1, (*(const s7_pointer *)v1)); /* first slot in curlet */
  slot_set_value(sc->sort_v2, (*(const s7_pointer *)v2)); /* second slot in curlet */
  return((sc->sort_fb(sc->sort_o)) ? -1 : 1);
}

static int32_t opt_bool_sort_0(const void *v1, const void *v2, void *arg)
{
  s7_scheme *sc = (s7_scheme *)arg;
  slot_set_value(sc->sort_v1, (*(const s7_pointer *)v1)); /* first slot in curlet */
  slot_set_value(sc->sort_v2, (*(const s7_pointer *)v2)); /* second slot in curlet */
  return((sc->sort_fb(sc->sort_o)) ? -1 : 1);
}

static int32_t opt_bool_sort_p(const void *v1, const void *v2, void *arg)
{
  s7_scheme *sc = (s7_scheme *)arg;
  slot_set_value(sc->sort_v1, (*(const s7_pointer *)v1));
  slot_set_value(sc->sort_v2, (*(const s7_pointer *)v2));
  return((q_temp(sc->opts[0]).fp(sc->opts[0]) == sc->F) ? 1 : -1);
}

#define sort_o1 1
#define q_sort(o, i) o->v[sort_o1 + i]
static inline int32_t begin_bool_sort_bp(s7_scheme *sc, const void *v1, const void *v2, bool int_expr)
{
  s7_int i;
  opt_info *top = sc->opts[0], *o;
  slot_set_value(sc->sort_v1, (*(const s7_pointer *)v1));
  slot_set_value(sc->sort_v2, (*(const s7_pointer *)v2));
  for (i = 0; i < sc->sort_body_len - 1; i++)
    {
      o = q_sort(top, i).o1;
      q_call(o).fp(o);
    }
  o = q_sort(top, i).o1;
  if (int_expr)
    return((q_call(o).fb(o)) ? -1 : 1);
  return((q_call(o).fp(o) != sc->F) ? -1 : 1);
}

static int32_t opt_begin_bool_sort_b(const void *v1, const void *v2, void *arg) {return(begin_bool_sort_bp((s7_scheme *)arg, v1, v2, true));}
static int32_t opt_begin_bool_sort_p(const void *v1, const void *v2, void *arg) {return(begin_bool_sort_bp((s7_scheme *)arg, v1, v2, false));}

static int32_t opt_begin_bool_sort_b2(const void *v1, const void *v2, void *arg)
{
  s7_scheme *sc = (s7_scheme *)arg;
  opt_info *top = sc->opts[0], *o;
  slot_set_value(sc->sort_v1, (*(const s7_pointer *)v1));
  slot_set_value(sc->sort_v2, (*(const s7_pointer *)v2));
  o = q_sort(top, 0).o1;
  q_call(o).fp(o);
  o = q_sort(top, 1).o1;
  return((q_call(o).fb(o)) ? -1 : 1);
}

static int32_t closure_sort(const void *v1, const void *v2, void *arg)
{
  s7_scheme *sc = (s7_scheme *)arg;
  slot_set_value(sc->sort_v1, (*(const s7_pointer *)v1));
  slot_set_value(sc->sort_v2, (*(const s7_pointer *)v2));
  push_stack(sc, OP_EVAL_DONE, sc->sort_body, sc->code);
  sc->code = sc->sort_body; /* this should be ok because we checked in advance that it is a safe closure (no sort! for example) */
  s7i_ld_eval(sc, sc->sort_op);
  return((sc->value != sc->F) ? -1 : 1);
}

static int32_t closure_sort_begin(const void *v1, const void *v2, void *arg)
{
  s7_scheme *sc = (s7_scheme *)arg;
  slot_set_value(sc->sort_v1, (*(const s7_pointer *)v1));
  slot_set_value(sc->sort_v2, (*(const s7_pointer *)v2));
  push_stack(sc, OP_EVAL_DONE, sc->sort_body, sc->code);
  s7i_sort_push_no_args(sc, OP_BEGIN_NO_HOOK, T_Pair(sc->sort_begin));
  sc->code = sc->sort_body;
  s7i_ld_eval(sc, sc->sort_op);
  return((sc->value != sc->F) ? -1 : 1);
}

#define OPT_PRINT 0           /* print info about the opt_* optimizations */
s7_b_7pp_t s7_b_7pp_function(s7_pointer f);

s7_pointer g_sort(s7_scheme *sc, s7_pointer args)
{
  #define H_sort "(sort! sequence less?) sorts a sequence using the function 'less?' to compare elements."
  #define Q_sort s7_make_signature(sc, 3, sc->is_sequence_symbol, sc->is_sequence_symbol, sc->is_procedure_symbol)

  const s7_pointer data = car(args);
  s7_pointer lessp = cadr(args);
  int32_t (*sort_func)(const void *v1, const void *v2, void *arg);

  /* both the intermediate vector (if any) and the current args pointer need GC protection,
   *   but it is a real bother to unprotect args at every return statement, so I'll use temp3
   */
  sc->temp3 = args; /* this is needed but maybe insufficient... if sort is semisafe, we should protect the args, not the list: use OP_GC_PROTECT? */
  if (is_null(data))
    {
      /* (apply sort! () #f) should be an error I think */
      if (type(lessp) < T_CONTINUATION)
	return(method_or_bust(sc, lessp, sc->sort_symbol, args, a_procedure_string, 2));
      if (!s7_is_aritable(sc, lessp, 2))
	wrong_type_error_nr(sc, sc->sort_symbol, 2, lessp, an_eq_func_string);
      return(sc->nil);
    }

  if (!is_sequence(data)) /* precede immutable because #f (for example) is immutable: "can't sort #f because it is immutable" is a joke */
    wrong_type_error_nr(sc, sc->sort_symbol, 1, data, a_sequence_string);
  if (is_immutable(data))
    immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->sort_symbol, data));
  if (is_let(data))
    if_method_exists_return_value(sc, data, sc->sort_symbol, args);

  if (type(lessp) <= T_GOTO)
    return(method_or_bust(sc, lessp, sc->sort_symbol, args, a_procedure_string, 2));
  if (!s7_is_aritable(sc, lessp, 2))
    wrong_type_error_nr(sc, sc->sort_symbol, 2, lessp, an_eq_func_string);
  if ((is_any_macro(lessp)) && (!is_c_macro(lessp)))
    s7i_sort_clear_all_optimizations(sc, closure_body(lessp));
  sort_func = NULL;
  sc->sort_f = NULL;

  if (is_safe_c_function(lessp))    /* (sort! a <) */
    {
      s7_pointer sig = c_function_signature(lessp);
      if ((sig) &&
	  (is_pair(sig)) &&
	  (car(sig) != sc->is_boolean_symbol))
	wrong_type_error_nr(sc, sc->sort_symbol, 2, lessp,
			    wrap_string(sc, "sort! function should return a boolean", 38));
      sc->sort_f = s7_b_7pp_function(lessp);
      if (sc->sort_f) sort_func = (sc->sort_f == lt_b_7pp) ? vector_sort_lt : vector_sort;
    }
  else
    {
      if (is_closure(lessp))
	{
	  const s7_pointer expr = car(closure_body(lessp));
	  const s7_pointer pars = closure_pars(lessp);

	  if ((is_pair(pars)) &&       /* closure args not a symbol, etc */
	      (!s7i_sort_arglist_has_rest(sc, pars)))
	    {
	      if ((is_null(cdr(closure_body(lessp)))) &&
		  (is_optimized(expr)) &&
		  (is_safe_c_op(optimize_op(expr))) &&
		  /* since (sort seq (lambda (a b) ...)) can't return a "safe closure" (the hop bit is off in
		   *   optimize in this case, for some arcane reason), the optimized expression won't be hop_safe,
		   *   but that is irrelevant at this point -- if c_function_is_ok, we're good to go.
		   */
		  ((op_has_hop(expr)) ||
		   ((is_defined_global(car(expr))) &&            /* (sort! x (lambda (car y) (car x)...))! */
		    (s7i_sort_c_function_is_ok(sc, expr)))))
		{
		  const int32_t orig_data = optimize_op(expr);
		  set_optimize_op(expr, optimize_op(expr) | 1);
		  if ((optimize_op(expr) == HOP_SAFE_C_SS) &&
		      (car(pars) == cadr(expr)) &&
		      (cadr(pars) == caddr(expr)))
		    {
		      s7_pointer lp = lookup(sc, car(expr));
		      sc->sort_f = s7_b_7pp_function(lp);
		      if (sc->sort_f)
			{
			  sort_func = (sc->sort_f == lt_b_7pp) ? vector_sort_lt : vector_sort;
			  lessp = lp;
			}}
		  else
		    if (optimize_op(expr) == HOP_SAFE_C_opSq_opSq)
		      {
			const s7_pointer arg1 = cadr(expr), arg2 = caddr(expr);
			if (((car(arg1) == sc->car_symbol) || (car(arg1) == sc->cdr_symbol)) &&
			    (car(arg1) == car(arg2)) &&
			    (car(pars) == cadr(arg1)) &&
			    (cadr(pars) == cadr(arg2)))  /* expr: (< (car a) (car b)) etc */
			  {
			    s7_pointer lp = lookup(sc, car(expr));
			    sc->sort_f = s7_b_7pp_function(lp);
			    if (sc->sort_f)
			      {
				sort_func = ((car(arg1) == sc->car_symbol) ? vector_car_sort : vector_cdr_sort);
				lessp = lp;
			      }}}
		  set_optimize_op(expr, orig_data);
		}

	      if (!sort_func)
		{
		  s7_pointer init_val;
		  const s7_pointer old_let = sc->curlet;
		  const s7_pointer lessp_body = closure_body(lessp);
		  if (is_float_vector(data))
		    init_val = real_zero;
		  else init_val = ((is_int_vector(data)) || (is_byte_vector(data))) ? int_zero : sc->F;
		  set_curlet(sc, s7i_sort_inline_make_let_two(sc, closure_let(lessp), car(pars), init_val, cadr(pars), init_val));
		  sc->sort_body = expr;
		  sc->sort_v1 = let_slots(sc->curlet);
		  sc->sort_v2 = next_slot(let_slots(sc->curlet));
		  if (is_null(cdr(lessp_body)))
		    {
		      if (!no_bool_opt(lessp_body))
			{
			  s7_pfunc sf1 = s7_bool_optimize(sc, lessp_body);
			  if (sf1)
			    {
			      if (q_call(sc->opts[0]).fb == p_to_b)
				sort_func = opt_bool_sort_p;
			      else
				{
				  sc->sort_o = sc->opts[0];
				  sc->sort_fb = q_call(sc->sort_o).fb;
				  sort_func = (sc->pc == 1) ? opt_bool_sort_0 : opt_bool_sort;
				}}
			  else set_no_bool_opt(lessp_body);
			}}
		  else
		    {
		      sc->sort_body_len = s7_list_length(sc, lessp_body);
		      if (sc->sort_body_len < (num_vunions - sort_o1))
			{
			  s7_pointer p;
			  int32_t ctr;
			  opt_info *top;
			  sc->pc = 0;
			  top = alloc_opt_info(sc);
			  for (ctr = 0, p = lessp_body; is_pair(cdr(p)); ctr++, p = cdr(p))
			    {
			      q_sort(top, ctr).o1 = sc->opts[sc->pc];
			      if (!cell_optimize(sc, p))
				break;
			    }
			  if (is_null(cdr(p)))
			    {
			      int32_t start = sc->pc;
			      q_sort(top, ctr).o1 = sc->opts[start];
			      if (bool_optimize_nw(sc, p))
				sort_func = (sc->sort_body_len == 2) ? opt_begin_bool_sort_b2 : opt_begin_bool_sort_b;
			      else
				{
				  sc->pc = start;
				  if (cell_optimize(sc, p))
				    sort_func = opt_begin_bool_sort_p;
				}}}}
		  if (!sort_func)
		    set_curlet(sc, old_let);
		}
	      if ((!sort_func) &&
		  (is_safe_closure(lessp))) /* no embedded sort! or call/cc, etc */
		{
		  set_curlet(sc, s7i_sort_make_let_two(sc, closure_let(lessp), car(pars), sc->F, cadr(pars), sc->F));
		  sc->sort_body = car(closure_body(lessp));
		  sc->sort_begin = cdr(closure_body(lessp));
		  sort_func = (is_null(sc->sort_begin)) ? closure_sort : closure_sort_begin;
		  sc->sort_op = (is_syntactic_pair(sc->sort_body)) ? (opcode_t)optimize_op(sc->sort_body) : (opcode_t)OP_EVAL;
		  sc->sort_v1 = let_slots(sc->curlet);
		  sc->sort_v2 = next_slot(let_slots(sc->curlet));
		}}}}

  {
    s7_int len = 0;
    switch (type(data))
      {
      case T_PAIR:
	len = s7_list_length(sc, data);            /* 0 here == infinite */
	if (len <= 0)
	  error_nr(sc, sc->wrong_type_arg_symbol,
		   set_elist_2(sc, wrap_string(sc, "sort! first argument should be a proper list: ~S", 48), data));
	if (len < 2)
	  return(data);
	if (sort_func)
	  {
	    s7_int i = 0;
	    s7_pointer vec = g_vector(sc, data);
	    s7_pointer *elements = s7_vector_elements(vec);
	    s7i_sort_gc_protect2(sc, vec, data);
	    local_qsort_r((void *)elements, len, sizeof(s7_pointer), sort_func, (void *)sc);
	    for (s7_pointer p = data; i < len; i++, p = cdr(p))
	      {
		if (is_immutable_pair(p))
		  immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->sort_symbol, data));
		set_car(p, elements[i]);
	      }
	    unstack_gc_protect(sc); /* not pop_stack! */
	    return(data);
	  }
	push_stack(sc, OP_SORT_PAIR_END, cons(sc, data, lessp), sc->code); /* save and gc protect the original list and func */
	set_car(args, g_vector(sc, data));
	break;

      case T_BYTE_VECTOR: case T_STRING:
	{
	  uint8_t *chrs;
	  if (is_string(data))
	    {
	      len = string_length(data);
	      chrs = (uint8_t *)string_value(data);
	    }
	  else
	    {
	      len = byte_vector_length(data);
	      chrs = byte_vector_bytes(data);
	    }
	  if (len < 2) return(data);
	  if (is_c_function(lessp))
	    {
	      if (((is_string(data)) && (sc->sort_f == char_lt_b_7pp)) ||
		  ((is_byte_vector(data)) && (sc->sort_f == lt_b_7pp)))
		{
		  qsort((void *)chrs, len, sizeof(uint8_t), byte_less);
		  return(data);
		}
	      if (((is_string(data)) && (sc->sort_f == char_gt_b_7pp)) ||
		  ((is_byte_vector(data)) && (sc->sort_f == gt_b_7pp)))
		{
		  qsort((void *)chrs, len, sizeof(uint8_t), byte_greater);
		  return(data);
		}}
	  {
	    s7_pointer vec = make_simple_vector(sc, len);
	    s7_pointer *elements = s7_vector_elements(vec);
	    s7i_sort_gc_protect2(sc, vec, data);
	    if (is_byte_vector(data))
	      for (s7_int i = 0; i < len; i++) elements[i] = small_int(chrs[i]);
	    else for (s7_int i = 0; i < len; i++) elements[i] = chars[chrs[i]];
	    if (sort_func)
	      {
		local_qsort_r((void *)elements, len, sizeof(s7_pointer), sort_func, (void *)sc);
		if (is_byte_vector(data))
		  for (s7_int i = 0; i < len; i++)	chrs[i] = (char)integer(elements[i]);
		else for (s7_int i = 0; i < len; i++) chrs[i] = character(elements[i]);
		unstack_gc_protect(sc); /* not pop_stack! */
		return(data);
	      }
	    unstack_gc_protect(sc); /* not pop_stack! */
	    push_stack(sc, OP_SORT_STRING_END, cons_unchecked(sc, data, lessp), sc->code);
	    set_car(args, vec);
	  }}
	break;

      case T_INT_VECTOR: case T_FLOAT_VECTOR: case T_COMPLEX_VECTOR:
	{
	  len = vector_length(data);
	  if (len < 2)
	    return(data);
	  if ((is_c_function(lessp)) && (!is_complex_vector(data))) /* < and > make no sense in the complex case */
	    {
	      if (sc->sort_f == lt_b_7pp)
		{
		  if (is_float_vector(data))
		    qsort((void *)float_vector_floats(data), len, sizeof(s7_double), dbl_less);
		  else qsort((void *)int_vector_ints(data), len, sizeof(s7_int), int_less);
		  return(data);
		}
	      if (sc->sort_f == gt_b_7pp)
		{
		  if (is_float_vector(data))
		    qsort((void *)float_vector_floats(data), len, sizeof(s7_double), dbl_greater);
		  else qsort((void *)int_vector_ints(data), len, sizeof(s7_int), int_greater);
		  return(data);
		}}
	  /* currently we have to make the ordinary vector here because the sorter uses vector_element to access sort args (see SORT_DATA in eval).
	   *   This is probably better than passing down getter/setter (fewer allocations).
	   *   get/set macro in eval is SORT_DATA(k) then s7_vector_to_list if pair at start (sort_*_end)
	   */
	  {
	    s7_pointer vec = make_vector_1(sc, len, FILLED, T_VECTOR);
	    /* we need this vector prefilled because make_real|integer below can cause a GC at any time during that loop,
	     *   and the GC mark process expects the vector to have an s7_pointer at every element.
	     */
	    s7_pointer *elements = s7_vector_elements(vec);
	    s7i_sort_gc_protect2(sc, vec, data);
	    s7i_sort_add_vector(sc, vec);
	    s7i_check_free_heap_size(sc, len);
	    if (is_float_vector(data))
	      for (s7_int i = 0; i < len; i++) elements[i] = make_real_unchecked(sc, float_vector(data, i));
	    else
	      if (is_int_vector(data))
		for (s7_int i = 0; i < len; i++) elements[i] = make_integer_unchecked(sc, int_vector(data, i));
	      else for (s7_int i = 0; i < len; i++) elements[i] = c_complex_to_s7(sc, complex_vector(data, i));
	    if (sort_func)
	      {
		local_qsort_r((void *)elements, len, sizeof(s7_pointer), sort_func, (void *)sc);
		if (is_float_vector(data))
		  for (s7_int i = 0; i < len; i++)	float_vector(data, i) = real(elements[i]);
		else
		  if (is_int_vector(data))
		    for (s7_int i = 0; i < len; i++) int_vector(data, i) = integer(elements[i]);
		  else for (s7_int i = 0; i < len; i++) complex_vector(data, i) = s7i_to_c_complex(elements[i]);
		unstack_gc_protect(sc);
		return(data);
	      }
	    set_car(args, vec);
	    begin_temp(sc->y, cons(sc, data, lessp));
	    unstack_gc_protect(sc);
	    push_stack(sc, OP_SORT_VECTOR_END, sc->y, sc->code); /* save and gc protect the original homogeneous vector and func */
	    end_temp(sc->y);
	  }}
	break;

      case T_VECTOR:
	len = vector_length(data);
	if (len < 2)
	  return(data);
	if (sort_func)
	  {
	    s7_pointer *els = s7_vector_elements(data);
	    int32_t typ = type(els[0]);
	    if ((typ == T_INTEGER) || (typ == T_REAL) || (typ == T_STRING) || (typ == T_CHARACTER))
	      for (s7_int i = 1; i < len; i++)
		if (type(els[i]) != typ)
		  {
		    typ = T_FREE;
		    break;
		  }
	    if ((sc->sort_f == lt_b_7pp) || (sc->sort_f == gt_b_7pp))
	      {
		if (typ == T_INTEGER)
		  {
		    qsort((void *)els, len, sizeof(s7_pointer), ((sc->sort_f == lt_b_7pp) ? int_less_2 : int_greater_2));
		    return(data);
		  }
		if (typ == T_REAL)
		  {
		    qsort((void *)els, len, sizeof(s7_pointer), ((sc->sort_f == lt_b_7pp) ? dbl_less_2 : dbl_greater_2));
		    return(data);
		  }}
	    if ((typ == T_STRING) &&
		((sc->sort_f == string_lt_b_7pp) || (sc->sort_f == string_gt_b_7pp)))
	      {
		qsort((void *)els, len, sizeof(s7_pointer), ((sc->sort_f == string_lt_b_7pp) ? str_less_2 : str_greater_2));
		return(data);
	      }
	    if ((typ == T_CHARACTER) &&
		((sc->sort_f == char_lt_b_7pp) || (sc->sort_f == char_gt_b_7pp)))
	      {
		qsort((void *)els, len, sizeof(s7_pointer), ((sc->sort_f == char_lt_b_7pp) ? chr_less_2 : chr_greater_2));
		return(data);
	      }
	    local_qsort_r((void *)s7_vector_elements(data), len, sizeof(s7_pointer), sort_func, (void *)sc);
	    return(data);
	  }
	break;

      default:
	return(method_or_bust(sc, data, sc->sort_symbol, args, wrap_string(sc, "a sortable sequence", 19), 1));
      }
    {
      s7_int n = len - 1;
      s7_int k = (n / 2) + 1;
      s7_pointer lx = make_simple_vector(sc, (sc->safety <= no_safety) ? 4 : 6);
      s7i_sort_vector_fill(lx, sc->nil); /* make_mutable_integer below can trigger GC, so all elements of lx must be legit */
      begin_temp(sc->y, lx);
      vector_element(lx, 0) = make_mutable_integer(sc, n);
      vector_element(lx, 1) = make_mutable_integer(sc, k);
      vector_element(lx, 2) = make_mutable_integer(sc, 0);
      vector_element(lx, 3) = make_mutable_integer(sc, 0);
      if (sc->safety > no_safety)
	{
	  vector_element(lx, 4) = make_mutable_integer(sc, 0);
	  vector_element(lx, 5) = make_integer_unchecked(sc, n * n);
	}
      push_stack(sc, OP_SORT, args, lx);
      end_temp(sc->y);
    }}
  return(sc->F);
  /* if the comparison function waffles, sort! can hang: (sort! '(1 2 3) (lambda (a b) (= a b)))
   * set 'safety to 1 to add a check for this loop, but the "safe" procedures are direct, so unchecked.
   */
}

/* these are for the eval sort -- sort a vector, then if necessary put that data into the original sequence */
s7_pointer vector_into_list(s7_scheme *sc, s7_pointer vect, s7_pointer lst)
{
  const s7_pointer *elements = vector_elements(vect);
  const s7_int len = vector_length(vect);
  s7_int i = 0;
  for (s7_pointer p = lst; i < len; i++, p = cdr(p))
    {
      if (is_immutable_pair(p))
	immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->sort_symbol, lst));
      set_car(p, elements[i]);
    }
  return(lst);
}

s7_pointer vector_into_fi_vector(s7_pointer source, s7_pointer dest)
{
  const s7_pointer *elements = vector_elements(source);
  const s7_int len = vector_length(source);
  if (is_float_vector(dest))
    {
      s7_double *flts = float_vector_floats(dest);
      for (s7_int i = 0; i < len; i++)	flts[i] = real(elements[i]);
    }
  else
    {
      s7_int *ints = int_vector_ints(dest);
      for (s7_int i = 0; i < len; i++)	ints[i] = integer(elements[i]);
    }
  return(dest);
}

s7_pointer vector_into_string(s7_pointer vect, s7_pointer dest)
{
  const s7_pointer *elements = vector_elements(vect);
  const s7_int len = vector_length(vect);
  if (is_byte_vector(dest))
    {
      uint8_t *str = (uint8_t *)byte_vector_bytes(dest);
      for (s7_int i = 0; i < len; i++)	str[i] = (uint8_t)integer(elements[i]);
    }
  else
    {
      uint8_t *str = (uint8_t *)string_value(dest);
      for (s7_int i = 0; i < len; i++)	str[i] = character(elements[i]);
    }
  return(dest);
}

#define sort_n(Sc) integer(vector_element(Sc->code, 0))
#define sort_k(Sc) integer(vector_element(Sc->code, 1))
#define sort_j(Sc) integer(vector_element(Sc->code, 2))
#define sort_k1(Sc) integer(vector_element(Sc->code, 3))
#define sort_calls(Sc) integer(vector_element(Sc->code, 4))
#define sort_stop(Sc) integer(vector_element(Sc->code, 5))
#define sort_data(Sc, K) vector_element(car(Sc->args), K)
#define sort_lessp(Sc) cadr(Sc->args)

s7_pointer op_heapsort(s7_scheme *sc)
{
  s7_int n = sort_n(sc), j, k = sort_k1(sc);
  if ((n == k) || (k > ((s7_int)(n / 2)))) /* k == n == 0 is the first case */
    return(sc->code);
  if (sc->safety > no_safety)
    {
      sort_calls(sc)++;
      if (sort_calls(sc) > sort_stop(sc))
	error_nr(sc, sc->out_of_range_symbol, set_elist_2(sc, wrap_string(sc, "sort! is caught in an infinite loop, comparison: ~S", 51), sort_lessp(sc)));
    }
  j = 2 * k;
  sort_j(sc) = j;
  if (j < n)
    {
      const s7_pointer lx = sort_lessp(sc); /* cadr of sc->args */
      push_stack_direct(sc, OP_SORT1);
      if (needs_copied_args(lx))
	sc->args = list_2(sc, sort_data(sc, j), sort_data(sc, j + 1));
      else sc->args = with_list_t2(sc, sort_data(sc, j), sort_data(sc, j + 1));
      sc->code = lx;
      sc->value = sc->T; /* for eval */
    }
  else sc->value = sc->F;
  return(NULL);
}

void op_sort1(s7_scheme *sc)
{
  s7_int j = sort_j(sc), k = sort_k1(sc);
  s7_pointer lx = sort_lessp(sc);
  if (is_true(sc, sc->value))
    {
      j = j + 1;
      sort_j(sc) = j;
    }
  push_stack_direct(sc, OP_SORT2);
  if (needs_copied_args(lx))
    sc->args = list_2(sc, sort_data(sc, k), sort_data(sc, j));
  else sc->args = with_list_t2(sc, sort_data(sc, k), sort_data(sc, j));
  sc->code = lx;
}

bool op_sort2(s7_scheme *sc)
{
  s7_int j = sort_j(sc), k = sort_k1(sc);
  if (j == k) return(true);
  if (is_true(sc, sc->value))
    {
      s7_pointer lx = sort_data(sc, j);
      sort_data(sc, j) = sort_data(sc, k);
      sort_data(sc, k) = lx;
    }
  else return(true);
  sort_k1(sc) = sort_j(sc);
  return(false);
}

bool op_sort(s7_scheme *sc)
{
  /* coming in sc->args is sort args (data less?), sc->code = #(n k 0 ...)
   * here we call the inner loop until k <= 0 [the local k! -- this is tricky because scheme passes args by value]
   */
  s7_int k = sort_k(sc);
  if (k > 0)
    {
      sort_k(sc) = k - 1;
      sort_k1(sc) = k - 1;
      push_stack_direct(sc, OP_SORT);
      return(false);
    }
  return(true);
}

bool op_sort3(s7_scheme *sc)
{
  s7_int n = sort_n(sc);
  s7_pointer lx;
  if (n <= 0)
    {
      sc->value = car(sc->args);
      return(true);
    }
  lx = sort_data(sc, 0);
  sort_data(sc, 0) = sort_data(sc, n);
  sort_data(sc, n) = lx;
  sort_n(sc) = n - 1;
  sort_k1(sc) = 0;
  push_stack_direct(sc, OP_SORT3);
  return(false);
}


