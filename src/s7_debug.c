/* s7_debug.c - s7 profiler callbacks

 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "s7_internal.h"
#include "s7_stacktrace.h"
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
#include "s7_debug.h"
s7_pointer wrap_integer(s7_scheme *sc, s7_int x);
s7_pointer make_list(s7_scheme *sc, s7_int len, s7_pointer init);
s7_pointer make_simple_int_vector(s7_scheme *sc, s7_int len);

#define H_profile_in "(profile-in e) is the profiler hook into closures"
#define Q_profile_in s7_make_signature(sc, 3, sc->T, sc->is_integer_symbol, sc->is_let_symbol)

#define PD_INITIAL_SIZE 16
enum {pd_calls = 0, pd_recur, pd_start, pd_itotal, pd_etotal, pd_block_size};
static s7_pointer find_funclet(s7_scheme *sc, s7_pointer let)
{
  if ((let == sc->rootlet) || (!is_let(let))) return(sc->F);
  if (!((is_funclet(let)) || (is_maclet(let)))) let = let_outlet(let);
  if ((let == sc->rootlet) || (!is_let(let))) return(sc->F);
  return(((is_funclet(let)) || (is_maclet(let))) ? let : sc->F);
}


static void local_profile_swap_stack(s7_scheme *sc, opcode_t new_op, s7_pointer new_code, s7_pointer new_args)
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



s7_pointer g_profile_out(s7_scheme *sc, s7_pointer args)
{
  const s7_int pos = integer(car(args)) * pd_block_size;
  profile_data_t *pd = sc->profile_data;
  s7_int *v = (s7_int *)(pd->timing_data + pos);
  v[pd_recur]--;
  if (v[pd_recur] == 0)
    {
      const s7_int cur_time = (my_clock() - v[pd_start]);
      v[pd_itotal] += cur_time;
      v[pd_etotal] += (cur_time - pd->excl[pd->excl_top]);
      pd->excl_top--;
      pd->excl[pd->excl_top] += cur_time;
    }
  return(sc->F);
}

s7_pointer g_profile_in(s7_scheme *sc, s7_pointer args) /* only external func -- added to each profiled func by add_profile above */
{
  #define H_profile_in "(profile-in e) is the profiler's hook into closures"
  #define Q_profile_in s7_make_signature(sc, 3, sc->T, sc->is_integer_symbol, sc->is_let_symbol)

  s7_pointer let;
  const s7_int pos = integer(car(args));
  if (sc->profile == 0) return(sc-> F);

  let = find_funclet(sc, cadr(args));
  if ((is_let(let)) &&
      (is_symbol(funclet_function(let))))
    {
      const s7_pointer func_name = funclet_function(let);
      s7_int *timing_data;
      profile_data_t *pd = sc->profile_data;
      if (pos >= pd->size)
	{
	  const s7_int new_size = 2 * pos;
	  pd->funcs = (s7_pointer *)Realloc(pd->funcs, new_size * sizeof(s7_pointer));
	  memclr((void *)(pd->funcs + pd->size), (new_size - pd->size) * sizeof(s7_pointer));
	  pd->timing_data = (s7_int *)Realloc(pd->timing_data, new_size * pd_block_size * sizeof(s7_int));
          memclr((void *)(pd->timing_data + (pd->size * pd_block_size)), (new_size - pd->size) * pd_block_size * sizeof(s7_int));
	  pd->let_names = (s7_pointer *)Realloc(pd->let_names, new_size * sizeof(s7_pointer));
	  memclr((void *)(pd->let_names + pd->size), (new_size - pd->size) * sizeof(s7_pointer));
	  pd->files = (s7_pointer *)Realloc(pd->files, new_size * sizeof(s7_pointer));
	  memclr((void *)(pd->files + pd->size), (new_size - pd->size) * sizeof(s7_pointer));
	  pd->lines = (s7_int *)Realloc(pd->lines, new_size * sizeof(s7_int));
	  memclr((void *)(pd->lines + pd->size), (new_size - pd->size) * sizeof(s7_int));
	  pd->size = new_size;
	}
      if (pd->funcs[pos] == NULL)
	{
	  pd->funcs[pos] = func_name;
	  if (is_gensym(func_name)) sc->profiling_gensyms = true;
	  if (pos >= pd->top) pd->top = (pos + 1);

	  /* perhaps add_profile needs to reuse ints if file/line exists? */
	  if (is_symbol(sc->profile_prefix))
	    {
	      s7_pointer let_name = s7_symbol_local_value(sc, sc->profile_prefix, let);
	      if (is_symbol(let_name)) pd->let_names[pos] = let_name;
	    }
	  if (has_let_file(let))
	    {
	      pd->files[pos] = sc->file_names[let_file(let)];
	      pd->lines[pos] = let_line(let);
	    }}
      timing_data = (s7_int *)(sc->profile_data->timing_data + (pos * pd_block_size));
      timing_data[pd_calls]++;
      if (timing_data[pd_recur] == 0)
	{
	  timing_data[pd_start] = my_clock();
	  pd->excl_top++;
	  if (pd->excl_top == pd->excl_size)
	    {
	      pd->excl_size *= 2;
	      pd->excl = (s7_int *)Realloc(pd->excl, pd->excl_size * sizeof(s7_int));
	    }
	  pd->excl[pd->excl_top] = 0;
	}
      timing_data[pd_recur]++;

      /* this doesn't work in "continuation passing" code (e.g. cpstak.scm in the so-called standard benchmarks).
       *   swap_stack pushes dynamic_unwind, but we don't pop back to it, so the stack grows to the recursion depth.
       */
      if (sc->stack_end >= sc->stack_resize_trigger)
	{
	  #define PROFILE_MAX_STACK_SIZE 10000000  /* around 5G counting lets/arglists/slots, maybe an *s7* field for this? */
	  if (sc->stack_size > PROFILE_MAX_STACK_SIZE)
	    error_nr(sc, make_symbol(sc, "stack-too-big", 13),
		     set_elist_2(sc, wrap_string(sc, "profiling stack size has grown past ~D", 38), wrap_integer(sc, PROFILE_MAX_STACK_SIZE)));
	  /* rather than raise an error, we could unwind the stack here, popping off all unwind entries, but this is
	   *   a very rare problem, and the results will be confusing anyway.
	   */
	  resize_stack(sc);
	}
      local_profile_swap_stack(sc, OP_DYNAMIC_UNWIND_PROFILE, sc->profile_out, car(args));
    }
  return(sc->F);
}

s7_pointer profile_info_out(s7_scheme *sc)
{
  s7_pointer new_list, vs, vi, vn, vf, vl, matches;
  profile_data_t *pd = sc->profile_data;
  if ((!pd) || (pd->top == 0)) return(sc->F);
  new_list = make_list(sc, 7, sc->F);
  set_car(sc->elist_7, new_list); /* protect new_list */
  set_car(new_list, vs = make_simple_vector(sc, pd->top));
  set_car(cdr(new_list), vi = make_simple_int_vector(sc, pd->top * pd_block_size));
  set_car(cddr(new_list), make_integer(sc, ticks_per_second()));
  {
    s7_pointer mid_list = cdddr(new_list);
    set_car(mid_list, vn = make_simple_vector(sc, pd->top));
    set_car(cdr(mid_list), vf = make_simple_vector(sc, pd->top));
    set_car(cddr(mid_list), vl = make_simple_int_vector(sc, pd->top));
    matches = cdddr(mid_list);
  }
  set_car(matches, sc->nil);
  for (s7_int i = 0; i < pd->top; i++)
    {
      if (pd->funcs[i])
	{
	  vector_element(vs, i) = pd->funcs[i];
	  if ((is_matched_symbol(pd->funcs[i])) && /* find ambiguous names */
	      (!direct_memq(pd->funcs[i], car(matches))))
	    set_car(matches, cons(sc, pd->funcs[i], car(matches)));
	  set_match_symbol(pd->funcs[i]);
	}
      else vector_element(vs, i) = sc->F;
      vector_element(vn, i) = (!pd->let_names[i]) ? sc->F : pd->let_names[i];
      vector_element(vf, i) = (!pd->files[i]) ? sc->F : pd->files[i];
    }
  for (s7_int i = 0; i < pd->top; i++) if (pd->funcs[i]) clear_match_symbol(pd->funcs[i]);
  memcpy((void *)int_vector_ints(vl), (void *)pd->lines, pd->top * sizeof(s7_int));
  memcpy((void *)int_vector_ints(vi), (void *)pd->timing_data, pd->top * pd_block_size * sizeof(s7_int));
  set_car(sc->elist_7, sc->unused);
  return(new_list);
}

s7_pointer clear_profile_info(s7_scheme *sc)
{
  if (sc->profile_data)
    {
      profile_data_t *pd = sc->profile_data;
      memclr(pd->timing_data, pd->top * pd_block_size * sizeof(s7_int));
      memclr(pd->funcs, pd->top * sizeof(s7_pointer));
      memclr(pd->let_names, pd->top * sizeof(s7_pointer));
      memclr(pd->files, pd->top * sizeof(s7_pointer));
      memclr(pd->lines, pd->top * sizeof(s7_int));
      pd->top = 0;
      for (int32_t i = 0; i < pd->excl_top; i++)
	pd->excl[i] = 0;
      pd->excl_top = 0;
      sc->profiling_gensyms = false;
    }
  return(sc->F);
}

s7_pointer make_profile_info(s7_scheme *sc)
{
  if (!sc->profile_data)
    {
      profile_data_t *pd = (profile_data_t *)Malloc(sizeof(profile_data_t));
      pd->size = PD_INITIAL_SIZE;
      pd->excl_size = PD_INITIAL_SIZE;
      pd->top = 0;
      pd->excl_top = 0;
      pd->funcs = (s7_pointer *)Calloc(pd->size, sizeof(s7_pointer));
      pd->let_names = (s7_pointer *)Calloc(pd->size, sizeof(s7_pointer));
      pd->files = (s7_pointer *)Calloc(pd->size, sizeof(s7_pointer));
      pd->lines = (s7_int *)Calloc(pd->size, sizeof(s7_int));
      pd->excl = (s7_int *)Calloc(pd->excl_size, sizeof(s7_int));
      pd->timing_data = (s7_int *)Calloc(pd->size * pd_block_size, sizeof(s7_int));
      sc->profile_data = pd;
    }
  return(sc->F);
}
