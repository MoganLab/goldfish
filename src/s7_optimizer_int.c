/* s7_optimizer_int.c - Integer optimizer for s7 Scheme interpreter
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#include "s7_internal.h"
#include "s7_scheme_base.h"
#include "s7_scheme_inexact.h"
#include "s7_scheme_cxr.h"
#include "s7_scheme_let.h"
#include "s7_scheme_char.h"
#include "s7_scheme_complex.h"
#include "s7_scheme_format.h"
#include "s7_scheme_read.h"
#include "s7_scheme_write.h"
#include "s7_scheme_symbol.h"
#include "s7_liii_list.h"
#include "s7_liii_vector.h"
#include "s7_liii_string.h"
#include "s7_liii_hash_table.h"
#include "s7_liii_bitwise.h"
#include "library_liii_random.h"
#include "s7_optimizer.h"
#include "s7_optimizer_internal.h"

s7_pointer opt_integer_symbol(s7_scheme *sc, s7_pointer sym)
{
  if (is_symbol(sym))
    {
      s7_pointer slot = s7_slot(sc, sym);
      if ((is_slot(slot)) &&              /* here and below, p can be #<undefined> (if in rootlet) */
	  (is_t_integer(slot_value(slot))))
	return(slot);
    }
  return(NULL);
}

s7_pointer opt_int_any_nv(s7_scheme *sc)   {opt_info *o = sc->opts[0]; q_call(o).fi(o); return(NULL);}

s7_pointer i_to_p(opt_info *o)    {return(make_integer(o->sc, q_temp(o).fi(o)));}

s7_pointer i_to_p_nr(opt_info *o) {q_temp(o).fi(o); return(NULL);}

s7_int opt_i_c(opt_info *o) {return(q_arg1(o).i);}

s7_int opt_i_s(opt_info *o) {return(integer(slot_value(q_arg1(o).p)));}

bool opt_int_not_pair(s7_scheme *sc, s7_pointer expr)
{
  opt_info *opc;
  if (is_t_integer(expr))
    {
      opc = alloc_opt_info(sc);
      q_arg1(opc).i = integer(expr);
      q_call(opc).fi = opt_i_c;
      return_true(sc, expr);
    }
  {
    s7_pointer slot = opt_integer_symbol(sc, expr);
    if (!slot) return_false(sc, expr);
    opc = alloc_opt_info(sc);
    q_arg1(opc).p = slot;
    q_call(opc).fi = opt_i_s;
  }
  return_true(sc, expr);
}

s7_int opt_i_i_c(opt_info *o)  {return(q_func(o).i_i_f(q_arg1(o).i));}

s7_int opt_i_i_s(opt_info *o)  {return(q_func(o).i_i_f(integer(slot_value(q_arg1(o).p))));}

s7_int opt_i_7i_c(opt_info *o) {return(q_func(o).i_7i_f(o->sc, q_arg1(o).i));}

s7_int opt_i_7i_s(opt_info *o) {return(q_func(o).i_7i_f(o->sc, integer(slot_value(q_arg1(o).p))));}

s7_int opt_i_7i_s_rand(opt_info *o) {return(random_i_7i(o->sc, integer(slot_value(q_arg1(o).p))));}

s7_int opt_i_d_c(opt_info *o)  {return(q_func(o).i_7d_f(o->sc, q_arg1(o).x));}

s7_int opt_i_d_s(opt_info *o)  {return(q_func(o).i_7d_f(o->sc, real(slot_value(q_arg1(o).p))));}

s7_int opt_i_i_f(opt_info *o)  {return(q_func(o).i_i_f(q_i_func1_call(o)));}

s7_int opt_i_7i_f(opt_info *o) {return(q_func(o).i_7i_f(o->sc, q_i_func1_call(o)));}

s7_int opt_i_7d_f(opt_info *o) {return(q_func(o).i_7d_f(o->sc, q_d_func1_call(o)));}

s7_int opt_i_7p_f(opt_info *o) {return(q_func(o).i_7p_f(o->sc, q_p_func1_call(o)));}

s7_int opt_i_7p_f_cint(opt_info *o) {return(char_to_integer_i_7p(o->sc, q_p_func1_call(o)));} /* from opt_set_p_i_f */

s7_int opt_i_i_s_abs(opt_info *o) {return(abs_i_i(integer(slot_value(q_arg1(o).p))));}

s7_int opt_i_i_f_abs(opt_info *o) {return(abs_i_i(q_i_func1_call(o)));}

bool i_idp_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  const s7_i_i_t func = s7_i_i_function(s_func);
  s7_i_7i_t func7 = NULL;
  s7_pointer arg1_slot;
  const s7_pointer arg1 = cadr(expr);
  const int32_t start = sc->pc;
  q_func1_arg(opc).o1 = sc->opts[start];
  if (!func)
    func7 = s7_i_7i_function(s_func);
  if ((func) || (func7))
    {
      if (func)
	q_func(opc).i_i_f = func;
      else q_func(opc).i_7i_f = func7;
      if (is_t_integer(arg1))
	{
	  if (q_func(opc).i_i_f == subtract_i_i)
	    {
	      q_arg1(opc).i = -integer(arg1);
	      q_call(opc).fi = opt_i_c;
	    }
	  else
	    {
	      q_arg1(opc).i = integer(arg1);
	      q_call(opc).fi = (func) ? opt_i_i_c : opt_i_7i_c;
	    }
	  return_true(sc, expr);
	}
      arg1_slot = opt_integer_symbol(sc, arg1);
      if (arg1_slot)
	{
	  q_arg1(opc).p = arg1_slot;
	  q_call(opc).fi = (func) ? ((func == abs_i_i) ? opt_i_i_s_abs : opt_i_i_s) : ((func7 == random_i_7i) ? opt_i_7i_s_rand : opt_i_7i_s);
	  return_true(sc, expr);
	}
      if (int_optimize(sc, cdr(expr)))
	{
	  q_func1(opc).fi = q_call(sc->opts[start]).fi;
	  q_call(opc).fi = (func) ? ((func == abs_i_i) ? opt_i_i_f_abs : opt_i_i_f) : opt_i_7i_f;
	  return_true(sc, expr);
	}
      sc->pc = start;
    }
  if (!is_t_ratio(arg1))
    {
      const s7_i_7d_t idf = s7_i_7d_function(s_func);
      if (idf)
	{
	  q_func(opc).i_7d_f = idf;
	  if (is_small_real(arg1))
	    {
	      q_arg1(opc).x = s7_number_to_real(sc, arg1);
	      q_call(opc).fi = opt_i_d_c;
	      return_true(sc, expr);
	    }
	  arg1_slot = opt_float_symbol(sc, arg1);
	  if (arg1_slot)
	    {
	      q_arg1(opc).p = arg1_slot;
	      q_call(opc).fi = opt_i_d_s;
	      return_true(sc, expr);
	    }
	  if (float_optimize(sc, cdr(expr)))
	    {
	      q_call(opc).fi = opt_i_7d_f;
	      q_func1(opc).fd = q_call(sc->opts[start]).fd;
	      return_true(sc, expr);
	    }
	  sc->pc = start;
	}}
  {
    s7_i_7p_t ipf = s7_i_7p_function(s_func);
    if (ipf)
      {
	q_func(opc).i_7p_f = ipf;
	if (cell_optimize(sc, cdr(expr)))
	  {
	    q_call(opc).fi = (ipf == char_to_integer_i_7p) ? opt_i_7p_f_cint : opt_i_7p_f;
	    q_func1(opc).fp = q_call(sc->opts[start]).fp;
	    return_true(sc, expr);
	  }
	sc->pc = start;
      }}
  return_false(sc, expr);
}

s7_int opt_i_7pi_ss(opt_info *o)      {return(q_func(o).i_7pi_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p))));}

s7_int opt_i_pi_ss_ivref(opt_info *o) {return(int_vector(slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p))));}

s7_int opt_i_pi_ss_bvref(opt_info *o) {return(byte_vector(slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p))));}

s7_int opt_i_7pi_sf(opt_info *o)      {return(q_func(o).i_7pi_f(o->sc, slot_value(q_arg1(o).p), q_i_func2_call(o)));}

bool i_7pi_ok(s7_scheme *sc, opt_info *opc, s7_pointer s_func, const s7_pointer expr)
{
  s7_pointer sig;
  s7_i_7pi_t pfunc = s7_i_7pi_function(s_func);
  if (!pfunc)
    {
      if ((is_eq_initial_c_function_data(sc->vector_ref_symbol, s_func)) &&
	  (is_normal_symbol(cadr(expr)))) /* (vector-ref <int-vector> <int>)? */
	{
	  const s7_pointer v_slot = s7_slot(sc, cadr(expr));
	  if (is_slot(v_slot))
	    {
	      const s7_pointer vec = slot_value(v_slot);
	      if (is_int_vector(vec))
		{
		  pfunc = int_vector_ref_i_7pi;
		  s_func = initial_value(sc->int_vector_ref_symbol);
		  /* a normal vector can have vector-typer integer? if it's set after vector creation, but that can't be optimized much */
		}
	      else
		if (is_byte_vector(vec))
		  {
		    pfunc = byte_vector_ref_i_7pi;
		    s_func = initial_value(sc->byte_vector_ref_symbol);
		  }}}
      if (!pfunc) return_false(sc, expr);
    }
  sig = c_function_signature(s_func);
  if (is_pair(sig))
    {
      s7_pointer slot;
      const s7_pointer arg1 = cadr(expr), arg2 = caddr(expr);
      const int32_t start = sc->pc;
      if ((is_symbol(cadr(sig))) &&
	  (is_symbol(arg1)) &&
	  (slot = opt_types_match(sc, cadr(sig), arg1)))
	{
	  s7_pointer arg2_slot;
	  q_arg1(opc).p = slot;
	  if ((s_func == global_value(sc->int_vector_ref_symbol)) && /* ivref etc */
	      ((!is_int_vector(slot_value(slot))) ||
	       (vector_rank(slot_value(slot)) > 1)))
	    return_false(sc, expr);
	  if ((s_func == global_value(sc->byte_vector_ref_symbol)) && /* bvref etc */
	      ((!is_byte_vector(slot_value(slot))) ||
	       (vector_rank(slot_value(slot)) > 1)))
	    return_false(sc, expr);

	  q_func(opc).i_7pi_f = pfunc;
	  arg2_slot = opt_integer_symbol(sc, arg2);
	  if (arg2_slot)
	    {
	      q_arg2(opc).p = arg2_slot;
	      q_call(opc).fi = opt_i_7pi_ss;
	      if ((s_func == global_value(sc->int_vector_ref_symbol)) &&
		  (loop_end_fits(q_arg2(opc).p, vector_length(slot_value(q_arg1(opc).p)))))
		{
		  q_call(opc).fi = opt_i_pi_ss_ivref;
		  q_func(opc).i_7pi_f = int_vector_ref_i_pi_direct;
		}
	      else
		if ((s_func == global_value(sc->byte_vector_ref_symbol)) &&
		    (loop_end_fits(q_arg2(opc).p, vector_length(slot_value(q_arg1(opc).p)))))
		  {
		    q_call(opc).fi = opt_i_pi_ss_bvref;
		    q_func(opc).i_7pi_f = byte_vector_ref_i_7pi_direct;
		  }
	      return_true(sc, expr);
	    }
	  q_func2_arg(opc).o1 = sc->opts[sc->pc];
	  if (int_optimize(sc, cddr(expr)))
	    {
	      q_call(opc).fi = opt_i_7pi_sf;
	      q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi; /* q_call(o1)? */
	      return_true(sc, expr);
	    }
	  sc->pc = start;
	}}
  return_false(sc, expr);
}

s7_int opt_i_ii_cc(opt_info *o)     {return(q_func(o).i_ii_f(q_arg1(o).i, q_arg2(o).i));}

s7_int opt_i_ii_cs(opt_info *o)     {return(q_func(o).i_ii_f(q_arg1(o).i, integer(slot_value(q_arg2(o).p))));}

s7_int opt_i_ii_cs_mul(opt_info *o) {return(q_arg1(o).i * integer(slot_value(q_arg2(o).p)));}

s7_int opt_i_ii_sc(opt_info *o)     {return(q_func(o).i_ii_f(integer(slot_value(q_arg1(o).p)), q_arg2(o).i));}

s7_int opt_i_ii_sc_add(opt_info *o) {return(integer(slot_value(q_arg1(o).p)) + q_arg2(o).i);} /* +1 is not faster */

s7_int opt_i_ii_sc_sub(opt_info *o) {return(integer(slot_value(q_arg1(o).p)) - q_arg2(o).i);} /* -1 is not faster */

s7_int opt_i_ii_ss(opt_info *o)     {return(q_func(o).i_ii_f(integer(slot_value(q_arg1(o).p)), integer(slot_value(q_arg2(o).p))));}

s7_int opt_i_ii_ss_add(opt_info *o) {return(integer(slot_value(q_arg1(o).p)) + integer(slot_value(q_arg2(o).p)));}

s7_int opt_i_ii_cf(opt_info *o)     {return(q_func(o).i_ii_f(q_arg1(o).i, q_i_func2_call(o)));}

s7_int opt_i_ii_cf_mul(opt_info *o) {return(q_arg1(o).i * q_i_func2_call(o));}

s7_int opt_i_ii_sf(opt_info *o)     {return(q_func(o).i_ii_f(integer(slot_value(q_arg1(o).p)), q_i_func2_call(o)));}

s7_int opt_i_ii_sf_add(opt_info *o) {return(integer(slot_value(q_arg1(o).p)) + q_i_func2_call(o));}

s7_int opt_i_ii_fc(opt_info *o)     {return(q_func(o).i_ii_f(q_i_func1_call(o), q_arg2(o).i));}

s7_int opt_i_ii_fc_add(opt_info *o) {return(q_i_func1_call(o) + q_arg2(o).i);}

s7_int opt_i_ii_fc_mul(opt_info *o) {return(q_i_func1_call(o) * q_arg2(o).i);}

s7_int opt_i_ii_ff(opt_info *o) {return(q_func(o).i_ii_f(q_i_func1_call(o), q_i_func2_call(o)));}

s7_int opt_i_7ii_ff_quo(opt_info *o) {return(quotient_i_7ii(o->sc, q_i_func1_call(o), q_i_func2_call(o)));}

s7_int opt_i_7ii_fc(opt_info *o) {return(q_func(o).i_7ii_f(o->sc, q_i_func1_call(o), q_arg2(o).i));}

s7_int opt_i_ii_fco(opt_info *o)
{
  return(q_func(o).i_ii_f(q_func1(o).i_7pi_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p))), q_arg3(o).i));
}

s7_int opt_i_ii_fco_ivref_add(opt_info *o)
{
  return(int_vector_ref_i_pi_direct(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p))) + q_arg3(o).i);
}  /* tref */

s7_int opt_i_7ii_fco(opt_info *o)
{
  return(q_func(o).i_7ii_f(o->sc, q_func1(o).i_7pi_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p))), q_arg3(o).i));
}

bool i_ii_fc_combinable(s7_scheme *sc, opt_info *opc, s7_i_ii_t func)
{
  if ((sc->pc > 1) &&
      (opc == sc->opts[sc->pc - 2]))
    {
      opt_info *o1 = sc->opts[sc->pc - 1];
      if ((q_call(o1).fi == opt_i_7pi_ss) || (q_call(o1).fi == opt_i_pi_ss_ivref))
	{
	  q_arg3(opc).i = q_arg2(opc).i;
	  q_func1(opc).i_7pi_f = q_func(o1).i_7pi_f;
	  q_arg1(opc).p = q_arg1(o1).p;
	  q_arg2(opc).p = q_arg2(o1).p;
	  if (func)
	    q_call(opc).fi = ((q_func(opc).i_ii_f == add_i_ii) &&
				(q_func1(opc).i_7pi_f == int_vector_ref_i_pi_direct)) ? opt_i_ii_fco_ivref_add : opt_i_ii_fco;
	  else q_call(opc).fi = opt_i_7ii_fco;
	  backup_pc(sc);
	  return_true(sc, NULL);
	}}
  return_false(sc, NULL);
}

s7_int opt_i_7ii_cc(opt_info *o) {return(q_func(o).i_7ii_f(o->sc, q_arg1(o).i, q_arg2(o).i));}

s7_int opt_i_7ii_cs(opt_info *o) {return(q_func(o).i_7ii_f(o->sc, q_arg1(o).i, integer(slot_value(q_arg2(o).p))));}

s7_int opt_i_7ii_sc(opt_info *o) {return(q_func(o).i_7ii_f(o->sc, integer(slot_value(q_arg1(o).p)), q_arg2(o).i));}

s7_int opt_i_7ii_ss(opt_info *o) {return(q_func(o).i_7ii_f(o->sc, integer(slot_value(q_arg1(o).p)), integer(slot_value(q_arg2(o).p))));}

s7_int opt_i_7ii_cf(opt_info *o) {return(q_func(o).i_7ii_f(o->sc, q_arg1(o).i, q_i_func2_call(o)));}

s7_int opt_i_7ii_sf(opt_info *o) {return(q_func(o).i_7ii_f(o->sc, integer(slot_value(q_arg1(o).p)), q_i_func2_call(o)));}

s7_int opt_i_7ii_ff(opt_info *o)
{
  s7_int i1 = q_i_func1_call(o);
  s7_int i2 = q_i_func2_call(o);
  return(q_func(o).i_7ii_f(o->sc, i1, i2));
}

bool i_ii_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  const s7_i_ii_t ifunc = s7_i_ii_function(s_func);
  s7_i_7ii_t ifunc7 = NULL;
  s7_pointer sig;

  if (!ifunc)
    {
      ifunc7 = s7_i_7ii_function(s_func);
      if (!ifunc7)
	return_false(sc, expr);
    }
  sig = c_function_signature(s_func);
  if (is_pair(sig))
    {
      const s7_pointer arg1 = cadr(expr), arg2 = caddr(expr);
      const int32_t start = sc->pc;
      s7_pointer arg1_slot, arg2_slot;
      if (ifunc)
	q_func(opc).i_ii_f = ifunc;
      else q_func(opc).i_7ii_f = ifunc7;

      if (is_t_integer(arg1))
	{
	  q_arg1(opc).i = integer(arg1);
	  if (is_t_integer(arg2))
	    {
	      if (q_func(opc).i_ii_f == add_i_ii)
		{
		  q_arg1(opc).i = integer(arg1) + integer(arg2); /* no overflow check for sc_add case above */
		  q_call(opc).fi = opt_i_c;
		}
	      else
		{
		  q_arg2(opc).i = integer(arg2);
		  q_call(opc).fi = (ifunc) ? opt_i_ii_cc : opt_i_7ii_cc;
		}
	      return_true(sc, expr);
	    }
	  arg2_slot = opt_integer_symbol(sc, arg2);
	  if (arg2_slot)
	    {
	      q_arg2(opc).p = arg2_slot;
	      if (ifunc)
		q_call(opc).fi = (q_func(opc).i_ii_f == multiply_i_ii) ? opt_i_ii_cs_mul : opt_i_ii_cs;
	      else q_call(opc).fi = opt_i_7ii_cs;
	      return_true(sc, expr);
	    }
	  q_func2_arg(opc).o1 = sc->opts[sc->pc];
	  if (int_optimize(sc, cddr(expr)))
	    {
	      if (ifunc)
		{
		  q_call(opc).fi = opt_i_ii_cf;       /* caller(sc->opts[start]).fi -> opt_i_7i_c -> func(same_opt).i_7i_f = random_i_7i tmap */
		  if ((ifunc == add_i_ii) && (opc == sc->opts[sc->pc - 2]) &&
		      (q_call(sc->opts[start]).fi == opt_i_7i_c) &&
		      (q_func(sc->opts[start]).i_7i_f == random_i_7i))
		    {
		      q_call(opc).fi = opt_add_i_random_i;
		      q_arg2(opc).i = q_arg1(sc->opts[start]).i;
		      backup_pc(sc);
		    }
		  else if (ifunc == multiply_i_ii) q_call(opc).fi = opt_i_ii_cf_mul;
		}
	      else q_call(opc).fi = opt_i_7ii_cf;
	      q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
	      return_true(sc, expr);
	    }
	  sc->pc = start;
	  return_false(sc, expr);
	}

      /* arg1 not integer */
      arg1_slot = opt_integer_symbol(sc, arg1);
      if (arg1_slot)
	{
	  q_arg1(opc).p = arg1_slot;
	  if (is_t_integer(arg2))
	    {
	      q_arg2(opc).i = integer(arg2);
	      if (ifunc)
		{
		  if (q_func(opc).i_ii_f == add_i_ii)
		    q_call(opc).fi = opt_i_ii_sc_add;
		  else q_call(opc).fi = (q_func(opc).i_ii_f == subtract_i_ii) ? opt_i_ii_sc_sub : opt_i_ii_sc; /* add1/sub1 are not faster */
		}
	      else q_call(opc).fi = opt_i_7ii_sc;
	      if ((car(expr) == sc->modulo_symbol) &&
		  (integer(arg2) > 1))
		q_func(opc).i_ii_f = modulo_i_ii_unchecked;
	      else
		{
		  if (car(expr) == sc->ash_symbol)
		    {
		      if (q_arg2(opc).i < 0)
			{
			  q_func(opc).i_ii_f = (q_arg2(opc).i == -1) ? rsh_i_i2_direct : rsh_i_ii_unchecked;
			  q_call(opc).fi = opt_i_ii_sc;
			}
		      else
			if (q_arg2(opc).i < S7_INT_BITS)
			  {
			    q_func(opc).i_ii_f = lsh_i_ii_unchecked;
			    q_call(opc).fi = opt_i_ii_sc;
			  }}
		  else
		    if (q_arg2(opc).i > 0)
		      {
			/* these assume vunion is a union, not a struct; i_7ii_f otherwise might be leftover from a previous use */
			if (q_func(opc).i_7ii_f == quotient_i_7ii)
			  {
			    q_func(opc).i_ii_f = quotient_i_ii_unchecked;
			    q_call(opc).fi = opt_i_ii_sc;
			  }
			else
			  if ((q_arg2(opc).i > 1) && (q_func(opc).i_7ii_f == remainder_i_7ii))
			    {
			      q_func(opc).i_ii_f = remainder_i_ii_unchecked;
			      q_call(opc).fi = opt_i_ii_sc;
			    }}}
	      return_true(sc, expr);
	    }

	  /* arg2 not integer, arg1 is int symbol */
	  arg2_slot = opt_integer_symbol(sc, arg2);
	  if (arg2_slot)
	    {
	      q_arg2(opc).p = arg2_slot;
	      if (ifunc)
		q_call(opc).fi = (q_func(opc).i_ii_f == add_i_ii) ? opt_i_ii_ss_add : opt_i_ii_ss;
	      else q_call(opc).fi = opt_i_7ii_ss;
	      return_true(sc, expr);
	    }
	  if (int_optimize(sc, cddr(expr)))
	    {
	      q_func2_arg(opc).o1 = sc->opts[start];
	      q_func2(opc).fi = q_call(sc->opts[start]).fi;
	      if (ifunc)
		q_call(opc).fi = (q_func(opc).i_ii_f == add_i_ii) ? opt_i_ii_sf_add : opt_i_ii_sf;
	      else q_call(opc).fi = opt_i_7ii_sf;
	      return_true(sc, expr);
	    }
	  sc->pc = start;
	  return_false(sc, expr);
	}

      /* arg1 not int symbol */
      if (is_t_integer(arg2))
	{
	  q_arg2(opc).i = integer(arg2);
	  q_func1_arg(opc).o1 = sc->opts[sc->pc];
	  if (int_optimize(sc, cdr(expr)))
	    {
	      q_func1(opc).fi = q_func1_arg(opc).q_call(o1).fi;
	      if (!i_ii_fc_combinable(sc, opc, ifunc))
		{
		  if (ifunc)
		    {
		      if (q_func(opc).i_ii_f == add_i_ii) {q_call(opc).fi = opt_i_ii_fc_add; return_true(sc, expr);}
		      if (q_func(opc).i_ii_f == multiply_i_ii) {q_call(opc).fi = opt_i_ii_fc_mul; return_true(sc, expr);}
		      q_call(opc).fi = opt_i_ii_fc;

		      if ((q_func(opc).i_ii_f == subtract_i_ii) && (opc == sc->opts[sc->pc - 2]) &&
			  (q_call(sc->opts[start]).fi == opt_i_7i_c) &&
			  (q_func(sc->opts[start]).i_7i_f == random_i_7i))
			{
			  q_call(opc).fi = opt_subtract_random_i_i;
			  q_arg1(opc).i = q_arg1(sc->opts[start]).i;
			  backup_pc(sc);
			}}
		  else q_call(opc).fi = opt_i_7ii_fc;
		  if (q_arg2(opc).i > 0)
		    {
		      if (q_func(opc).i_7ii_f == quotient_i_7ii)
			{
			  q_func(opc).i_ii_f = quotient_i_ii_unchecked;
			  q_call(opc).fi = opt_i_ii_fc;
			}
		      else
			if ((q_arg2(opc).i > 1) && (q_func(opc).i_7ii_f == remainder_i_7ii))
			  {
			    q_func(opc).i_ii_f = remainder_i_ii_unchecked;
			    q_call(opc).fi = opt_i_ii_fc;
			  }}}
	      return_true(sc, expr);
	    }
	  sc->pc = start;
	  return_false(sc, expr);
	}

      /* arg1 not integer or symbol, arg2 not integer */
      q_func1_arg(opc).o1 = sc->opts[sc->pc];
      if (int_optimize(sc, cdr(expr)))
	{
	  q_func1(opc).fi = q_func1_arg(opc).q_call(o1).fi;
	  q_func2_arg(opc).o1 = sc->opts[sc->pc];
	  if (int_optimize(sc, cddr(expr)))
	    {
	      q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
	      q_call(opc).fi = (ifunc) ? opt_i_ii_ff : ((q_func(opc).i_7ii_f == quotient_i_7ii) ? opt_i_7ii_ff_quo : opt_i_7ii_ff);
	      return_true(sc, expr);
	    }
	  sc->pc = start;
	}}
  return_false(sc, expr);
}

s7_int opt_i_iii_fff(opt_info *o)
{
  s7_int i1 = q_i_func1_call(o);
  s7_int i2 = q_i_func2_call(o);
  s7_int i3 = q_i_func3_call(o);
  return(q_func(o).i_iii_f(i1, i2, i3));
}

bool i_iii_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  const int32_t start = sc->pc;
  const s7_i_iii_t ifunc = s7_i_iii_function(s_func);
  if (!ifunc) return_false(sc, expr);
  q_func1_arg(opc).o1 = sc->opts[start];
  if (int_optimize(sc, cdr(expr)))
    {
      q_func2_arg(opc).o1 = sc->opts[sc->pc];
      if (int_optimize(sc, cddr(expr)))
	{
	  q_func3_arg(opc).o1 = sc->opts[sc->pc];
	  if (int_optimize(sc, cdddr(expr)))
	    {
	      q_func(opc).i_iii_f = ifunc;
	      q_call(opc).fi = opt_i_iii_fff;
	      q_func1(opc).fi = q_func1_arg(opc).q_call(o1).fi;
	      q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
	      q_func3(opc).fi = q_func3_arg(opc).q_call(o1).fi;
	      return_true(sc, expr);
	    }}}
  sc->pc = start;
  return_false(sc, expr);
}

s7_int opt_i_7pii_ssf(opt_info *o)
{
  return(q_func(o).i_7pii_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)), q_i_func1_call(o)));
}

s7_int opt_i_7pii_ssf_vset(opt_info *o)
{
  return(int_vector_set_i_7pii_direct(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)), q_i_func1_call(o)));
}

s7_int opt_i_7pii_ssc(opt_info *o)
{
  return(q_func(o).i_7pii_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)), q_arg3(o).i));
}

s7_int opt_i_7pii_sss(opt_info *o)
{
  return(q_func(o).i_7pii_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)), integer(slot_value(q_arg3(o).p))));
}

s7_int opt_i_pii_sss_ivref_unchecked(opt_info *o)
{
  s7_pointer vec = slot_value(q_arg1(o).p);
  return(int_vector(vec, ((integer(slot_value(q_arg2(o).p)) * vector_offset(vec, 0)) + integer(slot_value(q_arg3(o).p)))));
}

s7_int opt_i_7pii_sif(opt_info *o)
{
  return(q_func(o).i_7pii_f(o->sc, slot_value(q_arg1(o).p), q_arg2(o).i, q_i_func3_call(o)));
}

s7_int opt_i_7pii_sff(opt_info *o)
{
  s7_int i1 = q_i_func2_call(o);
  s7_int i2 = q_i_func3_call(o);
  return(q_func(o).i_7pii_f(o->sc, slot_value(q_arg1(o).p), i1, i2));
}

bool i_7pii_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  s7_pointer sig;
  const s7_i_7pii_t pfunc = s7_i_7pii_function(s_func);
  if (!pfunc) return_false(sc, expr);
  sig = c_function_signature(s_func);
  if ((is_pair(sig)) &&
      (is_symbol(cadr(expr))))
    {
      s7_pointer slot, fname = car(expr);

      if ((is_target_or_its_alias(fname, s_func, sc->int_vector_set_symbol)) ||
	  (is_target_or_its_alias(fname, s_func, sc->byte_vector_set_symbol)))
	return(opt_int_vector_set(sc, (fname == sc->int_vector_set_symbol) ? 1 : 0, opc, cadr(expr), cddr(expr), NULL, cdddr(expr)));

      slot = opt_types_match(sc, cadr(sig), cadr(expr));
      if (slot)
	{
	  s7_pointer arg2, arg2_slot;
	  const int32_t start = sc->pc;
	  q_arg1(opc).p = slot;

	  if (((is_target_or_its_alias(fname, s_func, sc->int_vector_ref_symbol)) ||
	       (is_target_or_its_alias(fname, s_func, sc->byte_vector_ref_symbol))) &&
	      (vector_rank(slot_value(slot)) != 2))
	    return_false(sc, expr);

	  arg2 = caddr(expr);
	  arg2_slot = opt_integer_symbol(sc, arg2);
	  if (arg2_slot)
	    {
	      s7_pointer arg3_slot;
	      q_arg2(opc).p = arg2_slot;
	      arg3_slot = opt_integer_symbol(sc, cadddr(expr));
	      if (arg3_slot)
		{
		  q_arg3(opc).p = arg3_slot;
		  q_func(opc).i_7pii_f = pfunc;
		  q_call(opc).fi = opt_i_7pii_sss;
		  if ((pfunc == int_vector_ref_i_7pii) &&
		      (loop_end_fits(q_arg2(opc).p, vector_dimension(slot_value(q_arg1(opc).p), 0))) &&
		      (loop_end_fits(q_arg3(opc).p, vector_dimension(slot_value(q_arg1(opc).p), 1))))
		    q_call(opc).fi = opt_i_pii_sss_ivref_unchecked;
		  return_true(sc, expr);
		}
	      if (int_optimize(sc, cdddr(expr)))
		{
		  q_func(opc).i_7pii_f = pfunc;
		  q_call(opc).fi = opt_i_7pii_ssf;
		  q_func1_arg(opc).o1 = sc->opts[start];
		  q_func1(opc).fi = q_call(sc->opts[start]).fi;
		  return_true(sc, expr);
		}
	      return_false(sc, expr);
	    }
	  q_func2_arg(opc).o1 = sc->opts[sc->pc];
	  if (int_optimize(sc, cddr(expr)))
	    {
	      q_func3_arg(opc).o1 = sc->opts[sc->pc];
	      if (int_optimize(sc, cdddr(expr)))
		{
		  q_func(opc).i_7pii_f = pfunc;
		  q_call(opc).fi = opt_i_7pii_sff;
		  q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
		  q_func3(opc).fi = q_func3_arg(opc).q_call(o1).fi;
		  return_true(sc, expr);
		}}
	  sc->pc = start;
	}}
  return_false(sc, expr);
}

s7_int opt_i_7piii_sssf(opt_info *o)
{
  return(q_func(o).i_7piii_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)),
			     integer(slot_value(q_arg3(o).p)), q_i_func3_call(o)));
}

s7_int opt_i_piii_sssf_ivset_unchecked(opt_info *o)
{
  s7_pointer vec = slot_value(q_arg1(o).p);
  s7_int val = q_i_func3_call(o);
  int_vector(vec, ((integer(slot_value(q_arg2(o).p)) * vector_offset(vec, 0)) + integer(slot_value(q_arg3(o).p)))) = val;
  return(val);
}

s7_int opt_i_7piii_sssc(opt_info *o)
{
  return(q_func(o).i_7piii_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)),
				   integer(slot_value(q_arg3(o).p)), q_arg4(o).i));
}

s7_int opt_i_7piii_ssss(opt_info *o)
{
  return(q_func(o).i_7piii_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)),
				   integer(slot_value(q_arg3(o).p)), integer(slot_value(q_arg4(o).p))));
}

s7_int opt_i_7piii_sfff(opt_info *o)
{
  s7_int i1 = q_i_func2_call(o);
  s7_int i2 = q_i_func3_call(o);
  s7_int i3 = q_i_func4_call(o);
  return(q_func(o).i_7piii_f(o->sc, slot_value(q_arg1(o).p), i1, i2, i3));
}

bool opt_i_7piii_args(s7_scheme *sc, opt_info *opc, s7_pointer indexp1, s7_pointer indexp2, s7_pointer valp)
{
  /* opc->[5] is the called function (int-vector-set! etc) */
  s7_pointer slot2 = opt_integer_symbol(sc, car(indexp2));
  if (slot2)
    {
      s7_pointer slot1;
      q_arg3(opc).p = slot2;
      slot1 = opt_integer_symbol(sc, car(indexp1));
      if (slot1)
	{
	  s7_pointer slot3;
	  q_arg2(opc).p = slot1;
	  if (is_t_integer(car(valp)))
	    {
	      q_call(opc).fi = opt_i_7piii_sssc;
	      q_arg4(opc).i = integer(car(valp));
	      return_true(sc, NULL);
	    }
	  slot3 = opt_integer_symbol(sc, car(valp));
	  if (slot3)
	    {
	      q_arg4(opc).p = slot3;
	      q_call(opc).fi = opt_i_7piii_ssss;
	      return_true(sc, NULL);
	    }
	  q_func3_arg(opc).o1 = sc->opts[sc->pc];
	  if (int_optimize(sc, valp))
	    {
	      q_func3(opc).fi = q_func3_arg(opc).q_call(o1).fi;
	      q_call(opc).fi = opt_i_7piii_sssf;
	      if ((q_func(opc).i_7piii_f == int_vector_set_i_7piii) &&
		  (loop_end_fits(q_arg2(opc).p, vector_dimension(slot_value(q_arg1(opc).p), 0))) &&
		  (loop_end_fits(q_arg3(opc).p, vector_dimension(slot_value(q_arg1(opc).p), 1))))
		q_call(opc).fi = opt_i_piii_sssf_ivset_unchecked;
	      return_true(sc, NULL);
	    }}
      return_false(sc, valp);
    }
  q_func2_arg(opc).o1 = sc->opts[sc->pc];
  if (int_optimize(sc, indexp1))
    {
      q_func3_arg(opc).o1 = sc->opts[sc->pc];
      if (int_optimize(sc, indexp2))
	{
	  q_func4_arg(opc).o1 = sc->opts[sc->pc];
	  if (int_optimize(sc, valp))
	    {
	      q_call(opc).fi = opt_i_7piii_sfff;
	      q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
	      q_func3(opc).fi = q_func3_arg(opc).q_call(o1).fi;
	      q_func4(opc).fi = q_func4_arg(opc).q_call(o1).fi;
	      return_true(sc, NULL);
	    }}}
  return_false(sc, indexp1);
}

bool opt_int_vector_set(s7_scheme *sc, int32_t otype, opt_info *opc, s7_pointer v, s7_pointer indexp1, s7_pointer indexp2, s7_pointer valp)
{
  s7_pointer settee = s7_slot(sc, v);
  if ((is_slot(settee)) &&
      (!is_immutable(slot_value(settee))))
    {
      const s7_pointer vect = slot_value(settee);
      const bool int_case = (is_int_vector(vect));
      q_arg1(opc).p = settee; /* either ipii or ipiii arg1 */
      if ((int_case) || (is_byte_vector(vect)))
	{
	  if ((otype >= 0) && (otype != ((int_case) ? 1 : 0)))
	    return_false(sc, indexp1);
	  if ((!indexp2) &&
	      (vector_rank(vect) == 1)) /* q_ipii case */
	    {
	      s7_pointer slot;
	      q_func(opc).i_7pii_f = (int_case) ? int_vector_set_i_7pii : byte_vector_set_i_7pii;
	      slot = opt_integer_symbol(sc, car(indexp1));
	      if (slot)
		{
		  const int32_t start = sc->pc;
		  q_arg2(opc).p = slot;
		  if (loop_end_fits(q_arg2(opc).p, vector_length(vect)))
		    q_func(opc).i_7pii_f = (int_case) ? int_vector_set_i_7pii_direct : byte_vector_set_i_7pii_direct;
		  if ((is_pair(valp)) &&
		      (is_null(cdr(valp))) &&
		      (is_t_integer(car(valp))))
		    {
		      q_arg3(opc).i = integer(car(valp));
		      q_call(opc).fi = opt_i_7pii_ssc;
		      return_true(sc, NULL);
		    }
		  if (!int_optimize(sc, valp))
		    return_false(sc, valp);
		  q_call(opc).fi = (q_func(opc).i_7pii_f == int_vector_set_i_7pii_direct) ? opt_i_7pii_ssf_vset : opt_i_7pii_ssf;
		  q_func1_arg(opc).o1 = sc->opts[start];
		  q_func1(opc).fi = q_call(sc->opts[start]).fi;
		  return_true(sc, NULL);
		}
	      q_func2_arg(opc).o1 = sc->opts[sc->pc];
	      if (int_optimize(sc, indexp1))
		{
		  q_func3_arg(opc).o1 = sc->opts[sc->pc];
		  if (int_optimize(sc, valp))
		    {
		      q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
		      q_func3(opc).fi = q_func3_arg(opc).q_call(o1).fi;
		      if (q_func2(opc).fi == opt_i_c) /* (int-vector-set! v 0 (floor (sqrt i))) */
			{
			  q_call(opc).fi = opt_i_7pii_sif;
			  q_arg2(opc).i = q_func2_arg(opc).q_arg1(o1).i;
			}
		      else q_call(opc).fi = opt_i_7pii_sff;
		      return_true(sc, NULL);
		    }}
	      return_false(sc, valp);
	    }
	  if ((indexp2) &&
	      (vector_rank(vect) == 2)) /* q_ipiii case */
	    {
	      q_func(opc).i_7piii_f = (int_case) ? int_vector_set_i_7piii : byte_vector_set_i_7piii;
	      return(opt_i_7piii_args(sc, opc, indexp1, indexp2, valp));
	    }}}
  return_false(sc, v);
}

bool i_implicit_ok(s7_scheme *sc, s7_pointer s_slot, s7_pointer expr, int32_t len)
{
  const s7_pointer obj = slot_value(s_slot);
  if ((is_int_vector(obj)) || (is_byte_vector(obj)))
    {
      const bool int_case = is_int_vector(obj);
      s7_pointer slot;

      if ((len == 2) && /* ipi case */
	  (vector_rank(obj) == 1))
	{
	  opt_info *opc = alloc_opt_info(sc);
	  q_arg1(opc).p = s_slot;
	  slot = opt_integer_symbol(sc, cadr(expr));
	  if (slot)
	    {
	      q_call(opc).fi = opt_i_7pi_ss;
	      q_func(opc).i_7pi_f = (int_case) ? int_vector_ref_i_7pi : byte_vector_ref_i_7pi;
	      q_arg2(opc).p = slot;
	      if (loop_end_fits(q_arg2(opc).p, vector_length(obj)))
		q_func(opc).i_7pi_f = (int_case) ? int_vector_ref_i_pi_direct : byte_vector_ref_i_7pi_direct;
		  /* not q_call(opc).fi = opt_i_pi_ss_ivref -- this causes a huge slowdown in dup.scm?? */
	      return_true(sc, expr);
	    }
	  q_func2_arg(opc).o1 = sc->opts[sc->pc];
	  if (!int_optimize(sc, cdr(expr)))
	    return_false(sc, expr);
	  q_call(opc).fi = opt_i_7pi_sf;
	  q_func(opc).i_7pi_f = (int_case) ? int_vector_ref_i_7pi : byte_vector_ref_i_7pi;
	  q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
	  return_true(sc, expr);
	}
      if ((len == 3) && /* ipii case */
	  (vector_rank(obj) == 2))
	{
	  opt_info *opc = alloc_opt_info(sc);
	  q_arg1(opc).p = s_slot;
	  slot = opt_integer_symbol(sc, cadr(expr));
	  if (slot)
	    {
	      q_arg2(opc).p = slot;
	      slot = opt_integer_symbol(sc, caddr(expr));
	      if (!slot)
		return_false(sc, expr);
	      q_func(opc).i_7pii_f = (int_case) ? int_vector_ref_i_7pii : byte_vector_ref_i_7pii;
	      q_arg3(opc).p = slot;
	      q_call(opc).fi = opt_i_7pii_sss;
	      if ((int_case) &&
		  (loop_end_fits(q_arg2(opc).p, vector_dimension(obj, 0))) &&
		  (loop_end_fits(q_arg3(opc).p, vector_dimension(obj, 1))))
		q_call(opc).fi = opt_i_pii_sss_ivref_unchecked;
	      return_true(sc, expr);
	    }
	  q_func2_arg(opc).o1 = sc->opts[sc->pc];
	  if (int_optimize(sc, cdr(expr)))
	    {
	      q_func3_arg(opc).o1 = sc->opts[sc->pc];
	      if (int_optimize(sc, cddr(expr)))
		{
		  q_func(opc).i_7pii_f = (int_case) ? int_vector_ref_i_7pii : byte_vector_ref_i_7pii;
		  q_call(opc).fi = opt_i_7pii_sff;
		  q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
		  q_func3(opc).fi = q_func3_arg(opc).q_call(o1).fi;
		  return_true(sc, expr);
		}}}}
  return_false(sc, expr);
}

bool i_7piii_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  const s7_i_7piii_t func = s7_i_7piii_function(s_func);
  if ((func) && (is_symbol(cadr(expr))))
    {
      s7_pointer settee;
      if ((is_target_or_its_alias(car(expr), s_func, sc->int_vector_set_symbol)) ||
	  (is_target_or_its_alias(car(expr), s_func, sc->byte_vector_set_symbol)))
	return(opt_int_vector_set(sc, (car(expr) == sc->int_vector_set_symbol) ? 1 : 0, opc, cadr(expr), cddr(expr), cdddr(expr), cddddr(expr)));

      settee = s7_slot(sc, cadr(expr));
      if (is_slot(settee))
	{
	  s7_pointer vect = slot_value(settee);
	  if ((is_int_vector(vect)) && (vector_rank(vect) == 3))
	    {
	      q_func(opc).i_7piii_f = func;
	      q_arg1(opc).p = settee;
	      return(opt_i_7piii_args(sc, opc, cddr(expr), cdddr(expr), cddddr(expr)));
	    }}}
  return_false(sc, expr);
}

s7_int opt_i_add_any_f(opt_info *o)
{
  s7_int sum = 0;
  for (s7_int i = 0; i < q_i_am_args(o).i; i++)
    {
      opt_info *o1 = q_i_am_arg(o, i).o1;
#if WITH_WARNINGS && HAVE_OVERFLOW_CHECKS
      s7_int new_val, val = q_call(o1).fi(o1); /* this is not worth all this bother */
      if (add_overflow(sum, val, &new_val))
	{
	  s7_warn(o->sc, 128, "integer add overflow: (+ %" ld64 " %" ld64 ")\n", sum, val);
	  return(sum);
	}
      sum = new_val;
#else
      sum += q_call(o1).fi(o1);
#endif
    }
  return(sum);
}

s7_int opt_i_add2(opt_info *o)
{
  s7_int sum = q_i_am_func1_call(o);
  return(sum + q_i_am_func2_call(o));
}

s7_int opt_i_mul2(opt_info *o)
{
  s7_int sum = q_i_am_func1_call(o);
  return(sum * q_i_am_func2_call(o));
}

s7_int opt_i_add3(opt_info *o)
{
  s7_int sum = q_i_am_func1_call(o);
  sum +=       q_i_am_func2_call(o);
  return(sum + q_i_am_func3_call(o));
}

s7_int opt_i_mul3(opt_info *o)
{
  s7_int sum = q_i_am_func1_call(o);
  sum *=       q_i_am_func2_call(o);
  return(sum * q_i_am_func3_call(o));
}

s7_int opt_i_add4(opt_info *o)
{
  s7_int sum = q_i_am_func1_call(o);
  sum +=       q_i_am_func2_call(o);
  sum +=       q_i_am_func3_call(o);
  return(sum + q_i_am_func4_call(o));
}

s7_int opt_i_mul4(opt_info *o)
{
  s7_int sum = q_i_am_func1_call(o);
  sum *=       q_i_am_func2_call(o);
  sum *=       q_i_am_func3_call(o);
  return(sum * q_i_am_func4_call(o));
}

s7_int opt_i_mul_any_f(opt_info *o)
{
  s7_int sum = 1;
  for (s7_int i = 0; i < q_i_am_args(o).i; i++)
    {
      opt_info *o1 = q_i_am_arg(o, i).o1;
      sum *= q_call(o1).fi(o1);
    }
  return(sum);
}

bool i_add_any_ok(s7_scheme *sc, opt_info *opc, s7_pointer expr)
{
  s7_pointer p;
  const s7_pointer head = car(expr);
  int32_t cur_len;
  const int32_t start = sc->pc;
  for (cur_len = 0, p = cdr(expr); (is_pair(p)) && (cur_len < (num_vunions - 2)); p = cdr(p), cur_len++)
    {
      q_i_am_arg(opc, cur_len).o1 = sc->opts[sc->pc];
      if (!int_optimize(sc, p))
	break;
    }
  if (is_null(p))
    {
      q_i_am_args(opc).i = cur_len;
      if (cur_len <= 4)
	for (int32_t i = 0; i < cur_len; i++)
	  q_i_am_func(opc, i).fi = q_i_am_arg(opc, i).q_call(o1).fi;
      if (cur_len == 2)
	q_call(opc).fi = (head == sc->add_symbol) ? opt_i_add2 : opt_i_mul2;
      else
	if (cur_len == 3)
	  q_call(opc).fi = (head == sc->add_symbol) ? opt_i_add3 : opt_i_mul3;
	else
	  if (cur_len == 4)
	    q_call(opc).fi = (head == sc->add_symbol) ? opt_i_add4 : opt_i_mul4;
	  else q_call(opc).fi = (head == sc->add_symbol) ? opt_i_add_any_f : opt_i_mul_any_f;
      return_true(sc, expr);
    }
  sc->pc = start;
  return_false(sc, expr);
}

s7_int opt_set_i_i_f(opt_info *o)
{
  s7_int x = q_func(o).fi(q_arg2(o).o1);
  slot_set_value(q_arg1(o).p, make_integer(o->sc, x));
  return(x);
}

s7_int opt_set_i_i_fm(opt_info *o) /* called in increment: (set! sum (+ sum (...))) where all are ints */
{
  s7_int x = q_func(o).fi(q_arg2(o).o1);
  check_mutability(o->sc, o, __func__, __LINE__);
  set_integer(slot_value(q_arg1(o).p), x);
  return(x);
}

s7_int opt_set_i_i_fo(opt_info *o)
{
  s7_int x = integer(slot_value(q_arg3(o).p)) + q_arg2(o).i;
  slot_set_value(q_arg1(o).p, make_integer(o->sc, x));
  return(x);
}

s7_int opt_set_i_i_fom(opt_info *o)
{
  s7_int x = integer(slot_value(q_arg3(o).p)) + q_arg2(o).i;
  check_mutability(o->sc, o, __func__, __LINE__);
  set_integer(slot_value(q_arg1(o).p), x);
  return(x);
}

bool i_syntax_ok(s7_scheme *sc, s7_pointer expr, int32_t len)
{
  if ((car(expr) == sc->set_symbol) &&
      (len == 3))
    {
      const s7_pointer arg1 = cadr(expr);
      opt_info *opc = alloc_opt_info(sc);
      if (is_symbol(arg1))  /* (set! i 3) */
	{
	  s7_pointer settee;
	  if (is_immutable(arg1))
	    return_false(sc, expr);
	  settee = s7_slot(sc, arg1);
	  if ((is_slot(settee)) &&
	      (is_t_integer(slot_value(settee))) &&
	      (!is_immutable_slot(settee)) &&
	      ((!slot_has_setter(settee)) ||
	       ((is_c_function(slot_setter(settee))) &&
		((is_eq_initial_c_function_data(sc->is_integer_symbol, slot_setter(settee))) ||
		 (c_function_call(slot_setter(settee)) == b_is_integer_setter)))))
	    /* opt set! won't change type, and it is an integer now (and we might not hit opt_cell_set) */
	    {
	      opt_info *o1 = sc->opts[sc->pc];
	      q_arg1(opc).p = settee;
	      if (int_optimize(sc, cddr(expr)))
		{
		  if (set_i_i_f_combinable(sc, opc))
		    return_true(sc, expr);
		  q_call(opc).fi = (is_mutable_integer(slot_value(q_arg1(opc).p))) ? opt_set_i_i_fm : opt_set_i_i_f;
		  /* only a few opt_set_i_i_f|fo's remain in valcall suite */
		  q_arg2(opc).o1 = o1;
		  q_func(opc).fi = q_call(o1).fi;
		  return_true(sc, expr);
		}}}
      else
	if ((is_pair(arg1)) &&    /* if is_pair(settee) get setter */
	    (is_symbol(car(arg1))) &&
	    (is_pair(cdr(arg1))))
	  {
	    if (is_null(cddr(arg1)))
	      return(opt_int_vector_set(sc, -1, opc, car(arg1), cdr(arg1), NULL, cddr(expr)));
	    if (is_null(cdddr(arg1)))
	      return(opt_int_vector_set(sc, -1, opc, car(arg1), cdr(arg1), cddr(arg1), cddr(expr)));
	  }}
  return_false(sc, expr);
}

s7_pointer opt_do_step_i(opt_info *o)
{
  /* 1 stepper (multi inits perhaps), 1 body expr, 1 return-expr */
  /*   (do ((sum 0.0) (k 0 (+ k 1))) ((= k size) (set! (C i j) sum)) (set! sum (+ sum (* (A i k) (B k j))))) */
  opt_info *o1;
  opt_info *ostart = do_any_test(o);
  opt_info *ostep = do_stepper_opt(o);
  const opt_info *inits = do_any_inits(o);
  opt_info *body = do_any_body(o);
  s7_pointer (*fp)(opt_info *o) = q_call(body).fp;
  s7_pointer slot, result, stepper = NULL, si;
  s7_scheme *sc = o->sc;
  s7_int end, incr;
  const s7_pointer old_let = sc->curlet;
  gc_protect_via_stack(sc, old_let);
  set_curlet(sc, do_curlet(o));
  slot = let_slots(sc->curlet);
  for (int32_t k = 0; is_not_slot_end(slot); k++, slot = next_slot(slot))
    {
      o1 = do_expr(inits, k).o1;
      slot_set_value(slot, q_call(o1).fp(o1));
      if (has_stepper(slot)) stepper = slot;
    }
  end = integer(slot_value(q_arg2(ostart).p));
  incr = q_arg2(ostep).i;
  si = make_mutable_integer(sc, integer(slot_value(q_arg1(ostart).p)));
  if (stepper) slot_set_value(stepper, si);
  if (fp == opt_set_p_d_f_sf_add) /* ok since used only if body has one expr */
    {
      fp = opt_set_p_d_fm_sf_add;
      slot_set_value(q_arg1(body).p, make_mutable_real(sc, real(slot_value(q_arg1(body).p))));
    }
  while (integer(si) != end)
    {
      fp(body);
      integer(si) += incr;
    }
  clear_mutable_integer(si);
  if (fp == opt_set_p_d_fm_sf_add)
    clear_mutable_number(slot_value(q_arg1(body).p));
  o1 = do_any_results(o);
  result = q_call(o1).fp(o1);
  unstack_gc_protect(sc);
  set_curlet(sc, old_let);
  return(result);
}

bool int_optimize_1(s7_scheme *sc, s7_pointer form)
{
  const s7_pointer expr = car(form);
  s7_pointer head, s_func, s_slot = NULL;
  s7_int len;

  if (OPT_PRINT) fprintf(stderr, "     int_optimize %s\n", display(form));

  if (!is_pair(expr)) /* wrap constants/symbols */
    return_bool(sc, opt_int_not_pair(sc, expr), expr);
  head = car(expr);
  len = s7_list_length(sc, expr);
  if (is_symbol(head))
    {
      if ((is_syntactic_symbol(head)) ||
	  (is_syntactic_pair(expr)))
	return_bool(sc, i_syntax_ok(sc, expr, len), expr);
      s_slot = s7_slot(sc, head);
      if (!is_slot(s_slot)) return_false(sc, expr);
      s_func = slot_value(s_slot);
    }
  else
    if (is_c_function(head))
      s_func = head;
    else return_false(sc, expr);

  if (is_c_function(s_func))
    {
      opt_info *opc = alloc_opt_info(sc);
      switch (len)
	{
	case 2:
	  return_bool(sc, i_idp_ok(sc, opc, s_func, expr), expr);
	case 3:
	  return_bool(sc, ((i_ii_ok(sc, opc, s_func, expr)) ||
			   (i_7pi_ok(sc, opc, s_func, expr))), expr);
	case 4:
	  return_bool(sc, ((i_iii_ok(sc, opc, s_func, expr)) ||
			   (i_7pii_ok(sc, opc, s_func, expr))), expr);
	case 5:
	  {
	    int32_t pstart = sc->pc;
	    if (i_7piii_ok(sc, opc, s_func, expr))
	      return_true(sc, expr);
	    sc->pc = pstart;
	  }
	  /* fall through */
	default:
	  return_bool(sc, (((head == sc->add_symbol) ||
			    (head == sc->multiply_symbol)) &&
			   (i_add_any_ok(sc, opc, expr))), expr);
	}}
  else
    {
#if 0
      /* if (is_closure(s_func)) and body is one expr and safe, we could pull out the body, substitute pars for args, int_optimize that */
      /*    check for simple args and no definers/binders first (can't int-optimize them anyway) */
      if ((is_closure(s_func)) && (is_safe_closure(s_func)) && (!no_cell_opt(form)))
	{
	  const s7_pointer body = closure_body(s_func);
	  if ((is_null(cdr(body))) && (is_pair(car(body))))   /* this hits every test in s7test! */
	    {
	      if (caar(body) != sc->let_symbol)
		fprintf(stderr, "%s[%d]: %s %s\n", __func__, __LINE__, display(body), display(form));
	      /* see s7test (f3 123) -- expansion can lead to funclet confusion -- same in macros? but this would not be int_optimizable */
	      /* timing tests don't get many useful hits */
	    }}
#endif
      if ((is_macro(s_func)) && (!no_cell_opt(form)))
	{
	  const s7_pointer body = closure_body(s_func);
	  if ((is_null(cdr(body))) && (is_pair(car(body))) &&
	      ((caar(body) == sc->list_symbol) || (caar(body) == sc->list_values_symbol) || (is_eq_initial_c_function_data(sc->list_values_symbol, caar(body)))))
	    {
	      s7_pointer result = s7_macroexpand(sc, s_func, cdar(form)); /* cdar(form) = arglist */
	      if (result == sc->F) return_false(sc, expr);
	      return(int_optimize(sc, set_plist_1(sc, result)));
	    }}
      if (!s_slot) return_false(sc, expr);
      return_bool(sc, i_implicit_ok(sc, s_slot, expr, len), expr);
    }
  return_false(sc, expr);
}

bool int_optimize(s7_scheme *sc, s7_pointer expr) {return((int_optimize_1(sc, expr)) && (sc->pc < OPTS_SIZE));}
