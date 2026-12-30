#include "s7_internal.h"
#include "s7_for_map.h"
#include "s7_object_let.h"
#include "s7_closure.h"
#include "s7_object_sequence.h"
#include "s7_list_core.h"
#include "s7_optimizer_internal.h"
#define stack_top_let(Sc) (Sc->stack_end[-3])
#define stack_top_code(Sc) (Sc->stack_end[-4])
#undef stack_protected3
#define stack_protected3(Sc, Op) stack_top_let(Sc)
#undef set_stack_protected2
#define set_stack_protected2(Sc, Val, Op) stack_top_code(Sc) = (Val)
#undef set_stack_protected3
#define set_stack_protected3(Sc, Val, Op) stack_top_let(Sc) = (Val)



















s7_pfunc s7_cell_optimize(s7_scheme *sc, s7_pointer expr, bool nv);
bool tree_has_setters(s7_scheme *sc, s7_pointer tree);
#define q_call(o) o->v[0]
#define q_when_body(o, i) o->v[i + 5]
#define q_when_test_call(o) o->v[4].fb(o->v[3].o1)
#define set_map_unwind_list(Sc, Val) set_stack_protected3(Sc, Val, OP_MAP_UNWIND)
#define map_unwind_list(Sc)          stack_protected3(Sc, OP_MAP_UNWIND)
s7_pointer make_let_with_two_slots(s7_scheme *sc, s7_pointer old_let, s7_pointer symbol1, s7_pointer value1, s7_pointer symbol2, s7_pointer value2);
s7_pointer make_list(s7_scheme *sc, s7_int len, s7_pointer init);
s7_int proper_list_length(s7_pointer a);
s7_pointer copy_proper_list(s7_scheme *sc, s7_pointer lst);
int32_t closure_star_arity_to_int(s7_scheme *sc, s7_pointer clo);
s7_pointer update_let_with_slot(s7_scheme *sc, s7_pointer let, s7_pointer val);
#define MUTLIM 32 /* was 1000, sets when (in vector-length) to start using a mutated real, rather than make_real during the loop through the vector */
s7_pointer opt_float_any_nv(s7_scheme *sc);
s7_pointer opt_cell_any_nv(s7_scheme *sc);
s7_pointer opt_unless_p_1(opt_info *o);
s7_pointer opt_int_any_nv(s7_scheme *sc);

static s7_pointer inline_make_counter(s7_scheme *sc, s7_pointer iter) /* all calls are hit about the same: lg/sg */
{
  s7_pointer new_counter;
  new_cell(sc, new_counter, T_COUNTER);
  counter_set_result(new_counter, sc->nil);
  if ((S7_DEBUGGING) && (!is_iterator(iter)) && (!is_pair(iter))) fprintf(stderr, "%s[%d]: %s?\n", __func__, __LINE__, display(iter));
  counter_set_list(new_counter, iter);        /* iterator -- here it's always either an iterator or a pair */
  counter_set_capture(new_counter, 0);        /* will be capture_let_counter */
  counter_set_let(new_counter, sc->rootlet);  /* will be the saved let */
  counter_set_slots(new_counter, slot_end);   /* local let slots before body is evalled */
  stack_set_has_counters(sc->stack);
  return(new_counter);
}

static s7_pointer make_iterators(s7_scheme *sc, s7_pointer caller, s7_pointer args)
{
  s7_pointer p = cdr(args);
  sc->temp3 = args;
  sc->z = sc->nil;           /* don't use sc->args here -- it needs GC protection until we get the iterators */
  for (s7_int i = 2; is_pair(p); p = cdr(p), i++)
    {
      s7_pointer iter = car(p);
      if (!is_mappable(iter)) wrong_type_error_nr(sc, caller, i, iter, a_sequence_string);
      sc->z = (is_iterator(iter)) ? cons(sc, iter, sc->z) : cons(sc, s7_make_iterator(sc, iter), sc->z);
    }
  if ((S7_DEBUGGING) && (sc->temp3 != args)) fprintf(stderr, "%s[%d]: temp3: %s\n", __func__, __LINE__, display(sc->temp3));
  sc->temp3 = sc->unused;
  {
    s7_pointer result = proper_list_reverse_in_place(sc, sc->z);
    sc->z = sc->unused;
    return(result);
  }
}

static s7_pointer seq_init(s7_scheme *sc, s7_pointer seq)
{
  if (is_float_vector(seq)) return(real_zero);
  if (is_string(seq)) return(chars[65]);
  if ((is_int_vector(seq)) || (is_byte_vector(seq))) return(int_zero);
  return(sc->F);
}

static s7_pointer clear_for_each(s7_scheme *sc)
{
  sc->map_call_ctr--;
  unstack_with(sc, OP_MAP_UNWIND);
  return(sc->unspecified);
}

s7_pointer g_for_each_closure(s7_scheme *sc, s7_pointer clo, s7_pointer seq) /* one sequence arg */
{
  const s7_pointer body = closure_body(clo);
  if (!no_cell_opt(body)) /* if at top level we often get an unoptimized (not safe) function here that can be cell_optimized below */
    {
      s7_pfunc func = NULL;
      const s7_pointer old_let = sc->curlet, pars = closure_pars(clo);
      const s7_pointer val = seq_init(sc, seq);
      s7_pointer slot, result = NULL;

      set_curlet(sc, inline_make_let_with_slot(sc, closure_let(clo), (is_pair(car(pars))) ? caar(pars) : car(pars), val));
      slot = let_slots(sc->curlet);

      if (sc->map_call_ctr == 0)
	{
	  if (is_null(cdr(body)))
	    func = s7_optimize_nv(sc, body);
	  else
	    if (is_null(cddr(body))) /* 3 sometimes works */
	      {
		set_ulist_1(sc, sc->begin_symbol, body);
		func = s7_cell_optimize(sc, set_clist_1(sc, sc->u1_1), true); /* was list_1 via cons 8-Apr-21, true=nr */
	      }}

      if (func)
	{
	  push_stack_no_let(sc, OP_MAP_UNWIND, clo, seq);
	  sc->map_call_ctr++;
	  if (is_pair(seq))
	    {
	      for (s7_pointer vals = seq, slow_vals = vals; is_pair(vals); )
		{
		  slot_set_value(slot, car(vals));
		  func(sc);
		  vals = cdr(vals);
		  if (is_pair(vals))
		    {
		      slot_set_value(slot, car(vals));
		      func(sc);
		      vals = cdr(vals);
		      slow_vals = cdr(slow_vals);
		      if (vals == slow_vals) break;
		    }}
	      result = sc->unspecified;
	    }
	  else
	    if (is_float_vector(seq))
	      {
		const s7_double *vals = float_vector_floats(seq);
		const s7_int len = vector_length(seq);
		if ((len > MUTLIM) &&
		    (!tree_has_setters(sc, body)))
		  {
		    const s7_pointer sv = wrap_real(sc, 0.0); /* maybe make_mutable_real(sc, 0.0)? */
		    slot_set_value(slot, sv);
		    if (func == opt_float_any_nv)
		      {
			opt_info *o = sc->opts[0];
			s7_double (*fd)(opt_info *o) = q_call(o).fd;
			for (s7_int i = 0; i < len; i++) {set_real(sv, vals[i]); fd(o);}}
		    else
		      if (func == opt_cell_any_nv)
			{
			  opt_info *o = sc->opts[0];
			  opt_info *o1 = q_when_body(o, 0).o1;
			  s7_pointer (*fp)(opt_info *o) = q_call(o).fp;
			  if (fp == opt_unless_p_1)
			    for (s7_int i = 0; i < len; i++)
			      {
				set_real(sv, vals[i]);
				if (!(q_when_test_call(o))) q_call(o1).fp(o1);
			      }
			  else for (s7_int i = 0; i < len; i++) {set_real(sv, vals[i]); fp(o);}
			}
		      else for (s7_int i = 0; i < len; i++) {set_real(sv, vals[i]); func(sc);}
		  }
		else for (s7_int i = 0; i < len; i++) {slot_set_value(slot, make_real(sc, vals[i])); func(sc);}
		result = sc->unspecified;
	      }
	    else
	      if (is_int_vector(seq))
		{
		  const s7_int *vals = int_vector_ints(seq);
		  const s7_int len = vector_length(seq);
		  if ((len > MUTLIM) &&
		      (!tree_has_setters(sc, body)))
		    {
		      const s7_pointer sv = wrap_mutable_integer(sc, 0); /* make_mutable_integer? -- can we assume c_funcs won't use wrappers? */
		      slot_set_value(slot, sv);
		      /* since there are no setters, the inner step is also mutable if there is one.
		       *    func=opt_cell_any_nv, q_call(sc->opts[0]).fp(sc->opts[0]) fp=opt_do_1 -> mutable version
		       */
		      if (func == opt_int_any_nv)
			{
			  opt_info *o = sc->opts[0];
			  s7_int (*fi)(opt_info *o) = q_call(o).fi;
			  for (s7_int i = 0; i < len; i++) {set_integer(sv, vals[i]); fi(o);}
			}
		      else for (s7_int i = 0; i < len; i++) {set_integer(sv, vals[i]); func(sc);}
		    }
		  else for (s7_int i = 0; i < len; i++) {slot_set_value(slot, make_integer(sc, vals[i])); func(sc);}
		  result = sc->unspecified;
		}
	      else
		if (is_t_vector(seq))
		  {
		    const s7_pointer *vals = vector_elements(seq);
		    const s7_int len = vector_length(seq);
		    if (func == opt_cell_any_nv)
		      {
			opt_info *o = sc->opts[0];
			s7_pointer (*fp)(opt_info *o) = q_call(o).fp;
			for (s7_int i = 0; i < len; i++) {slot_set_value(slot, vals[i]); fp(o);}}
		    else for (s7_int i = 0; i < len; i++) {slot_set_value(slot, vals[i]); func(sc);}
		    result = sc->unspecified;
		  }
		else
		  if (is_string(seq))
		    {
		      const char *str = string_value(seq);
		      const s7_int len = string_length(seq);
		      for (s7_int i = 0; i < len; i++) {slot_set_value(slot, chars[(uint8_t)(str[i])]); func(sc);}
		      result = sc->unspecified;
		    }
		  else
		    if (is_byte_vector(seq))
		      {
			const uint8_t *vals = (const uint8_t *)byte_vector_bytes(seq);
			const s7_int len = vector_length(seq);
			if (func == opt_int_any_nv)
			  {
			    opt_info *o = sc->opts[0];
			    s7_int (*fi)(opt_info *o) = q_call(o).fi;
			    for (s7_int i = 0; i < len; i++) {slot_set_value(slot, small_int(vals[i])); fi(o);}}
			else for (s7_int i = 0; i < len; i++) {slot_set_value(slot, small_int(vals[i])); func(sc);}
			result = sc->unspecified;
		      }
	  if (result)
	    return(clear_for_each(sc));
	  if (!is_mappable(seq))
	    wrong_type_error_nr(sc, sc->for_each_symbol, 2, seq, a_sequence_string);
	  if (!is_iterator(seq))
	    {
	      seq = s7_make_iterator(sc, seq);
	      set_stack_protected2(sc, seq, OP_MAP_UNWIND);
	    }
	  /* push_stack_no_let(sc, OP_GC_PROTECT, seq, f); */
	  if (func == opt_cell_any_nv)
	    {
	      opt_info *o = sc->opts[0];
	      s7_pointer (*fp)(opt_info *o) = q_call(o).fp;
	      while (true)
		{
		  slot_set_value(slot, s7_iterate(sc, seq));
		  if (iterator_is_at_end(seq)) return(clear_for_each(sc));
		  fp(o);
		}}
	  if (func == opt_int_any_nv)
	    {
	      opt_info *o = sc->opts[0];
	      s7_int (*fi)(opt_info *o) = q_call(o).fi;
	      while (true)
		{
		  slot_set_value(slot, s7_iterate(sc, seq));
		  if (iterator_is_at_end(seq)) return(clear_for_each(sc));
		  fi(o);
		}}
	  while (true)
	    {
	      slot_set_value(slot, s7_iterate(sc, seq));
	      if (iterator_is_at_end(seq)) return(clear_for_each(sc));
	      func(sc);
	    }} /* we never get here -- the while loops above exit via return #<unspecified> */
      else /* not func -- unneeded "else" but otherwise confusing code */
	{
	  set_no_cell_opt(body);
	  set_curlet(sc, old_let);
	}}

  /* using op+1 to hop costs more here (and in map) than it saves */
  if ((is_null(cdr(body))) &&
      (is_pair(seq)))
    {
      s7_pointer c = inline_make_counter(sc, seq);
      counter_set_result(c, seq);
      push_stack(sc, OP_FOR_EACH_2, c, clo);
      return(sc->unspecified);
    }

  if (!is_mappable(seq))
    wrong_type_error_nr(sc, sc->for_each_symbol, 2, seq, a_sequence_string);
  begin_temp(sc->v, (is_iterator(seq)) ? seq : s7_make_iterator(sc, seq));
  push_stack(sc, OP_FOR_EACH_1, inline_make_counter(sc, sc->v), clo);
  end_temp(sc->v);
  return(sc->unspecified);
}

static void map_or_for_each_closure_pair_2(s7_scheme *sc, s7_pfunc func, s7_pointer seq1, s7_pointer seq2, s7_pointer slot1, s7_pointer slot2, bool for_each_case)
{
  for (s7_pointer fast1 = seq1, slow1 = seq1, fast2 = seq2, slow2 = seq2; (is_pair(fast1)) && (is_pair(fast2));
       fast1 = cdr(fast1), slow1 = cdr(slow1), fast2 = cdr(fast2), slow2 = cdr(slow2))
    {
      slot_set_value(slot1, car(fast1));
      slot_set_value(slot2, car(fast2));
      if (for_each_case)
	func(sc);
      else
	{
	  s7_pointer val = func(sc);
	  if (val != sc->no_value)
	    set_map_unwind_list(sc, cons(sc, val, map_unwind_list(sc))); /* see map_closure_2 below -- gc_protected3 is our temp */
	}
      if ((is_pair(cdr(fast1))) && (is_pair(cdr(fast2))))
	{
	  fast1 = cdr(fast1);
	  if (fast1 == slow1) break;
	  fast2 = cdr(fast2);
	  if (fast2 == slow2) break;
	  slot_set_value(slot1, car(fast1));
	  slot_set_value(slot2, car(fast2));
	  if (for_each_case)
	    func(sc);
	  else
	    {
	      s7_pointer val = func(sc);
	      if (val != sc->no_value)
		set_map_unwind_list(sc, cons(sc, val, map_unwind_list(sc)));
	    }}}
}

static void map_or_for_each_closure_vector_2(s7_scheme *sc, s7_pfunc func, s7_pointer seq1, s7_pointer seq2, s7_pointer slot1, s7_pointer slot2, bool for_each_case)
{
  s7_int len = vector_length(seq1);
  if (len > vector_length(seq2)) len = vector_length(seq2);
  for (s7_int i = 0; i < len; i++)
    {
      slot_set_value(slot1, vector_getter(seq1)(sc, seq1, i));
      slot_set_value(slot2, vector_getter(seq2)(sc, seq2, i));
      if (for_each_case)
	func(sc);
      else
	{
	  s7_pointer val = func(sc);
	  if (val != sc->no_value)
	    set_map_unwind_list(sc, cons(sc, val, map_unwind_list(sc)));
	}}
}

static void map_or_for_each_closure_string_2(s7_scheme *sc, s7_pfunc func, s7_pointer seq1, s7_pointer seq2, s7_pointer slot1, s7_pointer slot2, bool for_each_case)
{
  s7_int len = string_length(seq1);
  const char *s1 = string_value(seq1), *s2 = string_value(seq2);
  if (len > string_length(seq2)) len = string_length(seq2);
  for (s7_int i = 0; i < len; i++)
    {
      slot_set_value(slot1, chars[(uint8_t)(s1[i])]);
      slot_set_value(slot2, chars[(uint8_t)(s2[i])]);
      if (for_each_case)
	func(sc);
      else
	{
	  s7_pointer val = func(sc);
	  if (val != sc->no_value)
	    set_map_unwind_list(sc, cons(sc, val, map_unwind_list(sc)));
	}}
}

s7_pointer g_for_each_closure_2(s7_scheme *sc, s7_pointer clo, s7_pointer seq1, s7_pointer seq2)
{
  s7_pointer body = closure_body(clo);
  if (!no_cell_opt(body))
    {
      s7_pfunc func = NULL;
      const s7_pointer olde = sc->curlet, pars = closure_pars(clo);
      s7_pointer slot1, slot2;
      const s7_pointer val1 = seq_init(sc, seq1);
      const s7_pointer val2 = seq_init(sc, seq2);
      set_curlet(sc, make_let_with_two_slots(sc, closure_let(clo),
					     (is_pair(car(pars))) ? caar(pars) : car(pars), val1,
					     (is_pair(cadr(pars))) ? cadar(pars) : cadr(pars), val2));
      slot1 = let_slots(sc->curlet);
      slot2 = next_slot(slot1);

      if (sc->map_call_ctr == 0)
	{
	  if (is_null(cdr(body)))
	    func = s7_optimize_nv(sc, body);
	  else
	    if (is_null(cddr(body)))
	      {
		set_ulist_1(sc, sc->begin_symbol, body);
		func = s7_cell_optimize(sc, set_clist_1(sc, sc->u1_1), true);
	      }}

      if (func)
	{
	  s7_pointer result = NULL;
	  push_stack_no_let(sc, OP_MAP_UNWIND, clo, seq1);
	  sc->map_call_ctr++;
	  if ((is_pair(seq1)) && (is_pair(seq2)))
	    {
	      map_or_for_each_closure_pair_2(sc, func, seq1, seq2, slot1, slot2, true);
	      result = sc->unspecified;
	    }
	  else
	    if ((is_any_vector(seq1)) && (is_any_vector(seq2)))
	      {
		map_or_for_each_closure_vector_2(sc, func, seq1, seq2, slot1, slot2, true);
		result = sc->unspecified;
	      }
	    else
	      if ((is_string(seq1)) && (is_string(seq2)))
		{
		  map_or_for_each_closure_string_2(sc, func, seq1, seq2, slot1, slot2, true);
		  result = sc->unspecified;
		}
	  sc->map_call_ctr--;
	  unstack_with(sc, OP_MAP_UNWIND);
	  set_curlet(sc, olde);
	  if (result) return(result);
	  set_no_cell_opt(body);
	}
      else /* not func */
	{
	  set_no_cell_opt(body);
	  set_curlet(sc, olde);
	}}

  if (!is_mappable(seq1)) wrong_type_error_nr(sc, sc->for_each_symbol, 2, seq1, a_sequence_string); /* is_mappable includes is_iterator */
  if (!is_mappable(seq2)) wrong_type_error_nr(sc, sc->for_each_symbol, 3, seq2, a_sequence_string);

  sc->z = (is_iterator(seq1)) ? seq1 : s7_make_iterator(sc, seq1);
  sc->z = (is_iterator(seq2)) ? list_2(sc, sc->z, seq2) : list_2(sc, sc->z, s7_make_iterator(sc, seq2));
  push_stack(sc, OP_FOR_EACH, cons_unchecked(sc, sc->z, make_list(sc, 2, sc->nil)), clo);
  sc->z = sc->unused;
  return(sc->unspecified);
}

static bool for_each_arg_is_null(s7_scheme *sc, s7_pointer args)
{
  s7_pointer p = args;
  bool got_nil = false;
  for (s7_int i = 2; is_pair(p); p = cdr(p), i++)
    {
      s7_pointer obj = car(p);
      if (!is_mappable(obj))
	{
	  if (is_null(obj))
	    got_nil = true;
	  else wrong_type_error_nr(sc, sc->for_each_symbol, i, obj, a_sequence_string);
	}}
  return(got_nil);
}

s7_pointer g_for_each(s7_scheme *sc, s7_pointer args)
{

  const s7_pointer clo = car(args);
  const s7_int len = proper_list_length(cdr(args));
  bool arity_ok = false;

  /* try the normal case first */
  sc->value = clo;
  if (is_closure(clo))                            /* not lambda* that might get confused about arg names */
    {
      if ((len == 1) &&
	  (is_pair(closure_pars(clo))) &&
	  (is_null(cdr(closure_pars(clo)))))
	arity_ok = true;
    }
  else
    if (is_c_object(clo)) /* see note in g_map; s7_is_aritable can clobber sc->args=plist=args */
      args = copy_proper_list(sc, args);
    else
      if (!is_applicable(clo))
	return(method_or_bust(sc, clo, sc->for_each_symbol, args, something_applicable_string, 1));

  if ((!arity_ok) &&
      (!s7_is_aritable(sc, clo, len)))
    error_nr(sc, sc->wrong_number_of_args_symbol,
	     set_elist_4(sc, wrap_string(sc, "for-each first argument ~A called with ~D argument~P?", 53), clo, wrap_integer(sc, len), wrap_integer(sc, len)));

  if (for_each_arg_is_null(sc, cdr(args))) return(sc->unspecified);

  /* if function is safe c func, do the for-each locally */
  if (is_safe_c_function(clo))
    {
      const s7_p_p_t fp = s7_p_p_function(clo); /* s7_b_p_t would work if we could cast it, and others (return value is discarded) */
      if ((fp) && (len == 1))
	{
	  if (is_pair(cadr(args)))
	    {
	      for (s7_pointer fast = cadr(args), slow = cadr(args); is_pair(fast); fast = cdr(fast), slow = cdr(slow))
		{
		  fp(sc, car(fast));
		  if (is_pair(cdr(fast)))
		    {
		      fast = cdr(fast);
		      if (fast == slow) break;
		      fp(sc, car(fast));
		    }}
	      return(sc->unspecified);
	    }
	  if (is_any_vector(cadr(args)))
	    {
	      const s7_pointer vec = cadr(args);
	      const s7_int vlen = vector_length(vec);
	      if (is_float_vector(vec))
		{
		  s7_pointer rl = wrap_real(sc, 0.0); /* maybe make_mutable_real(sc, 0.0) -- not sure this is safe */
		  begin_temp(sc->x, rl);
		  for (s7_int i = 0; i < vlen; i++)
		    {
		      set_real(rl, float_vector(vec, i));
		      fp(sc, rl);
		    }
		  end_temp(sc->x);
		}
	      else
		if (is_int_vector(vec))
		  {
		    s7_pointer iv = wrap_mutable_integer(sc, 0); /* make_mutable_integer? */
		    begin_temp(sc->x, iv);
		    for (s7_int i = 0; i < vlen; i++)
		      {
			set_integer(iv, int_vector(vec, i));
			fp(sc, iv);
		      }
		    end_temp(sc->x);
		  }
		else
		  for (s7_int i = 0; i < vlen; i++)
		    fp(sc, vector_getter(vec)(sc, vec, i)); /* LOOP_4 here gains almost nothing */
	      return(sc->unspecified);
	    }
	  if (is_string(cadr(args)))
	    {
	      const s7_pointer str = cadr(args);
	      const char *s = string_value(str);
	      const s7_int slen = string_length(str);
	      for (s7_int i = 0; i < slen; i++) fp(sc, chars[(uint8_t)(s[i])]);
	      return(sc->unspecified);
	    }}
      {
	s7_function func = c_function_call(clo);    /* presumably this is either display/write, or method call? */
	s7_pointer iters;
	sc->z = make_iterators(sc, sc->for_each_symbol, args);
	sc->z = cons_unchecked(sc, sc->z, make_list(sc, len, sc->nil));
	push_stack_no_let(sc, OP_GC_PROTECT, sc->args, sc->z); /* temporary GC protection */
	if (len == 1)
	  {
	    const s7_pointer iter = caar(sc->z), fargs = cdr(sc->z);
	    sc->z = sc->unused;
	    while (true)
	      {
		set_car(fargs, s7_iterate(sc, iter));
		if (iterator_is_at_end(iter))
		  {
		    /* not pop_stack here since that can clobber sc->code et al, and if this for-each call is
		     *   being treated as safe, fn_proc(for-each) assumes everywhere that sc->code is left alone.
		     */
		    unstack_gc_protect(sc);
		    sc->z = sc->unused;
		    return(sc->unspecified);
		  }
		func(sc, fargs);
	      }}
	iters = sc->z;
	sc->z = sc->unused;
	while (true)
	  {
	    for (s7_pointer iterp = car(iters), fargs = cdr(iters); is_pair(iterp); iterp = cdr(iterp), fargs = cdr(fargs))
	      {
		set_car(fargs, s7_iterate(sc, car(iterp)));
		if (iterator_is_at_end(car(iterp)))
		  {
		    unstack_gc_protect(sc);
		    return(sc->unspecified);
		  }}
	    func(sc, cdr(iters));
	  }}}

  /* if closure call is straightforward, use OP_FOR_EACH_1 */
  if ((len == 1) &&
      (((is_closure(clo)) &&
	(closure_arity_to_int(sc, clo) == 1) &&
	(!is_constant_symbol(sc, car(closure_pars(clo))))) ||
       ((is_closure_star(clo)) &&
	(closure_star_arity_to_int(sc, clo) == 1) &&
	(!is_constant_symbol(sc, (is_pair(car(closure_pars(clo)))) ? caar(closure_pars(clo)) : car(closure_pars(clo)))))))
    return(g_for_each_closure(sc, clo, cadr(args)));

  push_stack(sc, OP_FOR_EACH, cons_unchecked(sc, make_iterators(sc, sc->for_each_symbol, args), make_list(sc, len, sc->nil)), clo);
  sc->z = sc->unused;
  return(sc->unspecified);
}

bool op_for_each(s7_scheme *sc)
{
  const s7_pointer iterators = car(sc->args);
  const s7_pointer saved_args = cdr(sc->args);
  sc->temp9 = saved_args;
  for (s7_pointer args = saved_args, iters = iterators; is_pair(args); args = cdr(args), iters = cdr(iters))
    {
      set_car(args, s7_iterate(sc, car(iters)));
      if (iterator_is_at_end(car(iters)))
	{
	  sc->value = sc->unspecified;
	  sc->temp9 = sc->unused;
	  return(true);
	}}
  push_stack_direct(sc, OP_FOR_EACH);
  sc->args = (needs_copied_args(sc->code)) ? copy_proper_list(sc, saved_args) : saved_args;
  sc->temp9 = sc->unused;
  return(false);
}

bool inline_op_for_each_1(s7_scheme *sc)  /* called once in eval, case fb gc iter */
{
  const s7_pointer counter = sc->args;
  s7_pointer code;
  const s7_pointer p = counter_list(counter);
  const s7_pointer arg = s7_iterate(sc, p);
  if (iterator_is_at_end(p))
    {
      sc->value = sc->unspecified;
      return(true);
    }
  code = T_Clo(sc->code);
  if (counter_capture(counter) != sc->capture_let_counter)
    {
      const s7_pointer sym = car(closure_pars(code));
      set_curlet(sc, inline_make_let_with_slot(sc, closure_let(code), (is_symbol(sym)) ? sym : car(sym), arg));
      counter_set_let(counter, sc->curlet);
      counter_set_slots(counter, let_slots(sc->curlet));
      counter_set_capture(counter, sc->capture_let_counter);
    }
  else
    {
      let_set_slots(counter_let(counter), counter_slots(counter)); /* this is needed (unless safe_closure but that costs more to check than this set) */
      set_curlet(sc, update_let_with_slot(sc, counter_let(counter), arg));
    }
  push_stack(sc, OP_FOR_EACH_1, counter, code);
  sc->code = T_Pair(closure_body(code));
  return(false);
}

bool inline_op_for_each_2(s7_scheme *sc) /* called once in eval, lg set */
{
  const s7_pointer counter = sc->args;
  const s7_pointer lst = counter_list(counter);
  if (!is_pair(lst))  /* '(1 2 . 3) as arg? -- counter_list can be anything here */
    {
      sc->value = sc->unspecified;
      return(true);
    }
  counter_set_list(counter, cdr(lst));
  if (sc->cur_op == OP_FOR_EACH_3)
    {
      counter_set_result(counter, cdr(counter_result(counter)));
      if (counter_result(counter) == counter_list(counter))
	{
	  sc->value = sc->unspecified;
	  return(true);
	}
      push_stack_direct(sc, OP_FOR_EACH_2);
    }
  else push_stack_direct(sc, OP_FOR_EACH_3);
  if (counter_capture(counter) != sc->capture_let_counter)
    {
      const s7_pointer pars = closure_pars(sc->code);
      set_curlet(sc, inline_make_let_with_slot(sc, closure_let(sc->code), (is_pair(car(pars))) ? caar(pars) : car(pars), car(lst)));
      counter_set_let(counter, sc->curlet);
      counter_set_slots(counter, let_slots(sc->curlet));
      counter_set_capture(counter, sc->capture_let_counter);
    }
  else
    {
      let_set_slots(counter_let(counter), counter_slots(counter));
      set_curlet(sc, update_let_with_slot(sc, counter_let(counter), car(lst)));
    }
  sc->code = car(closure_body(sc->code));
  return(false);
}

s7_pointer g_map_closure(s7_scheme *sc, s7_pointer clo, s7_pointer seq) /* one sequence argument */
{
  const s7_pointer body = closure_body(clo);
  sc->value = clo;

  if (!no_cell_opt(body))
    {
      s7_pfunc func = NULL;
      const s7_pointer old_let = sc->curlet, pars = closure_pars(clo);
      s7_pointer slot;
      set_curlet(sc, inline_make_let_with_slot(sc, closure_let(clo), (is_pair(car(pars))) ? caar(pars) : car(pars), seq_init(sc, seq)));
      slot = let_slots(sc->curlet);

      if (sc->map_call_ctr == 0)
	{
	  if (is_null(cdr(body)))
	    func = s7_cell_optimize(sc, body, false);
	  else
	    if (is_null(cddr(body)))
	      {
		set_ulist_1(sc, sc->begin_symbol, body);
		func = s7_cell_optimize(sc, set_clist_1(sc, sc->u1_1), false); /* list_1 8-Apr-21 */
	      }}
      if (func)
	{
	  s7_pointer val, result = NULL; /* val could be localized */
	  push_stack_no_let(sc, OP_MAP_UNWIND, clo, seq);
	  sc->map_call_ctr++;
	  if (is_pair(seq))
	    {
	      set_map_unwind_list(sc, sc->nil);
	      for (s7_pointer fast = seq, slow = seq; is_pair(fast); fast = cdr(fast), slow = cdr(slow))
		{
		  slot_set_value(slot, car(fast));
		  val = func(sc);
		  if (val != sc->no_value) set_map_unwind_list(sc, cons(sc, val, map_unwind_list(sc)));
		  if (is_pair(cdr(fast)))
		    {
		      fast = cdr(fast);
		      if (fast == slow)	break;
		      slot_set_value(slot, car(fast));
		      val = func(sc);
		      if (val != sc->no_value) set_map_unwind_list(sc, cons(sc, val, map_unwind_list(sc)));
		    }}
	      result = proper_list_reverse_in_place(sc, map_unwind_list(sc));
	    }
	  else
	    if (is_float_vector(seq))
	      {
		const s7_double *vals = float_vector_floats(seq);
		const s7_int len = vector_length(seq);
		set_map_unwind_list(sc, sc->nil);
		for (s7_int i = 0; i < len; i++)
		  {
		    slot_set_value(slot, make_real(sc, vals[i]));
		    val = func(sc);
		    if (val != sc->no_value) set_map_unwind_list(sc, cons(sc, val, map_unwind_list(sc)));
		  }
		result = proper_list_reverse_in_place(sc, map_unwind_list(sc));
	      }
	    else
	      if (is_int_vector(seq))
		{
		  const s7_int *vals = int_vector_ints(seq);
		  const s7_int len = vector_length(seq);
		  set_map_unwind_list(sc, sc->nil);
		  for (s7_int i = 0; i < len; i++)
		    {
		      slot_set_value(slot, make_integer(sc, vals[i]));
		      val = func(sc);
		      if (val != sc->no_value) set_map_unwind_list(sc, cons(sc, val, map_unwind_list(sc)));
		    }
		  result = proper_list_reverse_in_place(sc, map_unwind_list(sc));
		}
	      else
		if (is_complex_vector(seq))
		  {
		    const s7_complex *vals = complex_vector_complexes(seq);
		    const s7_int len = vector_length(seq);
		    set_map_unwind_list(sc, sc->nil);
		    for (s7_int i = 0; i < len; i++)
		      {
			slot_set_value(slot, c_complex_to_s7(sc, vals[i]));
			val = func(sc);
			if (val != sc->no_value) set_map_unwind_list(sc, cons(sc, val, map_unwind_list(sc)));
		      }
		    result = proper_list_reverse_in_place(sc, map_unwind_list(sc));
		  }
		else
		  if (is_t_vector(seq))
		    {
		      const s7_pointer *vals = vector_elements(seq);
		      const s7_int len = vector_length(seq);
		      set_map_unwind_list(sc, sc->nil);
		      for (s7_int i = 0; i < len; i++)
			{
			  slot_set_value(slot, vals[i]);
			  val = func(sc);
			  if (val != sc->no_value) set_map_unwind_list(sc, cons(sc, val, map_unwind_list(sc)));
			}
		      result = proper_list_reverse_in_place(sc, map_unwind_list(sc));
		    }
		  else
		    if (is_string(seq))
		      {
			const s7_int len = string_length(seq);
			const char *str = string_value(seq);
			set_map_unwind_list(sc, sc->nil);
			for (s7_int i = 0; i < len; i++)
			  {
			    slot_set_value(slot, chars[(uint8_t)(str[i])]);
			    val = func(sc);
			    if (val != sc->no_value) set_map_unwind_list(sc, cons(sc, val, map_unwind_list(sc)));
			  }
			result = proper_list_reverse_in_place(sc, map_unwind_list(sc));
		      }
	  sc->map_call_ctr--;
	  unstack_with(sc, OP_MAP_UNWIND);
	  if ((S7_DEBUGGING) && (sc->map_call_ctr < 0)) {fprintf(stderr, "%s[%d]: map ctr: %" ld64 "\n", __func__, __LINE__, sc->map_call_ctr); sc->map_call_ctr = 0;}
	  if (result) return(result);
	}
      set_no_cell_opt(body);
      set_curlet(sc, old_let);
    }
  if ((is_null(cdr(body))) &&
      (is_pair(seq)))
    {
      /* here we need to check for a setter, and if any, push with dynamic-unwind, then restore later.
       *   (let ((hk (make-hook 'x))) (define (func) (map hk (list 0 6))) (set! (setter hk) (lambda (y) y)) (func))
       */
      if (is_any_procedure(closure_setter_or_map_list(clo))) /* should we restore #f? */
	push_stack(sc, OP_DYNAMIC_UNWIND, list_3(sc, clo, closure_setter(clo), sc->T), sc->restore_setter);
      /* the passed list will be car(args) when dynamic_unwind calls (f . args) */
      /* all this complexity because there is no place to store the "slow" version of seq for circular list checks */
      closure_set_map_list(clo, seq);
      push_stack(sc, OP_MAP_2, inline_make_counter(sc, seq), clo);
      return(sc->unspecified);
    }
  if (!is_mappable(seq)) wrong_type_error_nr(sc, sc->map_symbol, 2, seq, a_sequence_string);
  begin_temp(sc->v, (is_iterator(seq)) ? seq : s7_make_iterator(sc, seq));
  push_stack(sc, OP_MAP_1, inline_make_counter(sc, sc->v), clo);
  end_temp(sc->v);
  return(sc->nil);
}

s7_pointer g_map_closure_2(s7_scheme *sc, s7_pointer clo, s7_pointer seq1, s7_pointer seq2) /* two sequences */
{
  const s7_pointer body = closure_body(clo);
  if (!no_cell_opt(body))
    {
      s7_pfunc func = NULL;
      const s7_pointer old_let = sc->curlet, pars = closure_pars(clo);
      s7_pointer slot1, slot2;
      const s7_pointer val1 = seq_init(sc, seq1);
      const s7_pointer val2 = seq_init(sc, seq2);
      set_curlet(sc, make_let_with_two_slots(sc, closure_let(clo),
					     (is_pair(car(pars))) ? caar(pars) : car(pars), val1,
					     (is_pair(cadr(pars))) ? cadar(pars) : cadr(pars), val2));
      slot1 = let_slots(sc->curlet);
      slot2 = next_slot(slot1);

      if (sc->map_call_ctr == 0)
	{
	  if (is_null(cdr(body)))
	    func = s7_cell_optimize(sc, body, false);
	  else
	    if (is_null(cddr(body)))
	      {
		set_ulist_1(sc, sc->begin_symbol, body);
		func = s7_cell_optimize(sc, set_clist_1(sc, sc->u1_1), false);
	      }}
      if (func)
	{
	  s7_pointer result = NULL;
	  push_stack_no_let(sc, OP_MAP_UNWIND, clo, seq1);
	  sc->map_call_ctr++;
	  if ((is_pair(seq1)) && (is_pair(seq2)))
	    {
	      set_map_unwind_list(sc, sc->nil);
	      map_or_for_each_closure_pair_2(sc, func, seq1, seq2, slot1, slot2, false); /* builds result on gc_protected3 */
	      result = proper_list_reverse_in_place(sc, map_unwind_list(sc));
	    }
	  else
	    if ((is_any_vector(seq1)) && (is_any_vector(seq2)))
	      {
		set_map_unwind_list(sc, sc->nil);
		map_or_for_each_closure_vector_2(sc, func, seq1, seq2, slot1, slot2, false);
		result = proper_list_reverse_in_place(sc, map_unwind_list(sc));
	      }
	    else
	      if ((is_string(seq1)) && (is_string(seq2)))
		{
		  set_map_unwind_list(sc, sc->nil);
		  map_or_for_each_closure_string_2(sc, func, seq1, seq2, slot1, slot2, false);
		  result = proper_list_reverse_in_place(sc, map_unwind_list(sc));
		}
	  sc->map_call_ctr--;
	  unstack_with(sc, OP_MAP_UNWIND);
	  set_curlet(sc, old_let);
	  if (result) return(result);
	  set_no_cell_opt(body);
	}
      else /* not func */
	{
	  set_no_cell_opt(body);
	  set_curlet(sc, old_let);
	}}

  if (!is_mappable(seq1)) wrong_type_error_nr(sc, sc->for_each_symbol, 2, seq1, a_sequence_string);
  if (!is_mappable(seq2)) wrong_type_error_nr(sc, sc->for_each_symbol, 3, seq2, a_sequence_string);

  sc->z = (is_iterator(seq1)) ? seq1 : s7_make_iterator(sc, seq1);
  sc->z = (is_iterator(seq2)) ? list_2(sc, sc->z, seq2) : list_2(sc, sc->z, s7_make_iterator(sc, seq2));

  push_stack(sc, OP_MAP, inline_make_counter(sc, sc->z), clo);
  sc->z = sc->unused;
  return(sc->unspecified);
}

s7_pointer g_map(s7_scheme *sc, s7_pointer args)
{

  /* (apply f (map <safe f> ...)) e.g. f=append -> use safe_list for map output list here? also for (<safe-func> (map...))
   *   but less savings if mapped func would have used the same safe_list?
   */
  const s7_pointer clo = car(args);
  s7_int len = 0;
  bool got_nil = false;

  for (s7_pointer p = cdr(args); is_pair(p); p = cdr(p), len++)
    if (!is_mappable(car(p)))
      {
	if (is_null(car(p)))
	  got_nil = true;
	else wrong_type_error_nr(sc, sc->map_symbol, len + 2, car(p), a_sequence_string);
      }

  switch (type(clo))
    {
    case T_C_FUNCTION:
      if (!c_function_is_aritable(clo, len))
	error_nr(sc, sc->wrong_number_of_args_symbol,
		 set_elist_4(sc, wrap_string(sc, "map ~A: ~D argument~P?", 22), clo, wrap_integer(sc, len), wrap_integer(sc, len)));
    case T_C_RST_NO_REQ_FUNCTION:
      /* if function is safe c func, do the map locally */
      if (got_nil) return(sc->nil);
      if (is_safe_procedure(clo))
	{
	  s7_pointer val;
	  const s7_function func = c_function_call(clo);
	  if (is_pair(cadr(args)))
	    {
	      if (len == 1)
		{
		  const s7_p_p_t fp = s7_p_p_function(clo);
		  if (fp)
		    {
		      val = list_1_unchecked(sc, sc->nil);
		      gc_protect_via_stack(sc, val);
		      for (s7_pointer fast = cadr(args), slow = cadr(args); is_pair(fast); fast = cdr(fast), slow = cdr(slow))
			{
			  s7_pointer fval = fp(sc, car(fast));
			  if (fval != sc->no_value) set_car(val, cons(sc, fval, car(val)));
			  if (is_pair(cdr(fast)))
			    {
			      fast = cdr(fast);
			      if (fast == slow) break;
			      fval = fp(sc, car(fast));
			      if (fval != sc->no_value) set_car(val, cons(sc, fval, car(val)));
			    }}
		      unstack_gc_protect(sc);
		      return(proper_list_reverse_in_place(sc, car(val)));
		    }}
	      if ((len == 2) && (is_pair(caddr(args))))
		{
		  const s7_p_pp_t fp = s7_p_pp_function(clo);
		  if (fp)
		    {
		      val = list_1_unchecked(sc, sc->nil);
		      gc_protect_via_stack(sc, val);
		      for (s7_pointer fast1 = cadr(args), slow1 = cadr(args), fast2 = caddr(args), slow2 = caddr(args);
			   (is_pair(fast1)) && (is_pair(fast2));
			   fast1 = cdr(fast1), slow1 = cdr(slow1), fast2 = cdr(fast2), slow2 = cdr(slow2))
			{
			  s7_pointer fval = fp(sc, car(fast1), car(fast2));
			  if (fval != sc->no_value) set_car(val, cons(sc, fval, car(val)));
			  if ((is_pair(cdr(fast1))) && (is_pair(cdr(fast2))))
			    {
			      fast1 = cdr(fast1);
			      if (fast1 == slow1) break;
			      fast2 = cdr(fast2);
			      if (fast2 == slow2) break;
			      fval = fp(sc, car(fast1), car(fast2));
			      if (fval != sc->no_value) set_car(val, cons(sc, fval, car(val)));
			    }}
		      unstack_gc_protect(sc);
		      return(proper_list_reverse_in_place(sc, car(val)));
		    }}}
	  if ((is_string(cadr(args))) && (len == 1))
	    {
	      const s7_p_p_t fp = s7_p_p_function(clo);
	      if (fp)
		{
		  s7_pointer str = cadr(args);
		  const char *s = string_value(str);
		  val = list_1_unchecked(sc, sc->nil);
		  gc_protect_via_stack(sc, val);
		  len = string_length(str);
		  for (s7_int i = 0; i < len; i++)
		    {
		      s7_pointer fval = fp(sc, chars[(uint8_t)(s[i])]);
		      if (fval != sc->no_value) set_car(val, cons(sc, fval, car(val)));
		    }
		  unstack_gc_protect(sc);
		  return(proper_list_reverse_in_place(sc, car(val)));
		}}
	  if ((is_any_vector(cadr(args))) && (len == 1))
	    {
	      const s7_p_p_t fp = s7_p_p_function(clo);
	      if (fp)
		{
		  const s7_pointer vec = cadr(args);
		  val = list_1_unchecked(sc, sc->nil);
		  gc_protect_via_stack(sc, val);
		  len = vector_length(vec);
		  for (s7_int i = 0; i < len; i++)
		    {
		      s7_pointer fval = fp(sc, vector_getter(vec)(sc, vec, i));
		      if (fval != sc->no_value) set_car(val, cons(sc, fval, car(val)));
		    }
		  unstack_gc_protect(sc);
		  return(proper_list_reverse_in_place(sc, car(val)));
		}}

	  {
	    s7_pointer val1, old_args, iter_list;
	    sc->z = make_iterators(sc, sc->map_symbol, args);
	    val1 = cons_unchecked(sc, sc->z, make_list(sc, len, sc->nil));
	    iter_list = sc->z;
	    old_args = sc->args;
	    push_stack_no_let(sc, OP_GC_PROTECT, val1, val = cons(sc, sc->nil, sc->code)); /* temporary GC protection: need to protect val1, iter_list, val */
	    sc->z = sc->unused;
	    while (true)
	      {
		s7_pointer fval;
		for (s7_pointer iters = iter_list, vals = cdr(val1); is_pair(iters); iters = cdr(iters), vals = cdr(vals))
		  {
		    set_car(vals, s7_iterate(sc, car(iters)));
		    if (iterator_is_at_end(car(iters)))
		      {
			unstack_gc_protect(sc);
			sc->args = T_Pos(old_args); /* can be #<unused> or #<counter> */
			return(proper_list_reverse_in_place(sc, car(val)));
		      }}
		fval = func(sc, cdr(val1)); /* multiple-values? values is unsafe, but s7_values used externally and claims to be safe? */ /* func = c_function_call(f) */
		if (fval != sc->no_value)
		  set_car(val, cons(sc, fval, car(val)));
	      }}}

      else /* not safe procedure */
	if ((clo == global_value(sc->values_symbol)) &&
	    (len == 1) &&
	    (!has_methods(cadr(args)))) /* iterator should be ok here -- object_to_list can handle it */
	  {
	    s7_pointer p = object_to_list(sc, cadr(args));
	    if (p != cadr(args))
	      return(p);
	  }
      break;

    case T_CLOSURE: case T_CLOSURE_STAR:
      {
	const int32_t fargs = (is_closure(clo)) ? closure_arity_to_int(sc, clo) : closure_star_arity_to_int(sc, clo);
	if ((len == 1) &&
	    (fargs == 1) &&
	    (!is_constant_symbol(sc, (is_pair(car(closure_pars(clo)))) ? caar(closure_pars(clo)) : car(closure_pars(clo)))))
	  {
	    if (got_nil) return(sc->nil);
	    if (is_closure_star(clo))
	      return(g_map_closure(sc, clo, cadr(args)));

	    begin_temp(sc->v, (!is_iterator(cadr(args))) ? s7_make_iterator(sc, cadr(args)) : cadr(args));
	    push_stack(sc, OP_MAP_1, inline_make_counter(sc, sc->v), clo);
	    end_temp(sc->v);
	    symbol_increment_ctr(car(closure_pars(clo)));
	    return(sc->nil);
	  }
	if (((fargs >= 0) && (fargs < len)) ||
	    ((is_closure(clo)) && (abs(fargs) > len)))
	  error_nr(sc, sc->wrong_number_of_args_symbol,
		   set_elist_4(sc, wrap_string(sc, "map ~A: ~D argument~P?", 22), clo, wrap_integer(sc, len), wrap_integer(sc, len)));
	if (got_nil) return(sc->nil);
      }
      break;

    case T_C_OBJECT:
      /* args if sc->args (plist + c_object) can be clobbered here by s7_is_aritable, so we need to protect it */
      args = copy_proper_list(sc, args);
      sc->temp9 = args;

    default:
      if (!is_applicable(clo))
	return(method_or_bust(sc, clo, sc->map_symbol, args, something_applicable_string, 1));
      if ((!is_pair(clo)) &&
	  (!s7_is_aritable(sc, clo, len)))
	error_nr(sc, sc->wrong_number_of_args_symbol,
		 set_elist_4(sc, wrap_string(sc, "map: ~D argument~P for ~A?", 26), wrap_integer(sc, len), wrap_integer(sc, len), clo));
      if (got_nil) return(sc->nil);
      break;
    }
  sc->z = make_iterators(sc, sc->map_symbol, args);
  push_stack(sc, OP_MAP, inline_make_counter(sc, sc->z), clo);
  sc->z = sc->unused;
  return(sc->nil);
}

bool op_map(s7_scheme *sc)
{
  const s7_pointer counter = sc->args;
  sc->z = sc->nil;                     /* can't use preset args list here (as in for-each): (map list '(a b c)) */
  for (s7_pointer iters = counter_list(counter); is_pair(iters); iters = cdr(iters))
    {
      const s7_pointer val = s7_iterate(sc, car(iters));
      if (iterator_is_at_end(car(iters)))
	{
	  sc->value = proper_list_reverse_in_place(sc, counter_result(counter));
	  sc->z = sc->unused;
	  return(true);
	}
      sc->z = cons(sc, val, sc->z);
    }
  push_stack_direct(sc, OP_MAP_GATHER);
  sc->args = proper_list_reverse_in_place(sc, sc->z);
  sc->z = sc->unused;
  if (needs_copied_args(sc->code))
    sc->args = copy_proper_list(sc, sc->args);
  return(false);
}

bool op_map_1(s7_scheme *sc)
{
  const s7_pointer args = sc->args, code = sc->code;
  const s7_pointer p = counter_list(args);
  const s7_pointer val = s7_iterate(sc, p);
  if (iterator_is_at_end(p))
    {
      sc->value = proper_list_reverse_in_place(sc, counter_result(args));
      return(true);
    }
  push_stack_direct(sc, OP_MAP_GATHER_1);
  if (counter_capture(args) != sc->capture_let_counter)
    {
      const s7_pointer pars = closure_pars(code);
      set_curlet(sc, inline_make_let_with_slot(sc, closure_let(code), (is_pair(car(pars))) ? caar(pars) : car(pars), val));
      counter_set_let(args, sc->curlet);
      counter_set_slots(args, let_slots(sc->curlet));
      counter_set_capture(args, sc->capture_let_counter);
    }
  else
    {
      /* the counter_slots field saves the original local let slot(s) representing the function
       *   argument.  If the function has internal defines, they get added to the front of the
       *   slots list, but update_let_with_slot (maybe stupidly) assumes only the one original
       *   slot exists when it updates its symbol_id from the (possibly changed) let_id.  So,
       *   a subsequent reference to the parameter name causes "unbound variable", or a segfault
       *   if the check has been optimized away.  I think each function call should start with
       *   the original let slots, so counter_slots saves that pointer, and resets it here.
       */
      let_set_slots(counter_let(args), counter_slots(args));
      set_curlet(sc, update_let_with_slot(sc, counter_let(args), val));
    }
  sc->code = T_Pair(closure_body(code));
  return(false);
}

bool op_map_2(s7_scheme *sc) /* possibly lg */
{
  s7_pointer cur_args;
  const s7_pointer counter = sc->args, code = sc->code;
  {
    const s7_pointer p = counter_list(counter);
    if (!is_pair(p))
      {
	sc->value = proper_list_reverse_in_place(sc, counter_result(counter));
	return(true);
      }
    cur_args = car(p);
    counter_set_list(counter, cdr(p));
  }
  if (sc->cur_op == OP_MAP_GATHER_3)
    {
      closure_set_map_list(code, cdr(closure_map_list(code)));
      /* this depends on code (the function) being non-recursive, else closure_setter gets stepped on */
      if (closure_map_list(code) == counter_list(counter))
	{
	  sc->value = proper_list_reverse_in_place(sc, counter_result(counter));
	  return(true);
	}
      push_stack_direct(sc, OP_MAP_GATHER_2);
    }
  else push_stack_direct(sc, OP_MAP_GATHER_3);

  if (counter_capture(counter) != sc->capture_let_counter)
    {
      s7_pointer pars = closure_pars(code);
      set_curlet(sc, inline_make_let_with_slot(sc, closure_let(code), (is_pair(car(pars))) ? caar(pars) : car(pars), cur_args));
      counter_set_let(counter, sc->curlet);
      counter_set_slots(counter, let_slots(sc->curlet));
      counter_set_capture(counter, sc->capture_let_counter);
    }
  else
    {
      let_set_slots(counter_let(counter), counter_slots(counter)); /* needed -- see comment under for-each above */
      set_curlet(sc, update_let_with_slot(sc, counter_let(counter), cur_args));
    }
  sc->code = car(closure_body(code));
  return(false);
}

s7_pointer revappend(s7_scheme *sc, s7_pointer a, s7_pointer b)
{
  /* (map (lambda (x) (if (odd? x) (apply values '(1 2 3)) (values))) (list 1 2 3 4)) is a bad case -- we have to copy the incoming list (in op_map_gather) */
  s7_pointer p = b;
  if (is_not_null(a))
    {
      a = copy_proper_list(sc, a);
      do {
	s7_pointer q = cdr(a);
	set_cdr(a, p);
	p = a;
	a = q;
      } while (is_pair(a));
    }
  return(p);
}

void inline_op_map_gather(s7_scheme *sc) /* called thrice in eval, cb lg map */
{
  if (sc->value != sc->no_value)
    {
      if (is_multiple_value(sc->value))
	counter_set_result(sc->args, revappend(sc, multiple_value(sc->value), counter_result(sc->args)));
      else
	if ((is_mutable(sc->value)) && (is_t_integer(sc->value)))
	  counter_set_result(sc->args, cons(sc, make_integer(sc, integer(sc->value)), counter_result(sc->args)));
	else counter_set_result(sc->args, cons(sc, sc->value, counter_result(sc->args)));
    }
}
