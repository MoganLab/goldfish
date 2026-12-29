#include "s7_internal.h"
typedef bool (safe_sym_t)(s7_scheme *sc, s7_pointer sym, s7_pointer var_list);
#include "s7_case.h"


s7_pointer object_to_string_truncated(s7_scheme *sc, s7_pointer obj);
bool is_all_fxable(s7_scheme *sc, s7_pointer exprs);
bool is_undefined_feed_to(s7_scheme *sc, const s7_pointer sym);
bool is_fxable(s7_scheme *sc, s7_pointer expr);
s7_function fx_choose(s7_scheme *sc, const s7_pointer holder, const s7_pointer var_list, safe_sym_t *checker);
void fx_curlet_tree_in(s7_scheme *sc, s7_pointer code);
void fx_annotate_args(s7_scheme *sc, s7_pointer args, s7_pointer let_or_list);
void fx_curlet_tree(s7_scheme *sc, s7_pointer code);
#define push_stack_no_args_direct(Sc, Op)       push_stack(Sc, Op, Sc->unused, Sc->code)
#define push_stack_no_args(Sc, Op, Code)        push_stack(Sc, Op, Sc->unused, Code)
#define if_pair_set_up_begin_unchecked(Sc) if (is_pair(cdr(Sc->code))) push_stack_no_args(Sc, Sc->begin_op, cdr(Sc->code)); Sc->code = car(Sc->code);
bool let_symbol_is_safe(s7_scheme *sc, s7_pointer sym, s7_pointer var_list);


/* Functions migrated from src/s7.c */
s7_pointer check_case(s7_scheme *sc)
{
  /* we're not checking repeated or ridiculous (non-eqv?) keys here because they aren't errors */
  bool keys_simple = true, has_feed_to = false, keys_single = true, bodies_simple = true, has_else = false, use_fx = true;
  int32_t key_type = T_FREE;
  const s7_pointer code = cdr(sc->code), form = sc->code;

  if (!is_pair(code))                                            /* (case) or (case . 1) */
    syntax_error_nr(sc, "case has no selector:  ~S", 25, form);
  if (!is_pair(cdr(code)))                                       /* (case 1) or (case 1 . 1) */
    syntax_error_nr(sc, "case has no clauses?:  ~S", 25, form);
  if (!is_pair(cadr(code)))                                      /* (case 1 1) */
    syntax_error_nr(sc, "case clause is not a pair? ~S", 29, form);
  set_opt3_any(code, sc->unspecified);

  {
    s7_pointer clauses;
    for (clauses = cdr(code); is_pair(clauses); clauses = cdr(clauses))
      {
	s7_pointer keys, clause = car(clauses);
	if (!is_pair(clause))
	  error_nr(sc, sc->syntax_error_symbol,
		   set_elist_3(sc, wrap_string(sc, "case clause ~S messed up in ~A", 30),
			       clauses, object_to_string_truncated(sc, form)));
	if (!is_list(cdr(clause)))                               /* (case 1 ((1))) */
	  error_nr(sc, sc->syntax_error_symbol,
		   set_elist_3(sc, wrap_string(sc, "case clause result ~S is messed up in ~A", 40),
			       clause, object_to_string_truncated(sc, form)));
	if ((bodies_simple) &&
	    ((is_null(cdr(clause))) || (!is_null(cddr(clause)))))
	  bodies_simple = false;

	use_fx = ((use_fx) && (is_pair(cdr(clause))) && (is_all_fxable(sc, cdr(clause))));
	keys = car(clause);
	if (!is_pair(keys))
	  {
	    if ((keys != sc->else_symbol) &&                      /* (case 1 (2 1)) */
		((!is_symbol(keys)) ||
		 (s7_symbol_value(sc, keys) != sc->else_symbol))) /* "proper list" below because: (case 1 (() 2) ... */
	      error_nr(sc, sc->syntax_error_symbol,
		       set_elist_4(sc, wrap_string(sc, "case clause key-list ~S in ~S is not a proper list or 'else', in ~A", 67),
				   keys, clause, object_to_string_truncated(sc, form)));
	    has_else = true;
	    if (is_not_null(cdr(clauses)))                        /* (case 1 (else 1) ((2) 1)) */
	      syntax_error_nr(sc, "case 'else' clause is not the last clause: ~S", 45, clauses);
	    if (!is_null(cdr(clause)))                            /* else (else) so return selector */
	      {
		if (is_pair(cddr(clause)))
		  {
		    set_opt3_any(code, cdr(clause));
		    bodies_simple = false;
		  }
		else
		  {
		    set_opt3_any(code, ((bodies_simple) && (keys_single)) ? cadr(clause) : cdr(clause));
		    set_opt1_clause(clauses, cadr(clause));
		  }}}
	else
	  {
	    if (!is_simple(car(keys))) keys_simple = false;
	    if (!is_null(cdr(keys)))   keys_single = false;
	    if (key_type == T_FREE)
	      key_type = type(car(keys));
	    else
	      if (key_type != type(car(keys)))
		key_type = NUM_TYPES;
	    if (key_type == T_SYMBOL) set_case_key(car(keys));

	    for (keys = cdr(keys); is_pair(keys); keys = cdr(keys))
	      {
		if (!is_simple(car(keys)))
		  keys_simple = false;
		if (key_type != type(car(keys)))
		  key_type = NUM_TYPES;
		if (key_type == T_SYMBOL) set_case_key(car(keys));
	      }
	    if (!is_null(keys))                                          /* (case () ((1 . 2) . hi) . hi) */
	      error_nr(sc, sc->syntax_error_symbol,
		       set_elist_3(sc, wrap_string(sc, "case key list ~S is improper, in ~A", 35),
				   clause, object_to_string_truncated(sc, form)));
	  }
	if (!s7_is_proper_list(sc, cdr(clause)))                         /* (case 2 ((1 2) 1 . 2)) */
	  error_nr(sc, sc->syntax_error_symbol,
		   set_elist_3(sc, wrap_string(sc, "case: stray dot? ~S in ~A", 25),
			       clause, object_to_string_truncated(sc, form)));
	if ((is_pair(cdr(clause))) && (is_undefined_feed_to(sc, cadr(clause))))
	  {
	    has_feed_to = true;
	    if (!is_pair(cddr(clause)))                                  /* (case 1 (else =>)) */
	      error_nr(sc, sc->syntax_error_symbol,
		       set_elist_3(sc, wrap_string(sc, "case: '=>' target missing: ~S in ~A", 35),
				   clause, object_to_string_truncated(sc, form)));
	    if (is_pair(cdddr(clause)))                                  /* (case 1 (else => + - *)) */
	      error_nr(sc, sc->syntax_error_symbol,
		       set_elist_3(sc, wrap_string(sc, "case: '=>' has too many targets: ~S in ~A", 41),
				   clause, object_to_string_truncated(sc, form)));
	  }}
    if (is_not_null(clauses))                                            /* (case x ((1 2)) . 1) */
      syntax_error_nr(sc, "case: stray dot? ~S", 19, form);
  }
  if ((keys_single) &&
      (bodies_simple))
    {
      for (s7_pointer clauses = cdr(code); is_not_null(clauses); clauses = cdr(clauses))
	{
	  set_opt2_any(clauses, caar(clauses));
	  if (is_pair(opt2_any(clauses)))
	    {
	      set_opt2_any(clauses, car(opt2_any(clauses)));
	      if (is_pair(cdar(clauses)))
		set_opt1_clause(clauses, cadar(clauses));
	    }}}
  else
    for (s7_pointer clauses = cdr(code); is_not_null(clauses); clauses = cdr(clauses))
      {
	set_opt2_any(clauses, caar(clauses));
	if ((is_pair(opt2_any(clauses))) &&
	    (is_pair(cdar(clauses))))
	  set_opt1_clause(clauses, cadar(clauses));
      }
  if (key_type == T_INTEGER)
    set_has_integer_keys(form);

  /* X_Y_Z: X (selector): S=symbol, A=fxable, P=any, Y: E(keys simple) G(any keys) I(integer keys) , Z: S: no =>, bodies simple, keys single G: all else, -- ?? */
  pair_set_syntax_op(form, OP_CASE_P_G_G); /* fallback on this */
  if ((has_feed_to) ||
      (!bodies_simple) ||  /* x_x_g g=general keys or bodies */
      (!keys_single))
    {
      if (!keys_simple) /* x_g_g */
	{
	  if (is_fxable(sc, car(code)))
	    {
	      pair_set_syntax_op(form, OP_CASE_A_G_G);
	      set_fx_direct(code, fx_choose(sc, code, sc->curlet, let_symbol_is_safe));
	      if ((is_fx_treeable(cdr(code))) && (curlet_has_slots(sc))) fx_curlet_tree_in(sc, code);
	    }
	  else pair_set_syntax_op(form, OP_CASE_P_G_G);
	}
      else             /* x_e_g */
	{
	  if (!has_else) set_opt3_any(code, sc->unused); /* affects all that goto CASE_E_G */
	  if (is_fxable(sc, car(code)))
	    {
	      pair_set_syntax_op(form, (key_type == T_SYMBOL) ? OP_CASE_A_S_G : OP_CASE_A_E_G);
	      set_fx_direct(code, fx_choose(sc, code, sc->curlet, let_symbol_is_safe));
	      if ((is_fx_treeable(cdr(code))) && (curlet_has_slots(sc))) fx_curlet_tree_in(sc, code);
	    }
	  else pair_set_syntax_op(form, OP_CASE_P_E_G);
	}}
  else                 /* x_x_s */
    if (!keys_simple)  /* x_g|i_s */
      {
	if (is_fxable(sc, car(code)))
	  {
	    pair_set_syntax_op(form, ((key_type == T_INTEGER)) ? OP_CASE_A_I_S : OP_CASE_A_G_S);
	    set_fx_direct(code, fx_choose(sc, code, sc->curlet, let_symbol_is_safe));
	    if ((is_fx_treeable(cdr(code))) && (curlet_has_slots(sc))) fx_curlet_tree_in(sc, code);
	  }
	else pair_set_syntax_op(form, ((key_type == T_INTEGER)) ? OP_CASE_P_I_S : OP_CASE_P_G_S);
      }
    else              /* x_e_s */
      if (is_fxable(sc, car(code)))
	{
	  pair_set_syntax_op(form, OP_CASE_A_E_S);
	  set_fx_direct(code, fx_choose(sc, code, sc->curlet, let_symbol_is_safe));
	  if ((is_fx_treeable(cdr(code))) && (curlet_has_slots(sc))) fx_curlet_tree_in(sc, code);
	}
      else pair_set_syntax_op(form, OP_CASE_P_E_S);

  if ((use_fx) && (has_else) && (!has_feed_to))
    {
      const opcode_t op = optimize_op(form);
      if ((op == OP_CASE_A_E_S) || (op == OP_CASE_A_G_S) || (op == OP_CASE_A_S_G) || ((op == OP_CASE_A_I_S)))
	{
	  pair_set_syntax_op(form,
			     (op == OP_CASE_A_I_S) ? OP_CASE_A_I_S_A :
			       ((op == OP_CASE_A_E_S) ? OP_CASE_A_E_S_A :
				 ((op == OP_CASE_A_S_G) ? OP_CASE_A_S_G_A : OP_CASE_A_G_S_A)));
	  for (s7_pointer clauses = cdr(code); is_pair(clauses); clauses = cdr(clauses))
	    {
	      s7_pointer clause = cdar(clauses);
	      fx_annotate_args(sc, clause, sc->curlet);
	      if ((is_fx_treeable(cdr(code))) && (curlet_has_slots(sc))) fx_curlet_tree(sc, clause);
	      if (is_null(cdr(clauses))) set_opt3_any(code, clause);
	    }}}
  {
    s7_pointer selector = cadr(form);
    if (!is_pair(selector))
      {
	sc->value = (is_symbol(selector)) ? lookup_checked(sc, selector) : selector;
	return(NULL);
      }
    push_stack_no_args_direct(sc, OP_CASE_G_G);
    sc->code = selector;
    return(selector);
  }
}

bool op_case_i_s(s7_scheme *sc)
{
  const s7_pointer selector  = sc->value;
  const s7_pointer else_clause = opt3_any(cdr(sc->code));
  if (else_clause != sc->unspecified)
    {
      if (is_t_integer(selector))
	{
	  const s7_int val = integer(selector);
	  for (s7_pointer clauses = cddr(sc->code); is_pair(cdr(clauses)); clauses = cdr(clauses))
	    if (integer(opt2_any(clauses)) == val)
	      {
		sc->code = opt1_clause(clauses);
		return(false);
	      }}
      sc->code = else_clause;
      return(false);
    }
  if (is_t_integer(selector))
    {
      const s7_int val = integer(selector);
      for (s7_pointer clauses = cddr(sc->code); is_pair(clauses); clauses = cdr(clauses))
	if (integer(opt2_any(clauses)) == val)
	  {
	    sc->code = opt1_clause(clauses);
	    return(false);
	  }}
  sc->value = sc->unspecified;
  return(true);
}

s7_pointer fx_case_a_i_s_a(s7_scheme *sc, s7_pointer code) /* inline saves about 30 in tleft */
{
  const s7_pointer selector = fx_call(sc, cdr(code));
  if (is_t_integer(selector))
    {
      const s7_int val = integer(selector);
      for (s7_pointer clauses = cddr(sc->code); is_pair(cdr(clauses)); clauses = cdr(clauses)) /* code = (case ...) */
	if (integer(opt2_any(clauses)) == val)
	  return(fx_call(sc, cdar(clauses)));
    }
  return(fx_call(sc, opt3_any(cdr(code))));
}

bool op_case_e_g_1(s7_scheme *sc, const s7_pointer selector, bool ok)
{
  s7_pointer clauses;
  if (ok)
    {
      for (clauses = cddr(sc->code); is_pair(clauses); clauses = cdr(clauses))
	{
	  s7_pointer keys = opt2_any(clauses);
	  if (!is_pair(keys)) /* i.e. else? */
	    goto ELSE_CASE_1;
	  do {
	    if (car(keys) == selector)
	      goto ELSE_CASE_1;
	    keys = cdr(keys);
	  } while (is_pair(keys));
	}
      sc->value = sc->unspecified;
      pop_stack(sc);
      return(true);
    }

  sc->code = opt3_any(cdr(sc->code));
  if (sc->code == sc->unused)    /* set in check_case if no else clause */
    sc->value = sc->unspecified;
  else
    if (is_pair(sc->code))
      goto ELSE_CASE_2;
  pop_stack(sc);
  return(true);

 ELSE_CASE_1:
  /* clauses is the entire matching clause, (case 2 ((2) 3)), clauses: (((2) 3)) */
  sc->code = T_Lst(cdar(clauses));
  if (is_null(sc->code))  /* sc->value is already the selector */
    {
      pop_stack(sc);
      return(true);
    }

 ELSE_CASE_2:
  if (is_null(cdr(sc->code)))
    {
      sc->code = car(sc->code);
      sc->cur_op = optimize_op(sc->code);
      return(true);
    }
  if (is_undefined_feed_to(sc, car(sc->code)))
    return(false);

  push_stack_no_args(sc, sc->begin_op, T_Pair(cdr(sc->code)));
  sc->code = car(sc->code);
  sc->cur_op = optimize_op(sc->code);
  return(true);
}

static inline s7_pointer fx_call_all(s7_scheme *sc, s7_pointer code)
{
  s7_pointer p;
  for (p = code; is_pair(cdr(p)); p = cdr(p))
    fx_call(sc, p);
  return(fx_call(sc, p));
}

s7_pointer fx_case_a_s_g_a(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer selector = fx_call(sc, cdr(code));
  if (is_case_key(selector))
    for (s7_pointer clauses = cddr(sc->code); is_pair(clauses); clauses = cdr(clauses))
      {
	s7_pointer keys = opt2_any(clauses);
	if (!is_pair(keys)) /* i.e. else? */
	  return(fx_call_all(sc, cdar(clauses))); /* else clause */
	do {
	  if (car(keys) == selector)
	    return(fx_call_all(sc, cdar(clauses)));
	  keys = cdr(keys);
	} while (is_pair(keys));
      }
  return(fx_call_all(sc, opt3_any(cdr(code)))); /* selector is not a case-key */
}

bool op_case_g_g(s7_scheme *sc)
{
  s7_pointer clauses;
  if (has_integer_keys(sc->code))
    {
      s7_int selector;
      sc->code = cddr(sc->code);
      if (is_t_integer(sc->value))
	selector = integer(sc->value);
      else
	{
	    {
	      for (clauses = sc->code; is_pair(clauses); clauses = cdr(clauses))
		if (!is_pair(caar(clauses)))
		  goto ELSE_CASE;
	      sc->value = sc->unspecified;
	      pop_stack(sc);
	      return(true);
	    }}
      for (clauses = sc->code; is_pair(clauses); clauses = cdr(clauses))
	{
	  s7_pointer keys = caar(clauses);
	  if (!is_pair(keys))
	    goto ELSE_CASE;
	  for (; is_pair(keys); keys = cdr(keys))
	    if (integer(car(keys)) == selector)
	      goto ELSE_CASE;
	}
      sc->value = sc->unspecified;
      pop_stack(sc);
      return(true);
    }
  sc->code = cddr(sc->code);
  if (is_simple(sc->value))
    {
      for (clauses = sc->code; is_pair(clauses); clauses = cdr(clauses))
	{
	  s7_pointer keys = caar(clauses);
	  if (!is_pair(keys))
	    goto ELSE_CASE;
	  do {
	    if (car(keys) == sc->value)
	      goto ELSE_CASE;
	    keys = cdr(keys);
	  } while (is_pair(keys));
	}
      sc->value = sc->unspecified;
      pop_stack(sc);
      return(true);
    }
  for (clauses = sc->code; is_pair(clauses); clauses = cdr(clauses))
    {
      s7_pointer keys = caar(clauses);
      if (!is_pair(keys))
	goto ELSE_CASE;
      for (; is_pair(keys); keys = cdr(keys))
	if (s7_is_eqv(sc, car(keys), sc->value))
	  goto ELSE_CASE;
    }
  sc->value = sc->unspecified; /* this was sc->nil but the spec says case value is unspecified if no clauses match */
  pop_stack(sc);
  return(true);

 ELSE_CASE:
  /* clauses is the entire matching clause, (case 2 ((2) 3)), clauses: (((2) 3)) */
  sc->code = T_Lst(cdar(clauses));
  if (is_null(sc->code))  /* sc->value is already the selector */
    {
      pop_stack(sc);
      return(true);
    }
  if (is_null(cdr(sc->code)))
    {
      sc->code = car(sc->code);
      sc->cur_op = optimize_op(sc->code);
      return(true);
    }
  if (is_undefined_feed_to(sc, car(sc->code)))
    return(false);
  if_pair_set_up_begin_unchecked(sc);
  sc->cur_op = optimize_op(sc->code);
  return(true);
}

void op_case_e_s(s7_scheme *sc)
{
  const s7_pointer selector = sc->value;
  if (is_simple(selector))
    for (s7_pointer clauses = cddr(sc->code); is_pair(clauses); clauses = cdr(clauses))
      if (opt2_any(clauses) == selector)
	{
	  sc->code = opt1_clause(clauses);
	  return;
	}
  sc->code = opt3_any(cdr(sc->code));
}

s7_pointer fx_case_a_e_s_a(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer selector = fx_call(sc, cdr(code));
  if (is_simple(selector))
    for (s7_pointer clauses = cddr(code); is_pair(clauses); clauses = cdr(clauses))
      if (opt2_any(clauses) == selector)
	return(fx_call(sc, cdar(clauses)));
  return(fx_call(sc, opt3_any(cdr(code))));
}

void op_case_g_s(s7_scheme *sc)
{
  const s7_pointer selector = sc->value;
  for (s7_pointer clauses = cddr(sc->code); is_pair(clauses); clauses = cdr(clauses))
    if (s7_is_eqv(sc, opt2_any(clauses), selector))
      {
	sc->code = opt1_clause(clauses);
	return;
      }
  sc->code = opt3_any(cdr(sc->code));
}

s7_pointer fx_case_a_g_s_a(s7_scheme *sc, s7_pointer code) /* split into int/any cases in g_g, via has_integer_keys(sc->code) */
{
  const s7_pointer selector = fx_call(sc, cdr(code));
  for (s7_pointer clauses = cddr(code); is_pair(clauses); clauses = cdr(clauses))
    if (s7_is_eqv(sc, opt2_any(clauses), selector))
      return(fx_call(sc, cdar(clauses)));
  return(fx_call(sc, opt3_any(cdr(code))));
}
