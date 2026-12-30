#include "s7_internal.h"
typedef enum {opt_bad, opt_ok, opt_oops} opt_t;
typedef enum {unsafe_body=0, recur_body, safe_body, very_safe_body} body_t;
typedef bool (safe_sym_t)(s7_scheme *sc, s7_pointer sym, s7_pointer var_list);
#include "s7_op_cond.h"
#include "s7_eval.h"
#include "s7_fx_choose.h"
#include "s7_fx_tree.h"
#include "s7_list_core.h"
#include "s7_safe.h"
#include "s7_error.h"
#include "s7_closure.h"
#include "s7_stacktrace.h"
#include "s7_scheme_let.h"
#include "s7_for_map.h"

extern s7_function *fx_function;
#define stack_top_let(Sc) (Sc->stack_end[-3])
#define stack_top_code(Sc) (Sc->stack_end[-4])
#define stack_top_args(Sc) (Sc->stack_end[-2])
#define stack_top_op(Sc) ((opcode_t)T_Op(Sc->stack_end[-1]))
#define push_stack_no_args(Sc, Op, Code) push_stack(Sc, Op, Sc->unused, Code)
#define push_stack_no_args_direct(Sc, Op) push_stack(Sc, Op, Sc->unused, Sc->code)
#undef stack_protected1
#define stack_protected1(Sc, Op) stack_top_code(Sc)
#undef stack_protected2
#define stack_protected2(Sc, Op) stack_top_args(Sc)
#undef stack_protected3
#define stack_protected3(Sc, Op) stack_top_let(Sc)
#undef set_stack_protected2
#define set_stack_protected2(Sc, Val, Op) stack_top_code(Sc) = (Val)
#undef set_stack_protected3
#define set_stack_protected3(Sc, Val, Op) stack_top_let(Sc) = (Val)

bool fx_cond_value(s7_scheme *sc, s7_pointer args);









/* PROTOS_INSERT_HERE */

bool op_cond_unchecked(s7_scheme *sc)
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

bool op_cond_simple(s7_scheme *sc)     /* no => */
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

bool op_cond_simple_o(s7_scheme *sc)  /* no =>, no null or multiform consequent */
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

bool op_cond1(s7_scheme *sc)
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

bool op_cond1_simple(s7_scheme *sc)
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

bool op_cond1_simple_o(s7_scheme *sc)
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

bool op_cond_na_np(s7_scheme *sc)  /* all tests are fxable, results may be a mixture, no =>, no missing results */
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

bool op_cond_na_np_1(s7_scheme *sc)  /* continuing to handle a multi-statement result from cond_na_np */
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

bool inline_op_cond_na_np_o(s7_scheme *sc)  /* all tests are fxable, results may be a mixture, no =>, no missing results, all result one expr */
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

bool op_cond_na_2e(s7_scheme *sc)
{
  s7_pointer args = cdr(sc->code);
  return(fx_cond_value(sc, (is_true(sc, fx_call(sc, car(args)))) ? cdar(args) : cdadr(args)));
}

bool op_cond_na_3e(s7_scheme *sc)
{
  s7_pointer args = cdr(sc->code);
  if (is_true(sc, fx_call(sc, car(args))))
    return(fx_cond_value(sc, cdar(args)));
  args = cdr(args);
  return(fx_cond_value(sc, (is_true(sc, fx_call(sc, car(args)))) ? cdar(args) : cdadr(args)));
}

bool op_cond_feed(s7_scheme *sc)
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

void op_cond_feed_1(s7_scheme *sc)
{
  if ((S7_DEBUGGING) && (is_multiple_value(sc->value))) fprintf(stderr, "%s %s unexpected mv\n", __func__, display(sc->value));
  set_curlet(sc, inline_make_let_with_slot(sc, sc->curlet, caadr(opt2_lambda(sc->code)), sc->value));
  sc->code = caddr(opt2_lambda(sc->code));
}
