/* Inline translation-unit fragment: s7_inline_equal_hooks.h (moved verbatim from src/s7.c).
 * Included at original position; single translation unit and symbol linkage preserved. */
#line 3471
#line 3540 "s7.c"
s7_pointer g_restore_setter(s7_scheme *sc, s7_pointer args) {closure_set_setter(caar(args), cadar(args)); return(cadar(args));}
/* see dynamic_unwind below -- it passes us list_2(sc, stack_args, sc->value) so we ignore cadr(args) */


/* -------------------------------- set-setter -------------------------------- */

/* (let () (define xxx 23) (define (hix) (set! xxx 24)) (hix) (set! (setter 'xxx) (lambda (sym val) (format *stderr* "val: ~A~%" val) val)) (hix))
 *    which does not call the setter presumably because the set! has been optimized to ignore it -- set the setter before use!
 */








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


#if WITH_HISTORY
s7_pointer history_cons(s7_scheme *sc, s7_pointer code, s7_pointer args)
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


/* -------------------------------- exit emergency-exit -------------------------------- */

#ifndef EXIT_SUCCESS
  #define EXIT_SUCCESS 0
  #define EXIT_FAILURE 1
#endif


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


/* -------------------------------- optimizer stuff -------------------------------- */
/* There is a problem with cache misses:  a bigger cache reduces one test from 24 seconds to 17 (cachegrind agrees).
 *   But how to optimize s7 for cache hits?  The culprits are eval and gc.  Looking at the numbers,
 *   I think the least affected tests are able to use opt_info optimization which makes everything local?
 */

#include "s7_if_part_006.h"
#line 3414 "s7.c"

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
