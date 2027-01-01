/* s7_init.c - s7_init, s7_free and REPL

 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "s7_internal.h"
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
#include "s7_init.h"
#if S7_DEBUGGING
extern bool t_ext_p[NUM_TYPES], t_exs_p[NUM_TYPES];
#endif
#if !MS_WINDOWS
extern pthread_mutex_t init_lock;
#endif
#include "s7_starlet.h"
s7_pointer new_symbol(s7_scheme *sc, const char *name, s7_int len, s7_uint hash, uint32_t location);
s7_pointer set_clist_2(s7_scheme *sc, s7_pointer x1, s7_pointer x2);
const char *type_name_from_type(int32_t typ, article_t article);
s7_pointer make_vector_1(s7_scheme *sc, s7_int len, bool filled, uint8_t typ);
void add_saved_pointer(s7_scheme *sc, void *p);
void init_block_lists(s7_scheme *sc);
void init_equals(void);
void init_length_functions(void);
static void init_types(void);
gc_list_t *call_c_object_frees(s7_scheme *sc);
void init_mark_functions(void);
void init_hash_maps(void);
void init_pows(void);
void init_int_limits(void);
void init_small_ints(void);
void init_uppers(void);
void init_chars(void);
void init_strings(void);
void init_fx_function(void);
void init_catchers(void);
void init_leven(void);
void init_gc_caches(s7_scheme *sc);
s7_pointer make_unique(s7_scheme *sc, const char *name, s7_uint typ);
s7_pointer semipermanent_cons(s7_scheme *sc, s7_pointer a, s7_pointer b, s7_uint type);
s7_pointer semipermanent_list(s7_scheme *sc, s7_int len);
void initialize_op_stack(s7_scheme *sc);
void initialize_recur_stack(s7_scheme *sc);
Vectorized void t_vector_fill(s7_pointer vec, s7_pointer obj);
vdims_t *make_wrap_only(s7_scheme *sc);
s7_cell *s7i_alloc_pointer_for_init(s7_scheme *sc);
s7_pointer s7i_new_symbol_libc(s7_scheme *sc);
void add_semipermanent_let_or_slot(s7_scheme *sc, s7_pointer obj);
void init_wrappers(s7_scheme *sc);
void init_standard_ports(s7_scheme *sc);
void init_rootlet(s7_scheme *sc);
void init_open_input_function_choices(s7_scheme *sc);
void init_choosers(s7_scheme *sc);
static void init_typers(s7_scheme *sc);
void init_opt_functions(s7_scheme *sc);
static void init_signatures(s7_scheme *sc);

void gc_list_free(gc_list_t *g);
void big_block_free(s7_scheme *sc, block_t *block);
s7_scheme *s7i_get_cur_sc(void);
void s7i_set_cur_sc(s7_scheme *sc);
void s7i_save_cur_sc(void);
void s7i_restore_cur_sc(void);
void s7i_set_original_cur_sc(s7_scheme *sc);
s7_pointer t_vector_getter(s7_scheme *sc, s7_pointer vec, s7_int loc);
s7_pointer t_vector_setter(s7_scheme *sc, s7_pointer vec, s7_int loc, s7_pointer val);

bool s7i_is_bignum_object(s7_scheme *sc, s7_pointer obj)
{
  s7_pointer tag;
  if ((!sc->bignum_enabled) || (!sc->bignum_type_symbol) ||
      (!is_let(obj)) || (!is_not_slot_end(let_slots(obj))))
    return(false);
  tag = slot_value(let_slots(obj));
  if (is_pair(sc->bignum_type_symbol))
    {
      s7_pointer p;
      for (p = sc->bignum_type_symbol; is_pair(p); p = cdr(p))
        if (car(p) == tag)
          return(true);
      return(false);
    }
  return(tag == sc->bignum_type_symbol);
}

void s7_set_bignum_enabled(s7_scheme *sc, bool enabled)
{
  sc->bignum_enabled = enabled;
}

bool s7_is_bignum_enabled(s7_scheme *sc)
{
  return sc->bignum_enabled;
}

s7_pointer g_set_bignum_hooks(s7_scheme *sc, s7_pointer args)
{
  s7_pointer type_sym = car(args);
  s7_pointer from_str = cadr(args);
  s7_pointer write_fn = caddr(args);
  if (is_symbol(type_sym) || is_pair(type_sym))
    {
      s7_gc_protect(sc, type_sym);
      sc->bignum_type_symbol = type_sym;
    }
  if (is_procedure(from_str))
    {
      s7_gc_protect(sc, from_str);
      sc->bignum_from_string_fn = from_str;
    }
  if (is_procedure(write_fn))
    {
      s7_gc_protect(sc, write_fn);
      sc->bignum_write_fn = write_fn;
    }
  return(sc->T);
}

s7_pointer g_is_bignum_enabled(s7_scheme *sc, s7_pointer args)
{
  (void)args;
  return(sc->bignum_enabled ? sc->T : sc->F);
}

s7_scheme *s7_init(void)
{
  s7_scheme *sc;
  static bool already_inited = false;

#if !MS_WINDOWS
  setlocale(LC_NUMERIC, "C"); /* use decimal point in floats */
  pthread_mutex_lock(&init_lock);
#endif

  if (!already_inited)
    {
      init_types();
      init_ctables();
      init_mark_functions();
      init_display_functions();
      init_length_functions();
      init_equals();
      init_hash_maps();
      init_pows();
      init_int_limits();
      init_small_ints();
      init_uppers();
      init_scheme_char_tables();
      init_chars();
      init_strings();
      init_fx_function();
      init_catchers();
      init_starlet_immutable_field();
      init_leven();
      already_inited = true;
    }
#if S7_DEBUGGING
  init_never_unheaped();
#endif
#if !MS_WINDOWS
  pthread_mutex_unlock(&init_lock);
#endif
  sc = (s7_scheme *)Calloc(1, sizeof(s7_scheme)); /* not malloc! */
  s7_lookup_memo_init(sc);
#if S7_DEBUGGING || ((DISABLE_FILE_OUTPUT || POINTER_32) && (!WITH_GCC))
#if S7_DEBUGGING || ((DISABLE_FILE_OUTPUT || POINTER_32) && (!WITH_GCC))
  if (!s7i_get_cur_sc()) s7i_set_original_cur_sc(sc);
#endif
#if S7_DEBUGGING || ((DISABLE_FILE_OUTPUT || POINTER_32) && (!WITH_GCC))
  s7i_set_cur_sc(sc);
#endif
#endif
  sc->overall_start_time = my_clock();
  sc->gc_off = true;                              /* sc->args and so on are not set yet, so a gc during init -> segfault */
  sc->gc_in_progress = false;
  sc->gc_stats = 0;

  sc->saved_pointers = (void **)Malloc(INITIAL_SAVED_POINTERS_SIZE * sizeof(void *));
  sc->saved_pointers_loc = 0;
  sc->saved_pointers_size = INITIAL_SAVED_POINTERS_SIZE;

  init_gc_caches(sc);
  sc->semipermanent_cells = 0;
  sc->alloc_pointer_k = ALLOC_POINTER_SIZE;
  sc->alloc_pointer_cells = NULL;
  sc->alloc_big_pointer_k = ALLOC_BIG_POINTER_SIZE;
  sc->alloc_big_pointer_cells = NULL;
  sc->alloc_function_k = ALLOC_FUNCTION_SIZE;
  sc->alloc_function_cells = NULL;
  sc->alloc_symbol_k = ALLOC_SYMBOL_SIZE;
  sc->alloc_symbol_cells = NULL;
  sc->num_to_str_size = -1;
  sc->num_to_str = NULL;
  init_block_lists(sc);
  sc->alloc_string_k = ALLOC_STRING_SIZE;
  sc->alloc_string_cells = NULL;
  sc->alloc_opt_func_cells = NULL;
  sc->alloc_opt_func_k = ALLOC_FUNCTION_SIZE;
  sc->longjmp_ok = false;
  sc->setjmp_loc = no_set_jump;
  sc->max_vector_length = (1LL << 32);
  sc->max_string_length = 1073741824; /* 1 << 30 */
  sc->max_list_length = 1073741824;
  sc->max_vector_dimensions = 512;
  sc->strbuf_size = INITIAL_STRBUF_SIZE;
  sc->strbuf = (char *)Calloc(sc->strbuf_size, 1);
  sc->print_width = sc->max_string_length;
  sc->short_print = false;
  sc->in_with_let = false;
  sc->do_body_p = NULL;
  sc->object_out_locked = false;
  sc->has_openlets = true;
  sc->is_expanding = true;
  sc->accept_all_keyword_arguments = false;
  sc->muffle_warnings = false;
  sc->symbol_quote = false;
  sc->bignum_enabled = false;
  sc->bignum_from_string_fn = NULL;
  sc->bignum_write_fn = NULL;
  sc->bignum_type_symbol = NULL;
  sc->initial_string_port_length = 128;
  sc->format_depth = -1;
  sc->singletons = (s7_pointer *)Calloc(256, sizeof(s7_pointer));
  add_saved_pointer(sc, sc->singletons);
  sc->read_line_buf = NULL;
  sc->read_line_buf_size = 0;
  sc->stop_at_error = true;
  sc->reset_error_hook = false;
  sc->current_distance = (int32_t **)malloc((LEVEN_MAX_LEN + 1) * sizeof(int32_t *));
  for (int32_t i = 0; i <= LEVEN_MAX_LEN; i++)
    sc->current_distance[i] = (int32_t *)malloc((LEVEN_MAX_LEN + 1) * sizeof(int32_t));

  sc->nil =         make_unique(sc, "()",             T_NIL);
  sc->unused =      make_unique(sc, "#<unused>",      T_UNUSED);
  sc->T =           make_unique(sc, "#t",             T_BOOLEAN);
  sc->F =           make_unique(sc, "#f",             T_BOOLEAN);
  sc->undefined =   make_unique(sc, "#<undefined>",   T_UNDEFINED);
  sc->unspecified = make_unique(sc, "#<unspecified>", T_UNSPECIFIED);
  sc->no_value =    make_unique(sc, (SHOW_EVAL_OPS || S7_DEBUGGING) ? "#<no-value>" : "#<unspecified>", T_UNSPECIFIED);

  unique_car(sc->nil) = sc->unspecified; /* see op_if1 */
  unique_cdr(sc->nil) = sc->unspecified;
  unique_cdr(sc->unspecified) = sc->unspecified;

  sc->t1_1 = semipermanent_cons(sc, sc->unused, sc->nil,  T_PAIR | T_IMMUTABLE);
  sc->t2_2 = semipermanent_cons(sc, sc->unused, sc->nil,  T_PAIR | T_IMMUTABLE);
  sc->t2_1 = semipermanent_cons(sc, sc->unused, sc->t2_2, T_PAIR | T_IMMUTABLE);
  sc->t3_3 = semipermanent_cons(sc, sc->unused, sc->nil,  T_PAIR | T_IMMUTABLE);
  sc->t3_2 = semipermanent_cons(sc, sc->unused, sc->t3_3, T_PAIR | T_IMMUTABLE);
  sc->t3_1 = semipermanent_cons(sc, sc->unused, sc->t3_2, T_PAIR | T_IMMUTABLE);
  sc->t4_1 = semipermanent_cons(sc, sc->unused, sc->t3_1, T_PAIR | T_IMMUTABLE);
  sc->u1_1 = semipermanent_cons(sc, sc->unused, sc->nil,  T_PAIR | T_IMMUTABLE); /* ulist */

  sc->safe_lists[0] = sc->nil;
  for (int32_t i = 1; i < NUM_SAFE_PRELISTS; i++)
    sc->safe_lists[i] = semipermanent_list(sc, i);
  for (int32_t i = NUM_SAFE_PRELISTS; i < NUM_SAFE_LISTS; i++)
    sc->safe_lists[i] = sc->nil;
  sc->current_safe_list = 0;
#if S7_DEBUGGING
  local_memset((void *)(sc->safe_list_uses), 0, NUM_SAFE_LISTS);
#endif

  sc->input_port_stack_size = INPUT_PORT_STACK_INITIAL_SIZE;
  sc->input_port_stack = (s7_pointer *)Malloc(sc->input_port_stack_size * sizeof(s7_pointer));
  sc->input_port_stack_loc = 0;

  sc->code = sc->nil;
#if WITH_HISTORY
  sc->eval_history1 = semipermanent_list(sc, DEFAULT_HISTORY_SIZE);
  sc->eval_history2 = semipermanent_list(sc, DEFAULT_HISTORY_SIZE);
  sc->history_pairs = semipermanent_list(sc, DEFAULT_HISTORY_SIZE);
  sc->history_sink = semipermanent_list(sc, 1);
  set_cdr_unchecked(sc->history_sink, sc->history_sink);
  {
    s7_pointer p1, p2, p3;
    for (p3 = sc->history_pairs; is_pair(cdr(p3)); p3 = cdr(p3)) set_car(p3, semipermanent_list(sc, 1));
    set_car(p3, semipermanent_list(sc, 1));
    set_cdr_unchecked(p3, sc->history_pairs);
    for (p1 = sc->eval_history1, p2 = sc->eval_history2; is_pair(cdr(p1)); p1 = cdr(p1), p2 = cdr(p2));
    set_cdr_unchecked(p1, sc->eval_history1);
    set_cdr_unchecked(p2, sc->eval_history2);
    sc->cur_code = sc->eval_history1;
    sc->using_history1 = true;
    sc->old_cur_code = sc->cur_code;
  }
#else
  sc->cur_code = sc->F;
#endif
  sc->args = sc->nil;
  sc->value = sc->nil;
  sc->v = sc->unused;
  sc->w = sc->unused;
  sc->x = sc->unused;
  sc->y = sc->unused;
  sc->z = sc->unused;
  sc->temp1 = sc->unused;
  sc->temp2 = sc->unused;
  sc->temp3 = sc->unused;
  sc->temp4 = sc->unused;
  sc->temp5 = sc->unused;
  sc->temp6 = sc->unused;
  sc->temp7 = sc->unused;
  sc->temp8 = sc->unused;
  sc->temp9 = sc->unused;
  sc->rec_p1 = sc->unused;
  sc->rec_p2 = sc->unused;
  sc->read_dims = int_zero;

  sc->begin_hook = NULL;
  sc->autoload_table = sc->nil;
  sc->autoload_names = NULL;
  sc->autoload_names_sizes = NULL;
  sc->autoloaded_already = NULL;
  sc->autoload_names_loc = 0;
#if DISABLE_AUTOLOAD /* might not be defined, so we can't play games */
  sc->is_autoloading = false;
#else
  sc->is_autoloading = true;
#endif
  sc->max_show_stack_frames = 20;

  sc->heap_size = (INITIAL_HEAP_SIZE > 0) ? INITIAL_HEAP_SIZE : 64000;
  if ((sc->heap_size % 32) != 0)
    sc->heap_size = 32 * (s7_int)ceil((double)(sc->heap_size) / 32.0);
  sc->heap = (s7_pointer *)Malloc(sc->heap_size * sizeof(s7_pointer));
  sc->free_heap = (s7_cell **)Malloc(sc->heap_size * sizeof(s7_cell *));
  sc->free_heap_top = (s7_cell **)(sc->free_heap + sc->heap_size);
  sc->free_heap_trigger = (s7_cell **)(sc->free_heap + GC_TRIGGER_SIZE);
  sc->previous_free_heap_top = sc->free_heap_top;
  {
    s7_cell *cells = (s7_cell *)Malloc(sc->heap_size * sizeof(s7_cell)); /* was calloc 14-Apr-22 */
    add_saved_pointer(sc, (void *)cells);
    for (int32_t i = 0; i < sc->heap_size; i++)       /* LOOP_4 here is slower! */
      {
	sc->heap[i] = &cells[i];
 	sc->free_heap[i] = sc->heap[i];
#if S7_DEBUGGING
	sc->heap[i]->debugger_bits = 0; sc->heap[i]->gc_line = 0; sc->heap[i]->gc_func = NULL; sc->heap[i]->uses = 0;
#endif
	clear_type(sc->heap[i]);              /* type(sc->heap[i]) = T_FREE */
	i++;
	sc->heap[i] = &cells[i];
 	sc->free_heap[i] = sc->heap[i];
#if S7_DEBUGGING
	sc->heap[i]->debugger_bits = 0; sc->heap[i]->gc_line = 0; sc->heap[i]->gc_func = NULL; sc->heap[i]->uses = 0;
#endif
	clear_type(sc->heap[i]);
     }
    /* memcpy((void *)(sc->free_heap), (const void *)(sc->heap), sizeof(s7_pointer) * sc->heap_size); */
    /*   weird that this memcpy (without the equivalent sets above) is much slower */
    sc->heap_blocks = (heap_block_t *)Malloc(sizeof(heap_block_t));
    sc->heap_blocks->start = (intptr_t)cells;
    sc->heap_blocks->end = (intptr_t)cells + (sc->heap_size * sizeof(s7_cell));
    sc->heap_blocks->offset = 0;
    sc->heap_blocks->next = NULL;
  }
  sc->gc_temps_size = (GC_TEMPS_SIZE > 0) ? GC_TEMPS_SIZE : 256;
  sc->gc_resize_heap_fraction = GC_RESIZE_HEAP_FRACTION;
  sc->gc_resize_heap_by_4_fraction = GC_RESIZE_HEAP_BY_4_FRACTION;
  sc->max_heap_size = (1LL << 45);
  sc->gc_calls = 0;
  sc->gc_true_calls = 0;
  sc->gc_total_time = 0;
  sc->gc_true_total_time = 0;
  sc->gc_mark_time = 0;
  sc->gc_sweep_time = 0;
  sc->gc_mark_start = 0;
  /* unvectorize free-heap?  t_free obj nxt -> next in list, free_heap_top|length; get free: obj=free_heap_top; top=nxt; len--
   *   push: cur->nxt=top, top=cur len++; trigger when len<trigger; can still do batch alloc/free setting len at end;
   *   how to gc sweep tmps -- seems to require a back pointer (2-way list) but there's no room; no need to realloc when heap grows, but do
   *   need to place new cells on the free list; no malloc needed, but we need to make the initial list; saves 1/8 of heap-related space.
   *   maybe a circular list (vector?) for tmps
   */

  sc->max_string_port_length = (1LL << 45);
  sc->output_file_port_length = OUTPUT_FILE_PORT_LENGTH;
  {
    s7_int size = (INITIAL_PROTECTED_OBJECTS_SIZE > 0) ? INITIAL_PROTECTED_OBJECTS_SIZE : 2;
    /* this has to precede s7_make_* allocations, need to protect against 0 here else segfault in g_multivector->gc_protect_2 */
    sc->protected_setters_size = size;
    sc->protected_setters_loc = 0;
    sc->protected_setters = make_vector_1(sc, size, FILLED, T_VECTOR);
    sc->protected_setter_symbols = make_vector_1(sc, size, FILLED, T_VECTOR);

    sc->protected_objects_size = size;
    sc->protected_objects_free_list = (s7_int *)Malloc(size * sizeof(s7_int));
    sc->protected_objects_free_list_loc = size - 1;
    sc->protected_objects = make_vector_1(sc, size, FILLED, T_VECTOR);
    for (int32_t i = 0; i < size; i++)
      {
	vector_element(sc->protected_objects, i) = sc->unused;
	vector_element(sc->protected_setters, i) = sc->unused;
	vector_element(sc->protected_setter_symbols, i) = sc->unused;
	sc->protected_objects_free_list[i] = i;
      }}

  sc->stack = make_vector_1(sc, INITIAL_STACK_SIZE, FILLED, T_VECTOR);
  /* if not_filled, segfault in gc_mark in mark_stack_1 after size check? probably unfilled OP_BARRIER etc? */
  sc->stack_start = vector_elements(sc->stack); /* stack type set below */
  sc->stack_end = sc->stack_start;
  if (STACK_RESIZE_TRIGGER <= (INITIAL_STACK_SIZE / 2))
    sc->stack_size = INITIAL_STACK_SIZE;
  else sc->stack_size = STACK_RESIZE_TRIGGER * 2;
  sc->stack_resize_trigger = (s7_pointer *)(sc->stack_start + (INITIAL_STACK_SIZE - STACK_RESIZE_TRIGGER));
  set_full_type(sc->stack, T_STACK);
  sc->max_stack_size = (1 << 30);
  stack_clear_flags(sc->stack);
  initialize_op_stack(sc);
  initialize_recur_stack(sc);

  /* keep the symbol table out of the heap */
  sc->symbol_table = (s7_pointer)Malloc(sizeof(s7_cell)); /* was calloc 14-Apr-22 */
  full_type(sc->symbol_table) = T_VECTOR | T_UNHEAP | T_SYMBOL_TABLE;
  vector_length(sc->symbol_table) = SYMBOL_TABLE_SIZE;
  vector_elements(sc->symbol_table) = (s7_pointer *)Malloc(SYMBOL_TABLE_SIZE * sizeof(s7_pointer));
  vector_getter(sc->symbol_table) = t_vector_getter;
  vector_setter(sc->symbol_table) = t_vector_setter;
  t_vector_fill(sc->symbol_table, sc->nil);

  { /* sc->opts */
    opt_info *os = (opt_info *)Malloc(OPTS_SIZE * sizeof(opt_info)); /* was calloc, 17-Oct-21 */
    add_saved_pointer(sc, os);
    for (int32_t i = 0; i < OPTS_SIZE; i++)
      {
	opt_info *o = &os[i];
	sc->opts[i] = o;
	o->sc = sc;
      }}

  for (int32_t i = 0; i < NUM_TYPES; i++)
    sc->type_names[i] = s7_make_semipermanent_string(sc, (const char *)type_name_from_type(i, indefinite_article));

#if WITH_MULTITHREAD_CHECKS
  sc->lock_count = 0;
  {
    pthread_mutexattr_t attr;
    pthread_mutexattr_init(&attr);
    pthread_mutexattr_settype(&attr, PTHREAD_MUTEX_RECURSIVE);
    pthread_mutex_init(&sc->lock, &attr);
  }
#endif

  sc->c_object_types = NULL;
  sc->c_object_types_size = 0;
  sc->num_c_object_types = 0;
  sc->typnam = NULL;
  sc->typnam_len = 0;
  sc->default_rationalize_error = 1.0e-12;
  sc->hash_table_float_epsilon = 1.0e-12;
  sc->equivalent_float_epsilon = 1.0e-15;
  sc->float_format_precision = WRITE_REAL_PRECISION;
  sc->number_separator = '\0';
  sc->default_hash_table_length = 8;
  sc->iterator_at_end_value = eof_object;
  sc->scheme_version = make_symbol(sc, "s7", 2);
  sc->gensym_counter = 0;
  sc->capture_let_counter = 0;
  sc->f_class = 0;
  sc->add_class = 0;
  sc->num_eq_class = 0;
  sc->let_number = 0;
  sc->format_column = 0;
  sc->format_ports = NULL;
  sc->file_names = NULL;
  sc->file_names_size = 0;
  sc->file_names_top = -1;
  sc->s7_call_line = 0;
  sc->s7_call_file = NULL;
  sc->s7_call_name = NULL;
  sc->safety = no_safety;
  sc->debug = 0;
  sc->profile = 0;
  sc->profile_position = 0;
  sc->debug_or_profile = false;
  sc->profiling_gensyms = false;
  sc->profile_data = NULL;
  sc->profile_prefix = sc->F;
  sc->print_length = DEFAULT_PRINT_LENGTH;
  sc->history_size = DEFAULT_HISTORY_SIZE;
  sc->true_history_size = DEFAULT_HISTORY_SIZE;
  sc->baffle_ctr = 0;
  sc->map_call_ctr = 0;
  sc->big_symbol_tag = 0;
  sc->small_symbol_tag = 1;
#if S7_DEBUGGING
  sc->big_symbol_set_state = set_ignore;
  sc->small_symbol_set_state = set_ignore;
  sc->y_line = 0;
  sc->v_line = 0;
  sc->c_functions_allocated = 0;
#endif
  sc->symbol_printer = sc->F;
  sc->class_name_symbol = make_symbol(sc, "class-name", 10);
  sc->name_symbol = make_symbol(sc, "name", 4);
  sc->trace_in_symbol = make_symbol(sc, "trace-in", 8);
  sc->size_symbol = make_symbol(sc, "size", 4);
  sc->is_mutable_symbol = make_symbol(sc, "mutable?", 8);
  sc->file__symbol = make_symbol(sc, "FILE*", 5);
  sc->circle_info = make_shared_info(sc);
  sc->fdats = (format_data_t **)Malloc(8 * sizeof(format_data_t *));
  sc->num_fdats = 8;
  for (int32_t k = 0; k < 8; k++) sc->fdats[k] = make_fdat(sc);
  sc->mlist_1 = semipermanent_list(sc, 1);
  sc->mlist_2 = semipermanent_list(sc, 2);
  sc->plist_1 = semipermanent_list(sc, 1);
  sc->plist_2 = semipermanent_list(sc, 2);
  sc->plist_2_2 = cdr(sc->plist_2);
  sc->plist_3 = semipermanent_list(sc, 3);
  sc->plist_4 = semipermanent_cons(sc, sc->unused, sc->plist_3, T_PAIR | T_IMMUTABLE);
  sc->qlist_2 = semipermanent_list(sc, 2);
  sc->qlist_3 = semipermanent_cons(sc, sc->unused, sc->qlist_2, T_PAIR | T_IMMUTABLE);
  sc->clist_1 = semipermanent_list(sc, 1);
  sc->clist_2 = semipermanent_list(sc, 2);
  sc->dlist_1 = semipermanent_list(sc, 1);
  sc->elist_1 = semipermanent_cons(sc, sc->unused, sc->nil, T_PAIR | T_IMMUTABLE | T_IS_ELIST);
  sc->elist_2 = semipermanent_list(sc, 2); set_is_elist(sc->elist_2);
  sc->elist_3 = semipermanent_list(sc, 3); set_is_elist(sc->elist_3);
  sc->elist_4 = semipermanent_cons(sc, sc->unused, sc->elist_3, T_PAIR | T_IMMUTABLE | T_IS_ELIST);
  sc->elist_5 = semipermanent_cons(sc, sc->unused, sc->elist_4, T_PAIR | T_IMMUTABLE | T_IS_ELIST);
  sc->elist_6 = semipermanent_cons(sc, sc->unused, sc->elist_5, T_PAIR | T_IMMUTABLE | T_IS_ELIST);
  sc->elist_7 = semipermanent_cons(sc, sc->unused, sc->elist_6, T_PAIR | T_IMMUTABLE | T_IS_ELIST);
  sc->undefined_identifier_warnings = false;
  sc->undefined_constant_warnings = false;
  sc->wrap_only = make_wrap_only(sc);
  sc->unentry = (hash_entry_t *)Malloc(sizeof(hash_entry_t));
  hash_entry_set_value(sc->unentry, sc->F);
  sc->begin_op = OP_BEGIN_NO_HOOK;
  /* we used to laboriously set various other fields to null, but the calloc takes care of that */
  sc->tree_pointers = NULL;
  sc->tree_pointers_size = 0;
  sc->tree_pointers_top = 0;
  sc->objstr_max_len = S7_INT64_MAX;
  sc->temp_error_hook = sc->nil;
  sc->anon_symbol = make_symbol(sc, "anonymous-lambda", 16);

  sc->s7_symbol =   make_symbol(sc, "s7", 2);
  sc->r5rs_symbol = make_symbol(sc, "r5rs", 4);
  sc->r7rs_symbol = make_symbol(sc, "r7rs", 4);

  sc->rootlet = s7i_alloc_pointer_for_init(sc);
  set_full_type(sc->rootlet, T_LET | T_SAFE_PROCEDURE | T_UNHEAP);
  let_set_id(sc->rootlet, -1);
  let_set_outlet(sc->rootlet, NULL);
  let_set_slots(sc->rootlet, slot_end);
  add_semipermanent_let_or_slot(sc, sc->rootlet);
  sc->rootlet_slots = slot_end;
  set_curlet(sc, sc->rootlet);
  sc->shadow_rootlet = sc->rootlet;
  sc->unlet_entries = NULL;

  init_wrappers(sc);
  init_standard_ports(sc);
  init_rootlet(sc);
  init_open_input_function_choices(sc);

  {
    s7_pointer rs;
    new_cell(sc, rs, T_RANDOM_STATE);       /* s7_set_default_random_state might set sc->default_random_state, so this shouldn't be permanent */
    sc->default_random_state = rs;
    random_seed(rs) = (uint64_t)my_clock(); /* used to be time(NULL), but that means separate threads can get the same random number sequence */
    random_carry(rs) = 1675393560;
  }

  sc->pi_symbol = s7_define_constant(sc, "pi", real_pi);

  for (int32_t i = 0; i < 10; i++) sc->singletons[(uint8_t)'0' + i] = small_int(i);
  sc->singletons[(uint8_t)'+'] = sc->add_symbol;
  sc->singletons[(uint8_t)'-'] = sc->subtract_symbol;
  sc->singletons[(uint8_t)'*'] = sc->multiply_symbol;
  sc->singletons[(uint8_t)'/'] = sc->divide_symbol;
  sc->singletons[(uint8_t)'<'] = sc->lt_symbol;
  sc->singletons[(uint8_t)'>'] = sc->gt_symbol;
  sc->singletons[(uint8_t)'='] = sc->num_eq_symbol;

  init_choosers(sc);
  init_typers(sc);
  init_opt_functions(sc);
#if S7_DEBUGGING
  init_tc_rec(sc);
#endif
  s7_set_history_enabled(sc, false); /* see below */
  init_signatures(sc);      /* depends on procedure symbols */
  sc->starlet = make_starlet(sc);
  s7_set_history_enabled(sc, true);

  s7_eval_c_string(sc, "(define make-hook                                                                 \n\
                          (let ((+documentation+ \"(make-hook . pars) returns a new hook (a function) that passes that hook to each function in its function list.\")) \n\
                            (lambda hook-args                                                             \n\
                              (let ((body ()))   ; list of functions                                      \n\
                                (apply lambda* hook-args                                                  \n\
                                  '((let ((result #<unspecified>))                                        \n\
                                      (let ((hook (openlet (sublet (curlet) 'let-ref-fallback #<undefined>)))) \n\
                                        (for-each (lambda (func) (func hook)) body)                       \n\
                                        result))))))))");
  /* (procedure-source (make-hook 'x 'y)): (lambda* (x y) (let ((result #<unspecified>)) ... result)), see stuff.scm for commentary
   * '((when (pair? body) ...) at start might be a good idea -- depends on how often an empty hook is called
   * moving make-hook to C (see tmphook) was a lot of code and did not save anything at start-up (20/1750 in callgrind, ca 1%)
   */

  /* -------- *unbound-variable-hook* -------- */
  sc->unbound_variable_hook = s7_eval_c_string(sc, "(make-hook 'variable)");
  s7_define_constant_with_documentation(sc, "*unbound-variable-hook*", sc->unbound_variable_hook,
					"*unbound-variable-hook* functions are called when an unbound variable is encountered, passed (hook 'variable).");

  /* -------- *missing-close-paren-hook* -------- */
  sc->missing_close_paren_hook = s7_eval_c_string(sc, "(make-hook)");
  s7_define_constant_with_documentation(sc, "*missing-close-paren-hook*", sc->missing_close_paren_hook,
					"*missing-close-paren-hook* functions are called when the reader thinks a close paren is missing");

  /* -------- *error-hook* -------- */
  sc->error_hook = s7_eval_c_string(sc, "(make-hook 'type 'data)");
  s7_define_constant_with_documentation(sc, "*error-hook*", sc->error_hook,
					"*error-hook* functions are called in the error handler, passed (hook 'type) and (hook 'data).");

  /* -------- *load-hook* -------- */
  sc->load_hook = s7_eval_c_string(sc, "(make-hook 'name)");
  s7_define_constant_with_documentation(sc, "*load-hook*", sc->load_hook,
					"*load-hook* functions are invoked by load, passing the to-be-loaded filename as (hook 'name)");

  /* -------- *autoload-hook* -------- */
  sc->autoload_hook = s7_eval_c_string(sc, "(make-hook 'name 'file)");
  s7_define_constant_with_documentation(sc, "*autoload-hook*", sc->autoload_hook,
					"*autoload-hook* functions are invoked by autoload, passing the to-be-autoloaded filename as (hook 'name) and (hook 'file))");

  /* -------- *read-error-hook* -------- */
  sc->read_error_hook = s7_eval_c_string(sc, "(make-hook 'type 'data)");
  s7_define_constant_with_documentation(sc, "*read-error-hook*", sc->read_error_hook,
					"*read-error-hook* functions are called by the reader if it is unhappy, passing the current program string as (hook 'data).");

  /* -------- *rootlet-redefinition-hook* -------- */
  sc->rootlet_redefinition_hook = s7_eval_c_string(sc, "(make-hook 'name 'value)");
  s7_define_constant_with_documentation(sc, "*rootlet-redefinition-hook*", sc->rootlet_redefinition_hook,
					"*rootlet-redefinition-hook* functions are called when a top-level variable's value is changed, (hook 'name 'value).");

  /* -------- *exit-hook* -------- */
  sc->exit_hook = s7_eval_c_string(sc, "(make-hook 'code)");
  s7_define_constant_with_documentation(sc, "*exit-hook*", sc->exit_hook,
					"*exit-hook* functions are called when exit is invoked, passed the exit code as (hook 'code).");

  sc->temp_error_hook = s7_eval_c_string(sc, "(make-hook 'type 'data)");
  /* internal; this is holding error-hook functions during an evaluation where error-hook is temporarily nil -- do we actually need a hook for this? */

#if !WITH_PURE_S7
  {
    s7_pointer rs = s7_define_variable(sc, "make-rectangular", global_value(sc->complex_symbol));
    set_initial_value(rs, initial_value(sc->complex_symbol)); /* for #_make-rectangular */
  }

  s7_eval_c_string(sc, "(define (call-with-values producer consumer) (apply consumer (list (producer))))");
  /* (consumer (producer)) will work in any "normal" context.  If consumer is syntax and then subsequently not syntax, there is confusion */

  s7_eval_c_string(sc, "(define-macro (multiple-value-bind vars expression . body) (list (cons 'lambda (cons vars body)) expression))");

  /* call-with-values, make-hook and multiple-value-bind can't set the initial_value to the global_value
   *   so that #_... can be used because the global_value is not semipermanent, but could it be made so? (via remove_from_heap?)
   *   or set it anyway, and assume user won't set! the global value causing the initial-value to be GC'd
   */
#endif

#if S7_DEBUGGING
  s7_define_function(sc, "report-missed-calls", g_report_missed_calls, 0, 0, false, NULL); /* tc/recur tests in s7test.scm */
  if (strcmp(op_names[HOP_SAFE_C_PP], "h_safe_c_pp") != 0) fprintf(stderr, "c op_name: %s\n", op_names[HOP_SAFE_C_PP]);
  if (strcmp(op_names[OP_SET_WITH_LET_2], "set_with_let_2") != 0) fprintf(stderr, "set op_name: %s\n", op_names[OP_SET_WITH_LET_2]);
  if (NUM_OPS != 913) fprintf(stderr, "size: cell: %d, block: %d, max op: %d, opt: %d\n", (int)sizeof(s7_cell), (int)sizeof(block_t), NUM_OPS, (int)sizeof(opt_info));
  /* cell size: 48, 120 if debugging, block size: 40, opt: 128 */
  if (!s7_type_names[0]) {fprintf(stderr, "no type_names\n"); gdb_break();} /* squelch very stupid warnings! */
  if (POINTER_32) fprintf(stderr, "pointer 32!?\n");
#endif
#if 0
  /* sizes: c_proc_t 104, c_object_t[i.e. type, not the c_object] 160, vunion: 8, port_t 88, block_t 40, port_functions_t 80, s7_cell 48/120, s7 11440/12280, opt_info 128 */
  fprintf(stderr, "sizes: c_proc_t %d, c_object_t %d, vunion: %d, port_t %d, block_t %d, port_functions_t %d, s7_cell %d, s7 %d, opt_info %d\n",
	  (int)sizeof(c_proc_t), (int)sizeof(c_object_t), (int)sizeof(vunion), (int)sizeof(port_t),
	  (int)sizeof(block_t), (int)sizeof(port_functions_t), (int)sizeof(s7_cell), (int)sizeof(s7_scheme), (int)sizeof(opt_info));
#endif

  return(sc);
}

void gc_list_free(gc_list_t *g)
{
  free(g->list);
  free(g);
}

void big_block_free(s7_scheme *sc, block_t *block)
{
  if ((block_index(block) == TOP_BLOCK_LIST) && (block_data(block)))
    {
      free(block_data(block));
      block_data(block) = NULL;
    }
}

void s7_free(s7_scheme *sc)
{
  /* free the memory associated with sc (not globals since we might have multiple s7 interpreters running)
   *   most pointers are in the saved_pointers table, but any that might be realloc'd need to be handled explicitly
   * valgrind --leak-check=full --show-reachable=no --suppressions=/home/bil/cl/free.supp repl s7test.scm
   * valgrind --leak-check=full --show-reachable=yes --gen-suppressions=all --error-limit=no --log-file=raw.log repl s7test.scm
   */
  gc_list_t *gp;

  /* g_gc(sc, sc->nil); */ /* probably not needed (my simple tests work fine if the gc call is omitted) */ /* removed 14-Apr-22 */
  /* s7_quit(sc);       */ /* not always needed -- will clean up the C stack if we haven't returned to the top level */

  gp = call_c_object_frees(sc); /* do this first since they might involve gc_unprotect etc */
  gc_list_free(gp);

  gp = sc->vectors;
  for (s7_int i = 0; i < gp->loc; i++)
    if (block_index(vector_block_unchecked(gp->list[i])) == TOP_BLOCK_LIST)
      free(block_data(vector_block_unchecked(gp->list[i])));
  gc_list_free(gp);
  gc_list_free(sc->multivectors); /* I assume vector_dimension_info won't need 131072 bytes */

  gp = sc->strings;
  for (s7_int i = 0; i < gp->loc; i++)
    if (block_index(string_block_unchecked(gp->list[i])) == TOP_BLOCK_LIST)
      free(block_data(string_block_unchecked(gp->list[i])));
  gc_list_free(gp);

  gp = sc->output_ports;
  for (s7_int i = 0; i < gp->loc; i++)
    {
      if ((port_data_block_unchecked(gp->list[i])) &&
	  (block_index(port_data_block_unchecked(gp->list[i])) == TOP_BLOCK_LIST))
	free(block_data(port_data_block_unchecked(gp->list[i])));   /* the file contents, port_block is other stuff */
      if ((is_file_port(gp->list[i])) &&
	  (!port_is_closed(gp->list[i])))
	fclose(port_file(gp->list[i]));
    }
  gc_list_free(gp);

  gp = sc->input_ports;
  for (s7_int i = 0; i < gp->loc; i++)
    if ((port_data_block_unchecked(gp->list[i])) &&
	(block_index(port_data_block_unchecked(gp->list[i])) == TOP_BLOCK_LIST))
      free(block_data(port_data_block_unchecked(gp->list[i])));    /* the file contents, port_block is other stuff */
  gc_list_free(gp);
  gc_list_free(sc->input_string_ports); /* port_data_block is null, port_block is the const char *data, so I assume it is handled elsewhere */

  gp = sc->hash_tables;
  for (s7_int i = 0; i < gp->loc; i++)
    if (block_index(hash_table_block_unchecked(gp->list[i])) == TOP_BLOCK_LIST)
      free(block_data(hash_table_block_unchecked(gp->list[i])));
  gc_list_free(gp);


  free(undefined_name(sc->undefined));
  gp = sc->undefineds;
  for (s7_int i = 0; i < gp->loc; i++)
    free(undefined_name(gp->list[i]));
  gc_list_free(gp);

  gc_list_free(sc->gensyms);
  gc_list_free(sc->continuations);  /* stack is simple vector (handled above) */
  gc_list_free(sc->weak_refs);
  gc_list_free(sc->weak_hash_iterators);
  gc_list_free(sc->opt1_funcs);

  free(port_port(sc->standard_output));
  free(port_port(sc->standard_error));
  free(port_port(sc->standard_input));

  if (sc->autoload_names) free(sc->autoload_names);
  if (sc->autoload_names_sizes) free(sc->autoload_names_sizes);
  if (sc->autoloaded_already)
    {
      for (s7_int i = 0; i < sc->autoload_names_loc; i++)
	if (sc->autoloaded_already[i]) free(sc->autoloaded_already[i]);
      free(sc->autoloaded_already);
    }
  for (block_t *top = sc->block_lists[TOP_BLOCK_LIST]; top; top = block_next(top))
    if (block_data(top))
      free(block_data(top));

  big_block_free(sc, stack_block(sc->stack));
  big_block_free(sc, vector_block(sc->protected_objects));
  for (s7_int i = 0; i < sc->saved_pointers_loc; i++)
    free(sc->saved_pointers[i]);
  free(sc->saved_pointers);
  {
    gc_obj_t *gnxt;
    heap_block_t *hpnxt;
    for (gc_obj_t *g = sc->semipermanent_lets; g; g = gnxt)    {gnxt = g->nxt; free(g);}
    for (gc_obj_t *g = sc->semipermanent_objects; g; g = gnxt) {gnxt = g->nxt; free(g);}
    for (heap_block_t *hp = sc->heap_blocks; hp; hp = hpnxt) {hpnxt = hp->next; free(hp);}
  }

  free(sc->heap);
  free(sc->free_heap);
  free(vector_elements(sc->symbol_table)); /* alloc'd directly, not via block */
  free(sc->symbol_table);
  free(sc->setters);
  free(sc->op_stack);
  if (sc->tree_pointers) free(sc->tree_pointers);
  free(sc->num_to_str);
  free(sc->protected_objects_free_list);
  if (sc->read_line_buf) free(sc->read_line_buf);
  free(sc->strbuf);
  free_shared_info(sc->circle_info);
  if (sc->file_names) free(sc->file_names);
  free(sc->unentry);
  free(sc->input_port_stack);
  if (sc->typnam) free(sc->typnam);

  for (s7_int i = 0; i <= LEVEN_MAX_LEN; i++) free(sc->current_distance[i]);
  free(sc->current_distance);

  for (s7_int i = 0; i < sc->num_fdats; i++)
    if (sc->fdats[i])                 /* init val is NULL */
      {
	if (sc->fdats[i]->curly_str)
	  free(sc->fdats[i]->curly_str);
	free(sc->fdats[i]);
      }
  free(sc->fdats);

  if (sc->profile_data)
    {
      free(sc->profile_data->funcs);
      free(sc->profile_data->let_names);
      free(sc->profile_data->files);
      free(sc->profile_data->lines);
      free(sc->profile_data->excl);
      free(sc->profile_data->timing_data);
      free(sc->profile_data);
    }
  if (sc->c_object_types)
    {
      for (s7_int i = 0; i < sc->num_c_object_types; i++)
	{
	  c_object_t *c_type = sc->c_object_types[i];
	  if (c_type->scheme_name) {free(c_type->scheme_name); c_type->scheme_name = NULL;}
	  free(c_type);
	}
      free(sc->c_object_types);
    }
#if S7_DEBUGGING || ((DISABLE_FILE_OUTPUT || POINTER_32) && (!WITH_GCC))
#if S7_DEBUGGING || ((DISABLE_FILE_OUTPUT || POINTER_32) && (!WITH_GCC))
  if (sc == s7i_get_cur_sc()) s7i_restore_cur_sc();
#endif
#endif
  s7_lookup_memo_free(sc);
  free(sc);
}

void dumb_repl(s7_scheme *sc)
{
  while (true)
    {
      char buffer[512];
      fprintf(stdout, "\n> ");
      if (!fgets(buffer, 512, stdin)) break;  /* error or ctrl-D */
      if (((buffer[0] != '\n') || (strlen(buffer) > 1)))
	{
	  char response[1024];
	  snprintf(response, 1024, "(write %s)", buffer);
	  s7_eval_c_string(sc, response);
	}}
  fprintf(stdout, "\n");
  if (ferror(stdin))
    fprintf(stderr, "read error on stdin\n");
}

void s7_repl(s7_scheme *sc)
{
#if !WITH_C_LOADER
  dumb_repl(sc);
#else
#if WITH_NOTCURSES
  s7_load(sc, "nrepl.scm");
#else
  /* try to get lib_s7.so from the repl's directory, and set *libc*.
   *   otherwise repl.scm will try to load libc.scm which will try to build libc_s7.so locally, but that requires s7.h
   */
#if WITH_SYSTEM_EXTRAS
  bool repl_loaded = false;
#endif
  const s7_pointer let = s7_inlet(sc, set_clist_2(sc, make_symbol(sc, "init_func", 9), make_symbol(sc, "libc_s7_init", 12)));
  const s7_int gc_loc = gc_protect_1(sc, let);
  const s7_pointer old_let = s7_set_curlet(sc, let);   /* let is now (curlet) so loaded names from libc will be placed there, not in (rootlet) */
  const s7_pointer val = s7_load_with_environment(sc, "libc_s7.so", let);
  if (val)
    {
      s7_pointer libs = global_slot(sc->libraries_symbol);
      s7_define(sc, sc->rootlet, s7i_new_symbol_libc(sc), let);
      slot_set_value(libs, cons(sc, cons(sc, s7_make_semipermanent_string(sc, "libc.scm"), let), slot_value(libs)));
    }
  s7_set_curlet(sc, old_let);       /* restore incoming (curlet) */
  s7_gc_unprotect_at(sc, gc_loc);

#if !WITH_SYSTEM_EXTRAS
  dumb_repl(sc);  /* repl.scm uses file-exists? et al */
#else
  if (!val) /* s7_load was unable to find/load libc_s7.so */
    dumb_repl(sc);
  else
    {
#if S7_DEBUGGING
      s7_autoload(sc, make_symbol(sc, "compare-calls", 13), s7_make_string(sc, "compare-calls.scm"));
      s7_autoload(sc, make_symbol(sc, "get-overheads", 13), s7_make_string(sc, "compare-calls.scm"));
#endif
      s7_provide(sc, "libc.scm");
      if (!repl_loaded) s7_load(sc, "repl.scm");
      s7_eval_c_string(sc, "((*repl* 'run))");
    }
#endif /* S7_DEBUGGING */
#endif /* WITH_NOTCURSES */
#endif /* WITH_C_LOADER */
}

static void init_types(void)
{
  for (int32_t i = 0; i < NUM_TYPES; i++)
    {
      t_any_closure_p[i] = false;
      t_any_macro_p[i] = false;
      t_applicable_p[i] = false;
      t_has_closure_let[i] = false;
      t_immutable_p[i] = true;
      t_macro_setter_p[i] = false;
      t_mappable_p[i] = false;
      t_number_p[i] = false;
      t_procedure_p[i] = false;
      t_rational_p[i] = false;
      t_real_p[i] = false;
      t_sequence_p[i] = false;
      t_simple_p[i] = false;
      t_small_real_p[i] = false;
      t_structure_p[i] = false;
      t_vector_p[i] = false;
#if S7_DEBUGGING
      t_ext_p[i] = false;
      t_exs_p[i] = false;
#endif
    }
  {
    const int32_t nums[5] = {T_INTEGER, T_RATIO, T_REAL, T_COMPLEX, T_EXACT_COMPLEX};
    for (int32_t i = 0; i < 5; i++) t_number_p[nums[i]] = true;
  }

  t_rational_p[T_INTEGER] = true;
  t_rational_p[T_RATIO] = true;

  t_small_real_p[T_INTEGER] = true;
  t_small_real_p[T_RATIO] = true;
  t_small_real_p[T_REAL] = true;

  t_real_p[T_INTEGER] = true;
  t_real_p[T_RATIO] = true;
  t_real_p[T_REAL] = true;

  {
    const int32_t recs[8] = {T_PAIR, T_VECTOR, T_HASH_TABLE, T_SLOT, T_LET, T_ITERATOR, T_C_OBJECT, T_C_POINTER};
    for (int32_t i = 0; i < 8; i++) t_structure_p[recs[i]] = true;
  }
  {
    const int32_t seqs[11] = {
      T_NIL, T_PAIR, T_STRING, T_VECTOR, T_INT_VECTOR, T_FLOAT_VECTOR, T_BYTE_VECTOR, T_COMPLEX_VECTOR, T_HASH_TABLE, T_LET, T_C_OBJECT};
    /* this assumes the object has a length method? */
    for (int32_t i = 0; i < 11; i++) t_sequence_p[seqs[i]] = true;
  }
  {
    const int32_t maps[18] = {
      T_PAIR, T_STRING, T_VECTOR, T_INT_VECTOR, T_FLOAT_VECTOR, T_BYTE_VECTOR, T_COMPLEX_VECTOR, T_HASH_TABLE,
      T_LET, T_C_OBJECT, T_ITERATOR, T_C_MACRO, T_MACRO, T_MACRO_STAR, T_BACRO, T_BACRO_STAR, T_CLOSURE, T_CLOSURE_STAR};
    for (int32_t i = 0; i < 18; i++) t_mappable_p[maps[i]] = true;
  }
  {
    const int32_t appls[24] = {
      T_PAIR, T_STRING, T_VECTOR, T_INT_VECTOR, T_FLOAT_VECTOR, T_BYTE_VECTOR, T_COMPLEX_VECTOR,
      T_HASH_TABLE, T_ITERATOR, T_LET, T_C_OBJECT, T_C_MACRO, T_MACRO, T_MACRO_STAR, T_BACRO, T_BACRO_STAR,
      T_SYNTAX, T_C_FUNCTION, T_C_FUNCTION_STAR, T_C_RST_NO_REQ_FUNCTION,
      T_CLOSURE, T_CLOSURE_STAR, T_GOTO, T_CONTINUATION};
    for (int32_t i = 0; i < 24; i++) t_applicable_p[appls[i]] = true;
  }
  {
    const int32_t immuts[15] = {
      T_PAIR, T_UNDEFINED, T_SYMBOL, T_STRING, T_C_OBJECT, T_C_POINTER, T_VECTOR, T_FLOAT_VECTOR, T_INT_VECTOR,
      T_BYTE_VECTOR, T_COMPLEX_VECTOR, T_HASH_TABLE, T_LET, T_SLOT, T_RANDOM_STATE};
    for (int32_t i = 0; i < 15; i++) t_immutable_p[immuts[i]] = false;
    /* T_ITERATOR, T_INPUT_PORT, T_OUTPUT_PORT ?? */
  }
  {
    const int32_t vecs[5] = {T_VECTOR, T_INT_VECTOR, T_FLOAT_VECTOR, T_BYTE_VECTOR, T_COMPLEX_VECTOR};
    for (int32_t i = 0; i < 5; i++) t_vector_p[vecs[i]] = true;
  }
  {
    const int32_t procs[7] = {T_C_FUNCTION, T_C_FUNCTION_STAR, T_C_RST_NO_REQ_FUNCTION, T_CLOSURE, T_CLOSURE_STAR, T_GOTO, T_CONTINUATION};
    for (int32_t i = 0; i < 7; i++) t_procedure_p[procs[i]] = true;
  }
  for (int32_t i = T_CLOSURE; i < NUM_TYPES; i++) t_macro_setter_p[i] = true;
  t_macro_setter_p[T_SYMBOL] = true; /* (slot setter); apparently T_LET and T_C_OBJECT are not possible here */

  t_any_macro_p[T_C_MACRO] = true;
  t_any_macro_p[T_MACRO] = true;
  t_any_macro_p[T_MACRO_STAR] = true;
  t_any_macro_p[T_BACRO] = true;
  t_any_macro_p[T_BACRO_STAR] = true;

  t_any_closure_p[T_CLOSURE] = true;
  t_any_closure_p[T_CLOSURE_STAR] = true;

  t_has_closure_let[T_MACRO] = true;
  t_has_closure_let[T_MACRO_STAR] = true;
  t_has_closure_let[T_BACRO] = true;
  t_has_closure_let[T_BACRO_STAR] = true;
  t_has_closure_let[T_CLOSURE] = true;
  t_has_closure_let[T_CLOSURE_STAR] = true;

  /* not T_UNDEFINED here: only #<undefined> itself will work with eq? */
  /* T_LET needs let_equal in member et al, 29-Nov-22.  Also not sure about ports. */
  {
    const int32_t simps[12] = {T_NIL, T_EOF, T_BOOLEAN, T_CHARACTER, T_SYMBOL, T_SYNTAX,
			       T_C_MACRO, T_C_FUNCTION, T_C_FUNCTION_STAR, T_C_RST_NO_REQ_FUNCTION, T_INPUT_PORT, T_OUTPUT_PORT};
    for (int32_t i = 0; i < 12; i++) t_simple_p[simps[i]] = true;
  }
#if S7_DEBUGGING
  t_ext_p[T_UNUSED] = true;
  t_ext_p[T_SLOT] = true;
  t_ext_p[T_STACK] = true;
  t_ext_p[T_DYNAMIC_WIND] = true;
  t_ext_p[T_CATCH] = true;
  t_ext_p[T_COUNTER] = true;
  /* these cases are errors (null pointer, T_FREE checked by check_nref called by check_ref_exs) */
  t_exs_p[T_STACK] = true;
  t_exs_p[T_DYNAMIC_WIND] = true;
  t_exs_p[T_CATCH] = true;
  t_exs_p[T_COUNTER] = true;
#endif
}
static void init_signatures(s7_scheme *sc)
{
  sc->string_signature =       s7_make_signature(sc, 3, sc->is_char_symbol, sc->is_string_symbol, sc->is_integer_symbol);
  sc->byte_vector_signature =  s7_make_circular_signature(sc, 2, 3, sc->is_byte_symbol, sc->is_byte_vector_symbol, sc->is_integer_symbol);
  sc->vector_signature =       s7_make_circular_signature(sc, 2, 3, sc->T, sc->is_vector_symbol, sc->is_integer_symbol);
  sc->float_vector_signature = s7_make_circular_signature(sc, 2, 3, sc->is_float_symbol, sc->is_float_vector_symbol, sc->is_integer_symbol);
  sc->complex_vector_signature = s7_make_circular_signature(sc, 2, 3, sc->is_complex_symbol, sc->is_complex_vector_symbol, sc->is_integer_symbol);
  sc->int_vector_signature =   s7_make_circular_signature(sc, 2, 3, sc->is_integer_symbol, sc->is_int_vector_symbol, sc->is_integer_symbol);
  sc->c_object_signature =     s7_make_circular_signature(sc, 2, 3, sc->T, sc->is_c_object_symbol, sc->T);
  sc->let_signature =          s7_make_circular_signature(sc, 2, 3, sc->T, sc->is_let_symbol, sc->is_symbol_symbol);
  sc->hash_table_signature =   s7_make_circular_signature(sc, 2, 3, sc->T, sc->is_hash_table_symbol, sc->T);
  sc->pair_signature =         s7_make_circular_signature(sc, 2, 3, sc->T, sc->is_pair_symbol, sc->is_integer_symbol);
}
static void init_typers(s7_scheme *sc)
{
  sc->type_to_typers[T_BACRO] =               sc->is_macro_symbol;
  sc->type_to_typers[T_BACRO_STAR] =          sc->is_macro_symbol;
  sc->type_to_typers[T_BOOLEAN] =             sc->is_boolean_symbol;
  sc->type_to_typers[T_BYTE_VECTOR] =         sc->is_byte_vector_symbol;
  sc->type_to_typers[T_CATCH] =               sc->F;
  sc->type_to_typers[T_CHARACTER] =           sc->is_char_symbol;
  sc->type_to_typers[T_CLOSURE] =             sc->is_procedure_symbol;
  sc->type_to_typers[T_CLOSURE_STAR] =        sc->is_procedure_symbol;
  sc->type_to_typers[T_COMPLEX] =             sc->is_complex_symbol;
  sc->type_to_typers[T_CONTINUATION] =        sc->is_continuation_symbol;
  sc->type_to_typers[T_COUNTER] =             sc->F;
  sc->type_to_typers[T_FREE] =                sc->error_symbol;
  sc->type_to_typers[T_C_FUNCTION] =          sc->is_procedure_symbol;
  sc->type_to_typers[T_C_FUNCTION_STAR] =     sc->is_procedure_symbol;
  sc->type_to_typers[T_C_MACRO] =             sc->is_macro_symbol;
  sc->type_to_typers[T_C_OBJECT] =            sc->is_c_object_symbol;
  sc->type_to_typers[T_C_POINTER] =           sc->is_c_pointer_symbol;
  sc->type_to_typers[T_C_RST_NO_REQ_FUNCTION] = sc->is_procedure_symbol;
  sc->type_to_typers[T_DYNAMIC_WIND] =        sc->F;
  sc->type_to_typers[T_EOF] =                 sc->is_eof_object_symbol;
  sc->type_to_typers[T_FLOAT_VECTOR] =        sc->is_float_vector_symbol;
  sc->type_to_typers[T_COMPLEX_VECTOR] =      sc->is_complex_vector_symbol;
  sc->type_to_typers[T_FREE] =                sc->F;
  sc->type_to_typers[T_GOTO] =                sc->is_goto_symbol;
  sc->type_to_typers[T_HASH_TABLE] =          sc->is_hash_table_symbol;
  sc->type_to_typers[T_INPUT_PORT] =          sc->is_input_port_symbol;
  sc->type_to_typers[T_INTEGER] =             sc->is_integer_symbol;
  sc->type_to_typers[T_INT_VECTOR] =          sc->is_int_vector_symbol;
  sc->type_to_typers[T_ITERATOR] =            sc->is_iterator_symbol;
  sc->type_to_typers[T_LET] =                 sc->is_let_symbol;
  sc->type_to_typers[T_MACRO] =               sc->is_macro_symbol;
  sc->type_to_typers[T_MACRO_STAR] =          sc->is_macro_symbol;
  sc->type_to_typers[T_NIL] =                 sc->is_null_symbol;
  sc->type_to_typers[T_OUTPUT_PORT] =         sc->is_output_port_symbol;
  sc->type_to_typers[T_PAIR] =                sc->is_pair_symbol;
  sc->type_to_typers[T_RANDOM_STATE] =        sc->is_random_state_symbol;
  sc->type_to_typers[T_RATIO] =               sc->is_rational_symbol;
  sc->type_to_typers[T_REAL] =                sc->is_float_symbol;
  sc->type_to_typers[T_SLOT] =                sc->F;
  sc->type_to_typers[T_STACK] =               sc->F;
  sc->type_to_typers[T_STRING] =              sc->is_string_symbol;
  sc->type_to_typers[T_SYMBOL] =              sc->is_symbol_symbol;      /* and keyword? */
  sc->type_to_typers[T_SYNTAX] =              sc->is_syntax_symbol;
  sc->type_to_typers[T_UNDEFINED] =           sc->is_undefined_symbol;
  sc->type_to_typers[T_UNSPECIFIED] =         sc->is_unspecified_symbol;
  sc->type_to_typers[T_UNUSED] =              sc->F;
  sc->type_to_typers[T_VECTOR] =              sc->is_vector_symbol;
}
