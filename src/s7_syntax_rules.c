//
// Copyright (C) 2026 The Goldfish Scheme Authors
//
// Licensed under the Apache License, Version 2.0 (the "License");
// you may not use this file except in compliance with the License.
// You may obtain a copy of the License at
//
// http://www.apache.org/licenses/LICENSE-2.0
//
// Unless required by applicable law or agreed to in writing, software
// distributed under the License is distributed on an "AS IS" BASIS,
// WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
// License for the specific language governing permissions and limitations
// under the License.
//

#include "s7_syntax_rules.h"
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef struct syntactic_closure_t {
  s7_pointer env;
  s7_pointer free_vars;
  s7_pointer expr;
  s7_pointer rename;
} syntactic_closure_t;

static s7_int synclo_type_tag= 0;

static inline bool
is_synclo (s7_scheme* sc, s7_pointer x) {
  return s7_is_c_object (x) && s7_c_object_type (x) == synclo_type_tag;
}

static s7_pointer
synclo_free (s7_scheme* sc, s7_pointer obj) {
  syntactic_closure_t* sc_val= (syntactic_closure_t*) s7_c_object_value (obj);
  if (sc_val) {
    free (sc_val);
  }
  return NULL;
}

static s7_pointer
synclo_mark (s7_scheme* sc, s7_pointer obj) {
  syntactic_closure_t* sc_val= (syntactic_closure_t*) s7_c_object_value (obj);
  if (sc_val) {
    if (sc_val->env) s7_mark (sc_val->env);
    if (sc_val->free_vars) s7_mark (sc_val->free_vars);
    if (sc_val->expr) s7_mark (sc_val->expr);
    if (sc_val->rename && sc_val->rename != s7_f (sc)) s7_mark (sc_val->rename);
  }
  return NULL;
}

static s7_pointer
synclo_to_string (s7_scheme* sc, s7_pointer args) {
  syntactic_closure_t* sc_val= (syntactic_closure_t*) s7_c_object_value (s7_car (args));
  char                 buf[256];
  if (sc_val && sc_val->expr && s7_is_symbol (sc_val->expr)) {
    snprintf (buf, sizeof (buf), "#<syntactic-closure %s>", s7_symbol_name (sc_val->expr));
  }
  else {
    snprintf (buf, sizeof (buf), "#<syntactic-closure>");
  }
  return s7_make_string (sc, buf);
}

static s7_pointer
synclo_is_equal (s7_scheme* sc, s7_pointer args) {
  s7_pointer obj1= s7_car (args);
  s7_pointer obj2= s7_cadr (args);
  if (obj1 == obj2) return s7_t (sc);
  if (!s7_is_c_object (obj1) || !s7_is_c_object (obj2)) return s7_f (sc);
  if (s7_c_object_type (obj1) != synclo_type_tag || s7_c_object_type (obj2) != synclo_type_tag) return s7_f (sc);
  syntactic_closure_t* s1= (syntactic_closure_t*) s7_c_object_value (obj1);
  syntactic_closure_t* s2= (syntactic_closure_t*) s7_c_object_value (obj2);
  if (s1 == s2) return s7_t (sc);
  if (s1 && s2 && s1->env == s2->env && s1->expr == s2->expr && s1->free_vars == s2->free_vars) return s7_t (sc);
  return s7_f (sc);
}

static s7_pointer
g_make_syntactic_closure (s7_scheme* sc, s7_pointer args) {
  s7_pointer           env = s7_car (args);
  s7_pointer           fv  = s7_cadr (args);
  s7_pointer           expr= s7_caddr (args);
  syntactic_closure_t* s   = (syntactic_closure_t*) malloc (sizeof (syntactic_closure_t));
  if (!s) return s7_error (sc, s7_make_symbol (sc, "out-of-memory"), s7_nil (sc));
  s->env      = env;
  s->free_vars= fv;
  s->expr     = expr;
  s->rename   = s7_f (sc);
  return s7_make_c_object (sc, synclo_type_tag, (void*) s);
}

static s7_pointer
g_syntactic_closure_p (s7_scheme* sc, s7_pointer args) {
  s7_pointer x= s7_car (args);
  return s7_make_boolean (sc, is_synclo (sc, x));
}

static s7_pointer
synclo_expr (s7_scheme* sc, s7_pointer x) {
  while (is_synclo (sc, x)) {
    syntactic_closure_t* s= (syntactic_closure_t*) s7_c_object_value (x);
    x                     = s->expr;
  }
  return x;
}

static s7_pointer
synclo_expr_env (s7_scheme* sc, s7_pointer x, s7_pointer* eff_env) {
  while (is_synclo (sc, x)) {
    syntactic_closure_t* s= (syntactic_closure_t*) s7_c_object_value (x);
    if (s->env && s->env != s7_nil (sc) && s->env != s7_f (sc)) {
      *eff_env= s->env;
    }
    x= s->expr;
  }
  return x;
}

static syntactic_closure_t*
require_synclo (s7_scheme* sc, s7_pointer x) {
  if (!is_synclo (sc, x)) {
    s7_error (sc, s7_make_symbol (sc, "type-error"),
              s7_list (sc, 2, s7_make_string (sc, "expected syntactic-closure"), x));
    return NULL;
  }
  return (syntactic_closure_t*) s7_c_object_value (x);
}

static s7_pointer
g_syntactic_closure_env (s7_scheme* sc, s7_pointer args) {
  return require_synclo (sc, s7_car (args))->env;
}

static s7_pointer
g_syntactic_closure_expr (s7_scheme* sc, s7_pointer args) {
  return require_synclo (sc, s7_car (args))->expr;
}

static s7_pointer
g_syntactic_closure_free_vars (s7_scheme* sc, s7_pointer args) {
  return require_synclo (sc, s7_car (args))->free_vars;
}

static s7_pointer
g_syntactic_closure_rename (s7_scheme* sc, s7_pointer args) {
  return require_synclo (sc, s7_car (args))->rename;
}

static s7_pointer
g_syntactic_closure_set_rename_b (s7_scheme* sc, s7_pointer args) {
  s7_pointer x   = s7_car (args);
  s7_pointer proc= s7_cadr (args);
  require_synclo (sc, x)->rename= proc;
  return x;
}

static s7_pointer
g_identifier_p (s7_scheme* sc, s7_pointer args) {
  s7_pointer x= synclo_expr (sc, s7_car (args));
  /* [1290] 内联的 syntax 对象（特殊形式值）在宏体中仍是标识符性质：
   * expand-pattern/identifier->symbol 需把它当标识符处理。 */
  return s7_make_boolean (sc, s7_is_symbol (x) || s7_is_syntax (x));
}

static s7_pointer
g_identifier_to_symbol (s7_scheme* sc, s7_pointer args) {
  s7_pointer x= s7_car (args);
  s7_pointer y= synclo_expr (sc, x);
  if (s7_is_symbol (y)) return y;
  /* [1290] syntax 对象（如内联的 #_let）还原为同名符号。 */
  if (s7_is_syntax (y)) {
    char* str= s7_object_to_c_string (sc, y);
    if (str) {
      const char* name= str;
      if (name[0] == '#' && name[1] == '_') name += 2;
      s7_pointer sym= s7_make_symbol (sc, name);
      free (str);
      return sym;
    }
  }
  return s7_error (sc, s7_make_symbol (sc, "type-error"),
                   s7_list (sc, 2, s7_make_string (sc, "expected identifier"), x));
}

static s7_pointer
strip_synclos (s7_scheme* sc, s7_pointer x) {
  x= synclo_expr (sc, x);
  if (s7_is_pair (x)) {
    s7_pointer kar= strip_synclos (sc, s7_car (x));
    s7_gc_protect_via_stack (sc, kar);
    s7_pointer kdr= strip_synclos (sc, s7_cdr (x));
    s7_gc_protect_via_stack (sc, kdr);
    s7_pointer res= (kar == s7_car (x) && kdr == s7_cdr (x)) ? x : s7_cons (sc, kar, kdr);
    s7_gc_unprotect_via_stack (sc, kdr);
    s7_gc_unprotect_via_stack (sc, kar);
    return res;
  }
  if (s7_is_byte_vector (x) || s7_is_int_vector (x) || s7_is_float_vector (x) || s7_is_complex_vector (x)) {
    return x;
  }
  if (s7_is_vector (x)) {
    s7_int     len= s7_vector_length (x);
    s7_pointer v  = s7_make_vector (sc, len);
    s7_gc_protect_via_stack (sc, v);
    for (s7_int i= 0; i < len; i++) {
      s7_vector_set (sc, v, i, strip_synclos (sc, s7_vector_ref (sc, x, i)));
    }
    s7_gc_unprotect_via_stack (sc, v);
    return v;
  }
  return x;
}

static s7_pointer
g_strip_syntactic_closures (s7_scheme* sc, s7_pointer args) {
  s7_gc_protect_via_stack (sc, args);
  s7_pointer res= strip_synclos (sc, s7_car (args));
  s7_gc_unprotect_via_stack (sc, args);
  return res;
}

static bool is_quote_form (s7_scheme* sc, s7_pointer p);

static s7_pointer
g_identifier_eq_p (s7_scheme* sc, s7_pointer args) {
  s7_pointer e1 = s7_car (args);
  s7_pointer id1= s7_cadr (args);
  s7_pointer e2 = s7_caddr (args);
  s7_pointer id2= s7_cadddr (args);

  if (is_quote_form (sc, id1) && is_quote_form (sc, id2)) {
    return s7_t (sc);
  }

  s7_pointer eff_e1= e1;
  s7_pointer sym1  = synclo_expr_env (sc, id1, &eff_e1);

  s7_pointer eff_e2= e2;
  s7_pointer sym2  = synclo_expr_env (sc, id2, &eff_e2);

  if (!s7_is_symbol (sym1) || !s7_is_symbol (sym2)) {
    /* [1290] 内联的 syntax 对象（特殊形式值）与符号比较时按名字归一：
     * 宏展开产物中的 (syntax-and ...) 头与字面量 and 的比较
     * 不应因值形态不同而失败。 */
    s7_pointer n1= sym1, n2= sym2;
    if (s7_is_syntax (n1)) {
      char* str= s7_object_to_c_string (sc, n1);
      if (str) {
        const char* name= str;
        if (name[0] == '#' && name[1] == '_') name += 2;
        n1= s7_make_symbol (sc, name);
        free (str);
      }
    }
    if (s7_is_syntax (n2)) {
      char* str= s7_object_to_c_string (sc, n2);
      if (str) {
        const char* name= str;
        if (name[0] == '#' && name[1] == '_') name += 2;
        n2= s7_make_symbol (sc, name);
        free (str);
      }
    }
    if (s7_is_symbol (n1) && s7_is_symbol (n2)) {
      return s7_make_boolean (sc, n1 == n2);
    }
    return s7_make_boolean (sc, s7_is_equal (sc, sym1, sym2));
  }

  s7_pointer val1= (s7_is_let (eff_e1) ? s7_let_ref (sc, eff_e1, sym1) : s7_undefined (sc));
  s7_pointer val2= (s7_is_let (eff_e2) ? s7_let_ref (sc, eff_e2, sym2) : s7_undefined (sc));

  if (val1 != s7_undefined (sc) && val2 != s7_undefined (sc)) {
    return s7_make_boolean (sc, val1 == val2);
  }
  if (val1 == s7_undefined (sc) && val2 == s7_undefined (sc)) {
    return s7_make_boolean (sc, sym1 == sym2);
  }
  return s7_f (sc);
}

typedef struct synclo_rename_entry {
  s7_pointer                  key;
  s7_pointer                  env;
  s7_pointer                  expr;
  s7_pointer                  gensym;
  struct synclo_rename_entry* next;
} synclo_rename_entry;

/* [1290] 词法注入记录：宏模板引用的标识符在其定义环境（mac-env）里
 * 绑定为普通数据值（非 syntax/macro/procedure）时，为它生成 gensym 并
 * 记录 gensym→def-env 取值表达式，最后在展开产物外层包一个 let 把
 * 定义点的词法绑定注入。绑定处与引用处同键同 gensym，保持一致
 * （[1290] #1748 的“统一改名路径”原则），set! 也能正确指向注入绑定。 */
typedef struct synclo_lexical_inject {
  s7_pointer                  gensym;
  s7_pointer                  env;    /* 定义点环境（let） */
  s7_pointer                  expr;   /* 原始符号 */
  struct synclo_lexical_inject* next;
} synclo_lexical_inject;

static synclo_lexical_inject*
lexical_inject_find (synclo_lexical_inject* head, s7_pointer env, s7_pointer expr) {
  for (synclo_lexical_inject* e= head; e; e= e->next) {
    if (e->env == env && e->expr == expr) return e;
  }
  return NULL;
}

static bool
is_quote_form (s7_scheme* sc, s7_pointer p) {
  /* [1292] reader 开启 symbol-quote? 后 'x 一律读为 (quote x)，不再产生 #_quote 语法对象 */
  p= synclo_expr (sc, p);
  if (s7_is_symbol (p)) return strcmp (s7_symbol_name (p), "quote") == 0;
  /* [1290] 宏生宏链路：内层 transformer 运行期输出的 (quote <data>) 头部
   * 可能是 s7 的 T_SYNTAX 对象（#_quote）而非裸符号，漏判会令 quoted
   * 数据被 resolve_ast 当作自由标识符 gensym 改名，把 {x}-N 泄漏到
   * 运行期。与 is_define_form 一致地识别 syntax 对象。 */
  if (s7_is_syntax (p)) {
    char* str= s7_object_to_c_string (sc, p);
    bool  is_q= (str && (strcmp (str, "quote") == 0 || strcmp (str, "#_quote") == 0));
    if (str) free (str);
    return is_q;
  }
  return false;
}

static bool
is_define_form (s7_scheme* sc, s7_pointer p) {
  p= synclo_expr (sc, p);
  if (s7_is_symbol (p)) {
    const char* name= s7_symbol_name (p);
    return (strcmp (name, "define") == 0 || strcmp (name, "define*") == 0 ||
            strcmp (name, "define-macro") == 0 || strcmp (name, "define-macro*") == 0 ||
            strcmp (name, "define-bacro") == 0 || strcmp (name, "define-bacro*") == 0 ||
            strcmp (name, "define-values") == 0 || strcmp (name, "define-syntax") == 0);
  }
  if (s7_is_syntax (p)) {
    char* str = s7_object_to_c_string (sc, p);
    bool  is_d= (str && (strcmp (str, "define") == 0 || strcmp (str, "#_define") == 0 ||
                         strcmp (str, "define*") == 0 || strcmp (str, "define-macro") == 0 ||
                         strcmp (str, "define-macro*") == 0 || strcmp (str, "define-bacro") == 0 ||
                         strcmp (str, "define-bacro*") == 0 || strcmp (str, "define-values") == 0 ||
                         strcmp (str, "define-syntax") == 0));
    if (str) free (str);
    return is_d;
  }
  return false;
}

static bool
is_auxiliary_syntax (const char* name) {
  return (strcmp (name, "=>") == 0 || strcmp (name, "else") == 0 || strcmp (name, "_") == 0 ||
          strcmp (name, "...") == 0);
}

static bool
form_name_is (s7_scheme* sc, s7_pointer p, const char* name) {
  p= synclo_expr (sc, p);
  if (s7_is_symbol (p)) return strcmp (s7_symbol_name (p), name) == 0;
  if (s7_is_syntax (p)) {
    char* str= s7_object_to_c_string (sc, p);
    bool  ok = false;
    if (str) {
      const char* n= str;
      if (n[0] == '#' && n[1] == '_') n+= 2;
      ok= (strcmp (n, name) == 0);
      free (str);
    }
    return ok;
  }
  return false;
}

static s7_pointer
memo_exact_gensym (synclo_rename_entry* head, s7_pointer key) {
  for (synclo_rename_entry* e= head; e; e= e->next) {
    if (e->key == key) return e->gensym;
  }
  return NULL;
}

static void
free_rename_entries_until (synclo_rename_entry** head, synclo_rename_entry* sentinel) {
  while (*head != sentinel) {
    synclo_rename_entry* next= (*head)->next;
    free (*head);
    *head= next;
  }
}

/* [1861] 宏模板引入的绑定标识符（let/lambda/define 的绑定位置）必须
 * 统一改名为 gensym，即使同名标识符在宏定义环境里有全局/过程绑定。
 * 此前这里把绑定位置也交给自由标识符解析：模板里的 `(let ((exp ...))
 * ...)` 中的 exp 与所有模板 exp 引用同键，若定义环境里 exp 是过程，
 * 解析器直接返回裸符号 exp；展开点若有同名局部绑定就会污染模板
 * 绑定（如 SRFI-64 的 `(let ((exp expected)) ...)` 捕获被测表达式里的
 * `(exp 3)`）。绑定位置与引用位置共用同一 gensym，保持模板内部一致。 */
static s7_pointer
resolve_binder_form (s7_scheme* sc, s7_pointer x, synclo_rename_entry** memo_head);

static s7_pointer
resolve_ast (s7_scheme* sc, s7_pointer x, s7_pointer def_env, synclo_rename_entry** memo_head, synclo_lexical_inject** inject_head);

static s7_pointer
resolve_ast_1 (s7_scheme* sc, s7_pointer x, s7_pointer def_env, synclo_rename_entry** memo_head, synclo_lexical_inject** inject_head, bool outer_init);

static s7_pointer
resolve_binder_form (s7_scheme* sc, s7_pointer x, synclo_rename_entry** memo_head) {
  if (is_synclo (sc, x)) {
    syntactic_closure_t* s   = (syntactic_closure_t*) s7_c_object_value (x);
    s7_pointer           expr= s->expr;
    if (s7_is_pair (expr) || s7_is_vector (expr)) {
      return resolve_binder_form (sc, expr, memo_head);
    }
    if (s7_is_symbol (expr)) {
      if (s->rename == s7_t (sc)) return expr;
      if (is_auxiliary_syntax (s7_symbol_name (expr))) return expr;
      s7_pointer existing= memo_exact_gensym (*memo_head, x);
      if (existing) return existing;
      s7_pointer g= s7_gensym (sc, s7_symbol_name (expr));
      s7_gc_protect_via_stack (sc, g);
      synclo_rename_entry* e= (synclo_rename_entry*) malloc (sizeof (synclo_rename_entry));
      if (e) {
        e->key   = x;
        e->env   = s->env;
        e->expr  = expr;
        e->gensym= g;
        e->next  = *memo_head;
        *memo_head= e;
      }
      s7_gc_unprotect_via_stack (sc, g);
      return g;
    }
    return expr;
  }
  if (s7_is_pair (x)) {
    s7_pointer kar= resolve_binder_form (sc, s7_car (x), memo_head);
    s7_gc_protect_via_stack (sc, kar);
    s7_pointer kdr= resolve_binder_form (sc, s7_cdr (x), memo_head);
    s7_gc_protect_via_stack (sc, kdr);
    s7_pointer res= (kar == s7_car (x) && kdr == s7_cdr (x)) ? x : s7_cons (sc, kar, kdr);
    s7_gc_unprotect_via_stack (sc, kdr);
    s7_gc_unprotect_via_stack (sc, kar);
    return res;
  }
  if (s7_is_vector (x)) {
    s7_int     len= s7_vector_length (x);
    s7_pointer v  = s7_make_vector (sc, len);
    s7_gc_protect_via_stack (sc, v);
    for (s7_int i= 0; i < len; i++) {
      s7_vector_set (sc, v, i, resolve_binder_form (sc, s7_vector_ref (sc, x, i), memo_head));
    }
    s7_gc_unprotect_via_stack (sc, v);
    return v;
  }
  return x;
}

static s7_pointer
resolve_let_inits_only (s7_scheme* sc, s7_pointer bindings, s7_pointer def_env,
                        synclo_rename_entry** memo_head, synclo_lexical_inject** inject_head, bool outer_init) {
  if (!s7_is_pair (bindings)) return bindings;
  s7_pointer item = s7_car (bindings), rest = s7_cdr (bindings);
  s7_pointer new_item= item;
  if (s7_is_pair (item) && s7_is_pair (s7_cdr (item))) {
    s7_pointer var    = s7_car (item);
    s7_pointer init2  = resolve_ast_1 (sc, s7_cadr (item), def_env, memo_head, inject_head, outer_init);
    s7_gc_protect_via_stack (sc, init2);
    if (init2 != s7_cadr (item)) {
      s7_pointer tail= s7_cons (sc, init2, s7_cddr (item));
      s7_gc_protect_via_stack (sc, tail);
      new_item= s7_cons (sc, var, tail);
      s7_gc_unprotect_via_stack (sc, tail);
    }
    s7_gc_unprotect_via_stack (sc, init2);
  }
  s7_gc_protect_via_stack (sc, new_item);
  s7_pointer new_rest= resolve_let_inits_only (sc, rest, def_env, memo_head, inject_head, outer_init);
  s7_gc_protect_via_stack (sc, new_rest);
  s7_pointer res= (new_item == item && new_rest == rest) ? bindings : s7_cons (sc, new_item, new_rest);
  s7_gc_unprotect_via_stack (sc, new_rest);
  s7_gc_unprotect_via_stack (sc, new_item);
  return res;
}

static s7_pointer
resolve_let_binders_only (s7_scheme* sc, s7_pointer bindings, synclo_rename_entry** memo_head) {
  if (!s7_is_pair (bindings)) return bindings;
  s7_pointer item = s7_car (bindings), rest = s7_cdr (bindings);
  s7_pointer new_item= item;
  if (s7_is_pair (item)) {
    s7_pointer var = s7_car (item);
    s7_pointer var2= resolve_binder_form (sc, var, memo_head);
    if (var2 != var) {
      s7_gc_protect_via_stack (sc, var2);
      new_item= s7_cons (sc, var2, s7_cdr (item));
      s7_gc_unprotect_via_stack (sc, var2);
    }
  }
  s7_gc_protect_via_stack (sc, new_item);
  s7_pointer new_rest= resolve_let_binders_only (sc, rest, memo_head);
  s7_gc_protect_via_stack (sc, new_rest);
  s7_pointer res= (new_item == item && new_rest == rest) ? bindings : s7_cons (sc, new_item, new_rest);
  s7_gc_unprotect_via_stack (sc, new_rest);
  s7_gc_unprotect_via_stack (sc, new_item);
  return res;
}

static s7_pointer
resolve_let_star_bindings (s7_scheme* sc, s7_pointer bindings, s7_pointer def_env,
                           synclo_rename_entry** memo_head, synclo_lexical_inject** inject_head) {
  if (!s7_is_pair (bindings)) return bindings;
  s7_pointer item = s7_car (bindings), rest = s7_cdr (bindings);
  s7_pointer new_item= item;
  if (s7_is_pair (item) && s7_is_pair (s7_cdr (item))) {
    s7_pointer var  = s7_car (item);
    s7_pointer init2= resolve_ast (sc, s7_cadr (item), def_env, memo_head, inject_head);
    s7_gc_protect_via_stack (sc, init2);
    s7_pointer var2 = resolve_binder_form (sc, var, memo_head);
    s7_gc_protect_via_stack (sc, var2);
    if (init2 != s7_cadr (item) || var2 != var) {
      s7_pointer tail= s7_cons (sc, init2, s7_cddr (item));
      s7_gc_protect_via_stack (sc, tail);
      new_item= s7_cons (sc, var2, tail);
      s7_gc_unprotect_via_stack (sc, tail);
    }
    s7_gc_unprotect_via_stack (sc, var2);
    s7_gc_unprotect_via_stack (sc, init2);
  }
  s7_gc_protect_via_stack (sc, new_item);
  s7_pointer new_rest= resolve_let_star_bindings (sc, rest, def_env, memo_head, inject_head);
  s7_gc_protect_via_stack (sc, new_rest);
  s7_pointer res= (new_item == item && new_rest == rest) ? bindings : s7_cons (sc, new_item, new_rest);
  s7_gc_unprotect_via_stack (sc, new_rest);
  s7_gc_unprotect_via_stack (sc, new_item);
  return res;
}

static s7_pointer
resolve_ast (s7_scheme* sc, s7_pointer x, s7_pointer def_env, synclo_rename_entry** memo_head, synclo_lexical_inject** inject_head) {
  return resolve_ast_1 (sc, x, def_env, memo_head, inject_head, false);
}

static s7_pointer
resolve_ast_1 (s7_scheme* sc, s7_pointer x, s7_pointer def_env, synclo_rename_entry** memo_head, synclo_lexical_inject** inject_head, bool outer_init) {
  if (is_synclo (sc, x)) {
    syntactic_closure_t* s   = (syntactic_closure_t*) s7_c_object_value (x);
    s7_pointer           expr= s->expr;
    s7_pointer           env = s->env;
    if (!s7_is_let (env) && s7_is_let (def_env)) {
      env= def_env;
    }
    if (s7_is_pair (expr) || s7_is_vector (expr)) {
      return resolve_ast_1 (sc, expr, env, memo_head, inject_head, outer_init);
    }
    if (s7_is_symbol (expr)) {
      if (is_auxiliary_syntax (s7_symbol_name (expr))) {
        return expr;
      }
      /* [1290] datum->syntax 产生的“使用处语境”标识符（rename=#t）：
       * 还原为裸符号，保证宏展开生成的 define 注册名与
       * 使用处的引用同名（R7RS datum->syntax 的反卫生语义）。 */
      if (s->rename == s7_t (sc)) {
        return expr;
      }
      /* [1861] 绑定位置（let/lambda/define 形参）创建的 gensym 映射优先于
       * 定义环境里的同名绑定，保证模板内部引用一致指向该绑定。 */
      s7_pointer binder_gensym= memo_exact_gensym (*memo_head, x);
      if (binder_gensym) {
        return binder_gensym;
      }
      s7_pointer root_val= s7_let_ref (sc, s7_rootlet (sc), expr);
      if (strcmp (s7_symbol_name (expr), "quote") == 0) {
        s7_pointer quote_val= s7_is_let (env) ? s7_let_ref (sc, env, expr) : root_val;
        if (quote_val == s7_undefined (sc)) {
          quote_val= root_val;
        }
        if (s7_is_syntax (quote_val)) {
          return quote_val;
        }
      }
      /* [1290] 宏模板自由标识符（rename 闭包）的解析：
       * 此前仅在 val != root_val 时才内联 procedure/macro 值，
       * 其余情况返回裸 expr 符号。裸符号会在 use-site 被同名局部绑定
       * 捕获，破坏卫生性（R7RS 4.3.1）：模板里的 if/let 应指定义处
       * 的绑定，而不是使用处的 (let ((if #t)) ...)。
       * s7 的 eval 对调用位置内联的 syntax 对象按特殊形式处理，
       * 因此对 syntax / macro 值统一内联绑定值本身。
       * 普通值与绑定名位置仍返回裸符号：绑定名必须是符号，且模板
       * 自我一致（绑定处与引用处同名）比捕获保护更重要；
       * procedure 依旧仅在与 root 不同名绑定时内联。 */
      if (s7_is_let (env)) {
        s7_pointer val= s7_let_ref (sc, env, expr);
        if (val != s7_undefined (sc)) {
          /* [1290] 仅内联 syntax（特殊形式）值；macro/procedure 仍走原逻辑：
           * macro 内联会污染下游宏的模式匹配（宏体中的宏名不再是最初的符号，
           * 字面量判定与递归展开失真，见 match 库 and 模式回归）。 */
          if (s7_is_syntax (val)) {
            return val;
          }
          if (root_val == s7_undefined (sc) || val != root_val) {
            if (s7_is_procedure (val) || s7_is_macro (sc, val)) {
              return val;
            }
          }
          /* [1290] 普通数据值（非 syntax/macro/procedure）且 rootlet 无同名
           * 绑定：说明这是定义点环境的局部词法变量。若直接返回裸符号，
           * 引用会被 use-site 同名绑定捕获，破坏卫生性（R7RS 4.3.1：
           * (let ((x 'outer)) (let-syntax ((m (syntax-rules () ((m) x))))
           *   (let ((x 'inner)) (m)))) 应为 'outer）。
           * 改为统一走 gensym 改名（绑定处与引用处同键同 gensym，保持
           * #1748 的一致性原则），并在顶层展开产物外层包一个 let 把
           * 定义点的绑定值注入（见 g_resolve_syntactic_closures）。 */
          if (root_val == s7_undefined (sc) && s7_is_symbol (val)) {
            synclo_lexical_inject* inj= lexical_inject_find (*inject_head, env, expr);
            if (!inj) {
              s7_pointer g= s7_gensym (sc, s7_symbol_name (expr));
              s7_gc_protect_via_stack (sc, g);
              inj= (synclo_lexical_inject*) malloc (sizeof (synclo_lexical_inject));
              if (inj) {
                inj->gensym= g;
                inj->env   = env;
                inj->expr  = expr;
                inj->next  = *inject_head;
                *inject_head= inj;
              }
              s7_gc_unprotect_via_stack (sc, g);
            }
            if (inj) {
              /* 与 memo 链互通：同一 (env,expr) 后续命中同一 gensym。 */
              for (synclo_rename_entry* e= *memo_head; e; e= e->next) {
                if (e->env == env && e->expr == expr) return e->gensym;
              }
              synclo_rename_entry* e= (synclo_rename_entry*) malloc (sizeof (synclo_rename_entry));
              if (e) {
                e->key   = x;
                e->env   = env;
                e->expr  = expr;
                e->gensym= inj->gensym;
                e->next  = *memo_head;
                *memo_head= e;
              }
              return inj->gensym;
            }
          }
          return expr;
        }
      }
      if (root_val != s7_undefined (sc)) {
        if (s7_is_syntax (root_val)) {
          return root_val;
        }
        return expr;
      }
      for (synclo_rename_entry* e= *memo_head; e; e= e->next) {
        if (e->key == x || (e->env == env && e->expr == expr)) {
          return e->gensym;
        }
      }
      if (outer_init) return expr;
      s7_pointer           g= s7_gensym (sc, s7_symbol_name (expr));
      synclo_rename_entry* e= (synclo_rename_entry*) malloc (sizeof (synclo_rename_entry));
      if (e) {
        e->key    = x;
        e->env    = env;
        e->expr   = expr;
        e->gensym = g;
        e->next   = *memo_head;
        *memo_head= e;
      }
      return g;
    }
    return expr;
  }
  if (s7_is_pair (x)) {
    s7_pointer kar = s7_car (x);
    s7_pointer cdr_x= s7_cdr (x);
    if (is_quote_form (sc, kar) && s7_is_pair (cdr_x) && s7_is_null (sc, s7_cdr (cdr_x))) {
      s7_pointer resolved_kar= resolve_ast (sc, kar, def_env, memo_head, inject_head);
      s7_gc_protect_via_stack (sc, resolved_kar);
      s7_pointer stripped_kdr= strip_synclos (sc, cdr_x);
      s7_gc_protect_via_stack (sc, stripped_kdr);
      s7_pointer res= (resolved_kar == kar && stripped_kdr == cdr_x) ? x : s7_cons (sc, resolved_kar, stripped_kdr);
      s7_gc_unprotect_via_stack (sc, stripped_kdr);
      s7_gc_unprotect_via_stack (sc, resolved_kar);
      return res;
    }
    if (is_define_form (sc, kar) && s7_is_pair (cdr_x)) {
      /* [1290] define 目标必须与同名引用走同一条改名路径：
       * 此前这里对目标直接 strip_synclos，得到裸符号；而模板中其它位置
       * 对同一标识符的引用走 resolve_ast 的 gensym 改名路径。展开
       * (begin (define (ff x) (gg x)) (define (gg x) ...)) 时，ff 体内
       * 引用 {gg}-N 而 gg 的 define 注册名是裸 gg，前向引用运行时 unbound。
       * 改为统一 resolve_ast 后，定义处与引用处得到同一 gensym。
       * 若目标本身不含 synclo，resolve_ast 原样返回，不影响 #1451 行为。 */
      s7_pointer resolved_kar= resolve_ast (sc, kar, def_env, memo_head, inject_head);
      s7_gc_protect_via_stack (sc, resolved_kar);
      s7_pointer target= s7_car (cdr_x);
      s7_pointer resolved_target;
      s7_pointer resolved_body;
      if (form_name_is (sc, kar, "define-values") || !s7_is_pair (target)) {
        resolved_target= resolve_binder_form (sc, target, memo_head);
        s7_gc_protect_via_stack (sc, resolved_target);
        resolved_body= resolve_ast (sc, s7_cdr (cdr_x), def_env, memo_head, inject_head);
        s7_gc_protect_via_stack (sc, resolved_body);
      } else {
        /* (define (f args ...) body ...) */
        s7_pointer resolved_name   = resolve_binder_form (sc, s7_car (target), memo_head);
        s7_gc_protect_via_stack (sc, resolved_name);
        s7_pointer resolved_formals= resolve_binder_form (sc, s7_cdr (target), memo_head);
        s7_gc_protect_via_stack (sc, resolved_formals);
        resolved_target= (resolved_name == s7_car (target) && resolved_formals == s7_cdr (target))
                           ? target
                           : s7_cons (sc, resolved_name, resolved_formals);
        s7_gc_protect_via_stack (sc, resolved_target);
        s7_gc_unprotect_via_stack (sc, resolved_formals);
        s7_gc_unprotect_via_stack (sc, resolved_name);
        resolved_body= resolve_ast (sc, s7_cdr (cdr_x), def_env, memo_head, inject_head);
        s7_gc_protect_via_stack (sc, resolved_body);
      }
      s7_pointer res= s7_cons (sc, resolved_kar, s7_cons (sc, resolved_target, resolved_body));
      s7_gc_unprotect_via_stack (sc, resolved_body);
      s7_gc_unprotect_via_stack (sc, resolved_target);
      s7_gc_unprotect_via_stack (sc, resolved_kar);
      return res;
    }
    {
      const bool is_plain_let = form_name_is (sc, kar, "let");
      const bool is_let_star  = form_name_is (sc, kar, "let*") || form_name_is (sc, kar, "let*-values");
      const bool is_letrec    = form_name_is (sc, kar, "letrec") || form_name_is (sc, kar, "letrec*");
      const bool is_let_values= form_name_is (sc, kar, "let-values") || form_name_is (sc, kar, "let*-values");
      if ((is_plain_let || is_let_star || is_letrec || is_let_values) && s7_is_pair (cdr_x)) {
        s7_pointer first= s7_car (cdr_x);
        bool       named= false;
        s7_pointer name_form= first, bindings, body;
        if ((is_plain_let || is_letrec) && s7_is_symbol (synclo_expr (sc, first)) &&
            s7_is_pair (s7_cdr (cdr_x))) {
          named   = true;
          bindings= s7_car (s7_cdr (cdr_x));
          body    = s7_cdr (s7_cdr (cdr_x));
        } else {
          bindings= first;
          body    = s7_cdr (cdr_x);
        }
        if (s7_is_pair (bindings) || s7_is_null (sc, bindings)) {
          s7_pointer resolved_kar= resolve_ast (sc, kar, def_env, memo_head, inject_head);
          s7_gc_protect_via_stack (sc, resolved_kar);
          s7_pointer resolved_bindings;
          if (is_let_star) {
            resolved_bindings= resolve_let_star_bindings (sc, bindings, def_env, memo_head, inject_head);
          } else if (is_letrec) {
            s7_pointer b2= resolve_let_binders_only (sc, bindings, memo_head);
            s7_gc_protect_via_stack (sc, b2);
            resolved_bindings= resolve_let_inits_only (sc, b2, def_env, memo_head, inject_head, false);
            s7_gc_unprotect_via_stack (sc, b2);
          } else {
            /* let/let-values 初始化表达式在本层绑定作用域之外，
             * 初始化阶段产生的映射不得泄漏到绑定声明及函数体。 */
            synclo_rename_entry* outer_memo= *memo_head;
            s7_pointer b2= resolve_let_inits_only (sc, bindings, def_env, memo_head, inject_head, true);
            free_rename_entries_until (memo_head, outer_memo);
            s7_gc_protect_via_stack (sc, b2);
            resolved_bindings= resolve_let_binders_only (sc, b2, memo_head);
            s7_gc_unprotect_via_stack (sc, b2);
          }
          s7_gc_protect_via_stack (sc, resolved_bindings);
          s7_pointer resolved_name= name_form;
          if (named) {
            resolved_name= resolve_binder_form (sc, name_form, memo_head);
            s7_gc_protect_via_stack (sc, resolved_name);
          }
          s7_pointer resolved_body= resolve_ast (sc, body, def_env, memo_head, inject_head);
          s7_gc_protect_via_stack (sc, resolved_body);
          s7_pointer new_cdr= named
            ? s7_cons (sc, resolved_name, s7_cons (sc, resolved_bindings, resolved_body))
            : s7_cons (sc, resolved_bindings, resolved_body);
          s7_gc_protect_via_stack (sc, new_cdr);
          s7_pointer res= s7_cons (sc, resolved_kar, new_cdr);
          s7_gc_unprotect_via_stack (sc, new_cdr);
          s7_gc_unprotect_via_stack (sc, resolved_body);
          if (named) s7_gc_unprotect_via_stack (sc, resolved_name);
          s7_gc_unprotect_via_stack (sc, resolved_bindings);
          s7_gc_unprotect_via_stack (sc, resolved_kar);
          return res;
        }
      }
      if (form_name_is (sc, kar, "lambda") && s7_is_pair (cdr_x) && s7_is_pair (s7_cdr (cdr_x))) {
        s7_pointer resolved_kar= resolve_ast (sc, kar, def_env, memo_head, inject_head);
        s7_gc_protect_via_stack (sc, resolved_kar);
        s7_pointer resolved_formals= resolve_binder_form (sc, s7_car (cdr_x), memo_head);
        s7_gc_protect_via_stack (sc, resolved_formals);
        s7_pointer resolved_body= resolve_ast (sc, s7_cdr (cdr_x), def_env, memo_head, inject_head);
        s7_gc_protect_via_stack (sc, resolved_body);
        s7_pointer new_cdr= (resolved_formals == s7_car (cdr_x) && resolved_body == s7_cdr (cdr_x))
                              ? cdr_x
                              : s7_cons (sc, resolved_formals, resolved_body);
        s7_gc_protect_via_stack (sc, new_cdr);
        s7_pointer res= s7_cons (sc, resolved_kar, new_cdr);
        s7_gc_unprotect_via_stack (sc, new_cdr);
        s7_gc_unprotect_via_stack (sc, resolved_body);
        s7_gc_unprotect_via_stack (sc, resolved_formals);
        s7_gc_unprotect_via_stack (sc, resolved_kar);
        return res;
      }
    }
    s7_pointer res_kar= resolve_ast_1 (sc, kar, def_env, memo_head, inject_head, outer_init);
    s7_gc_protect_via_stack (sc, res_kar);
    s7_pointer res_kdr= resolve_ast_1 (sc, cdr_x, def_env, memo_head, inject_head, outer_init);
    s7_gc_protect_via_stack (sc, res_kdr);
    s7_pointer res= (res_kar == kar && res_kdr == cdr_x) ? x : s7_cons (sc, res_kar, res_kdr);
    s7_gc_unprotect_via_stack (sc, res_kdr);
    s7_gc_unprotect_via_stack (sc, res_kar);
    return res;
  }
  if (s7_is_byte_vector (x) || s7_is_int_vector (x) || s7_is_float_vector (x) || s7_is_complex_vector (x)) {
    return x;
  }
  if (s7_is_vector (x)) {
    s7_int     len= s7_vector_length (x);
    s7_pointer v  = s7_make_vector (sc, len);
    s7_gc_protect_via_stack (sc, v);
    for (s7_int i= 0; i < len; i++) {
      s7_vector_set (sc, v, i, resolve_ast_1 (sc, s7_vector_ref (sc, x, i), def_env, memo_head, inject_head, outer_init));
    }
    s7_gc_unprotect_via_stack (sc, v);
    return v;
  }
  return x;
}

static s7_pointer
g_resolve_syntactic_closures (s7_scheme* sc, s7_pointer args) {
  s7_gc_protect_via_stack (sc, args);
  s7_pointer            form        = s7_car (args);
  s7_pointer            def_env     = (s7_is_pair (s7_cdr (args)) ? s7_cadr (args) : s7_rootlet (sc));
  synclo_rename_entry*  memo_head   = NULL;
  synclo_lexical_inject* inject_head= NULL;
  s7_pointer            res         = resolve_ast (sc, form, def_env, &memo_head, &inject_head);
  while (memo_head) {
    synclo_rename_entry* next= memo_head->next;
    free (memo_head);
    memo_head= next;
  }
  /* [1290] 若展开中引用了定义点环境的局部词法变量，则用 let 把这些
   * 绑定注入到展开产物外层：gensym 绑定到 (let-ref def-env sym)。
   * 绑定处与引用处同 gensym，值在展开时从定义点环境求取，
   * 既保住卫生性又不被 use-site 捕获。 */
  if (inject_head) {
    s7_pointer bindings= s7_nil (sc);
    s7_gc_protect_via_stack (sc, bindings);
    for (synclo_lexical_inject* inj= inject_head; inj; inj= inj->next) {
      /* (gensym (let-ref <env> 'sym)) */
      s7_pointer ref_call= s7_cons (sc, s7_make_symbol (sc, "let-ref"),
                                s7_cons (sc, inj->env,
                                  s7_cons (sc, s7_cons (sc, s7_make_symbol (sc, "quote"),
                                               s7_cons (sc, inj->expr, s7_nil (sc))),
                                    s7_nil (sc))));
      s7_gc_protect_via_stack (sc, ref_call);
      s7_pointer binding= s7_cons (sc, inj->gensym, s7_cons (sc, ref_call, s7_nil (sc)));
      s7_gc_protect_via_stack (sc, binding);
      bindings= s7_cons (sc, binding, bindings);
      s7_gc_unprotect_via_stack (sc, binding);
      s7_gc_unprotect_via_stack (sc, ref_call);
    }
    s7_gc_unprotect_via_stack (sc, bindings);
    res= s7_cons (sc, s7_make_symbol (sc, "let"),
             s7_cons (sc, bindings, s7_cons (sc, res, s7_nil (sc))));
  }
  while (inject_head) {
    synclo_lexical_inject* next= inject_head->next;
    free (inject_head);
    inject_head= next;
  }
  s7_gc_unprotect_via_stack (sc, args);
  return res;
}

void
glue_syntax_rules (s7_scheme* sc) {
  synclo_type_tag= s7_make_c_type (sc, "syntactic-closure");
  s7_c_type_set_gc_free (sc, synclo_type_tag, synclo_free);
  s7_c_type_set_gc_mark (sc, synclo_type_tag, synclo_mark);
  s7_c_type_set_to_string (sc, synclo_type_tag, synclo_to_string);
  s7_c_type_set_is_equal (sc, synclo_type_tag, synclo_is_equal);

  s7_define_function (sc, "make-syntactic-closure", g_make_syntactic_closure, 3, 0, false,
                      "(make-syntactic-closure env free-vars expr) => syntactic-closure");
  s7_define_function (sc, "syntactic-closure?", g_syntactic_closure_p, 1, 0, false,
                      "(syntactic-closure? x) => boolean");
  s7_define_function (sc, "syntactic-closure-env", g_syntactic_closure_env, 1, 0, false,
                      "(syntactic-closure-env sc) => environment");
  s7_define_function (sc, "syntactic-closure-expr", g_syntactic_closure_expr, 1, 0, false,
                      "(syntactic-closure-expr sc) => expr");
  s7_define_function (sc, "syntactic-closure-free-vars", g_syntactic_closure_free_vars, 1, 0, false,
                      "(syntactic-closure-free-vars sc) => list");
  s7_define_function (sc, "syntactic-closure-rename", g_syntactic_closure_rename, 1, 0, false,
                      "(syntactic-closure-rename sc) => procedure or #f");
  s7_define_function (sc, "syntactic-closure-set-rename!", g_syntactic_closure_set_rename_b, 2, 0, false,
                      "(syntactic-closure-set-rename! sc proc) => sc");
  s7_define_function (sc, "identifier?", g_identifier_p, 1, 0, false, "(identifier? x) => boolean");
  s7_define_function (sc, "identifier->symbol", g_identifier_to_symbol, 1, 0, false,
                      "(identifier->symbol x) => symbol");
  s7_define_function (sc, "strip-syntactic-closures", g_strip_syntactic_closures, 1, 0, false,
                      "(strip-syntactic-closures x) => expression without syntactic closures");
  s7_define_function (sc, "identifier=?", g_identifier_eq_p, 4, 0, false, "(identifier=? e1 id1 e2 id2) => boolean");
  s7_define_function (sc, "resolve-syntactic-closures", g_resolve_syntactic_closures, 1, 1, false,
                      "(resolve-syntactic-closures form [def-env]) => clean S-expression");
}
