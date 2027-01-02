//
// Copyright (C) 2024-2026 The Goldfish Scheme Authors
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

#include "s7.h"
#include <cmath>
#include <cstring>

extern "C" s7_pointer g_peek_char (s7_scheme* sc, s7_pointer args);

namespace goldfish {

static s7_pointer
base_error (s7_scheme* sc, const char* kind, const char* msg, s7_pointer arg) {
  return s7_error (sc, s7_make_symbol (sc, kind), s7_list (sc, 2, s7_make_string (sc, msg), arg));
}

// 返回 UTF-8 首字节 b 对应的码点字节宽度（1~4）；非法首字节返回 0
static inline int
utf8_seq_len (uint8_t b) {
  if (b < 0x80) return 1;
  if ((b & 0xE0) == 0xC0) return 2;
  if ((b & 0xF0) == 0xE0) return 3;
  if ((b & 0xF8) == 0xF0) return 4;
  return 0;
}

// 统计 UTF-8 字节序列 [buf, buf+byte_len) 中的字符数；同时定位第 char_index 个字符
// 的起始字节偏移（写入 *out_byte_pos）。返回字符总数；遇到非法序列返回 -1。
// 当 char_index >= 字符总数时，*out_byte_pos 写入 byte_len（指向末尾）。
static s7_int
utf8_count_and_locate (const uint8_t* buf, s7_int byte_len, s7_int char_index, s7_int* out_byte_pos) {
  s7_int i   = 0;
  s7_int cnt = 0;
  bool   done= false;

  while (i < byte_len) {
    if (!done && cnt == char_index) {
      if (out_byte_pos) *out_byte_pos= i;
      done= true;
    }
    int len= utf8_seq_len (buf[i]);
    if (len == 0 || i + len > byte_len) return -1;
    i+= len;
    cnt+= 1;
  }

  if (!done && out_byte_pos) *out_byte_pos= byte_len;
  return cnt;
}

static s7_pointer
f_string_to_utf8 (s7_scheme* sc, s7_pointer args) {
  if (!s7_is_pair (args)) {
    return base_error (sc, "type-error", "string->utf8: missing string argument", args);
  }
  s7_pointer arg= s7_car (args);

  if (!s7_is_string (arg)) {
    return base_error (sc, "type-error", "string->utf8: input must be string", arg);
  }

  const char* str     = s7_string (arg);
  s7_int      byte_len= s7_string_length (arg);

  // 解析可选参数 start / end。args 形如 (str start end ...)，缺省时按 Scheme 默认值处理：
  //   start 缺省 = 0；end 缺省 = #t（取到末尾）
  s7_pointer rest     = s7_cdr (args);
  s7_int     start    = 0;
  bool       end_given= false;
  s7_int     end_val  = 0;

  if (!s7_is_null (sc, rest)) {
    s7_pointer p1= s7_car (rest);
    if (!s7_is_integer (p1)) {
      return base_error (sc, "type-error", "string->utf8: start must be integer", p1);
    }
    start= s7_integer (p1);
    rest = s7_cdr (rest);

    if (!s7_is_null (sc, rest)) {
      s7_pointer p2= s7_car (rest);
      // Scheme 端 end 默认 #t 表示取到末尾；#t 按末尾处理
      if (s7_is_integer (p2)) {
        end_given= true;
        end_val  = s7_integer (p2);
      }
      else if (!s7_is_eq (p2, s7_t (sc))) {
        return base_error (sc, "type-error", "string->utf8: end must be integer", p2);
      }
    }
  }

  // 统计字符总数 N（同时无副作用地遍历校验 UTF-8 合法性）
  s7_int N= utf8_count_and_locate ((const uint8_t*) str, byte_len, 0, NULL);
  if (N < 0) {
    return base_error (sc, "value-error", "string->utf8: Invalid UTF-8 sequence", arg);
  }

  // start 校验：N>0 时 start 必须 [0, N)
  if (N > 0 && (start < 0 || start >= N)) {
    return base_error (sc, "out-of-range", "string->utf8: start out of range", arg);
  }
  // start<0 一律报错（覆盖 N==0 的情况）
  if (start < 0) {
    return base_error (sc, "out-of-range", "string->utf8: start out of range", arg);
  }

  // end 校验：[0, N]
  s7_int end_char;
  if (end_given) {
    if (end_val < 0 || end_val > N) {
      return base_error (sc, "out-of-range", "string->utf8: end out of range", arg);
    }
    end_char= end_val;
  }
  else {
    end_char= N;
  }

  // start > end
  if (start > end_char) {
    return base_error (sc, "out-of-range", "string->utf8: start > end", arg);
  }

  // start == end -> 空 bytevector
  if (start == end_char) {
    return s7_make_byte_vector (sc, 0, 1, NULL);
  }

  // 定位 start / end 对应的字节偏移
  s7_int start_byte= 0;
  s7_int end_byte  = 0;
  utf8_count_and_locate ((const uint8_t*) str, byte_len, start, &start_byte);
  utf8_count_and_locate ((const uint8_t*) str, byte_len, end_char, &end_byte);

  s7_int     out_len= end_byte - start_byte;
  s7_pointer out    = s7_make_byte_vector (sc, out_len, 1, NULL);
  memcpy (s7_byte_vector_elements (out), str + start_byte, out_len);
  return out;
}

static void
glue_string_to_utf8 (s7_scheme* sc) {
  const char* name= "g_string->utf8";
  const char* desc= "(g_string->utf8 str [start [end]]) => bytevector";
  s7_define_function (sc, name, f_string_to_utf8, 0, 3, false, desc);
}

// (g_utf8->string bv [start [end]]) => string
// start/end 为字节索引（end 默认 bytevector 字节长度），校验 [start, end) 内 UTF-8
// 序列的完整性与有效性后一次性复制为字符串。替代原来 Scheme 层逐字节调用
// define* 的 bytevector-advance-utf8 的循环（ASCII 输入时只需一次线性扫描 + memcpy）。
static s7_pointer
f_utf8_to_string (s7_scheme* sc, s7_pointer args) {
  if (!s7_is_pair (args)) {
    return base_error (sc, "type-error", "utf8->string: missing bytevector argument", args);
  }
  s7_pointer bv_arg= s7_car (args);
  bool       is_bv = s7_is_byte_vector (bv_arg);
  // 保持现有兼容行为：(utf8->string '()) 返回空字符串；其余非 bytevector 抛 type-error
  if (!is_bv && !s7_is_null (sc, bv_arg)) {
    return base_error (sc, "type-error", "utf8->string: expected a bytevector", bv_arg);
  }

  s7_int         byte_len= is_bv ? s7_vector_length (bv_arg) : 0;
  const uint8_t* data    = is_bv ? s7_byte_vector_elements (bv_arg) : NULL;

  s7_int     start= 0;
  s7_int     end  = byte_len;
  s7_pointer rest = s7_cdr (args);
  if (!s7_is_null (sc, rest)) {
    s7_pointer p1= s7_car (rest);
    if (!s7_is_integer (p1)) {
      return base_error (sc, "type-error", "utf8->string: start must be integer", p1);
    }
    start= s7_integer (p1);
    rest = s7_cdr (rest);
    if (!s7_is_null (sc, rest)) {
      s7_pointer p2= s7_car (rest);
      if (!s7_is_integer (p2)) {
        return base_error (sc, "type-error", "utf8->string: end must be integer", p2);
      }
      end= s7_integer (p2);
    }
  }

  if (start < 0 || end < 0 || start > byte_len || end > byte_len || start > end) {
    return base_error (sc, "out-of-range", "utf8->string: index out of range", bv_arg);
  }

  for (s7_int pos= start; pos < end;) {
    const uint32_t b       = data[pos];
    s7_int         next_pos= pos;
    if (b < 128) {
      next_pos= pos + 1;
    }
    else if (b < 224) {
      if ((pos + 1 < end) && ((data[pos + 1] & 0xC0u) == 0x80u)) next_pos= pos + 2;
    }
    else if (b < 240) {
      if ((pos + 2 < end) && ((data[pos + 1] & 0xC0u) == 0x80u) && ((data[pos + 2] & 0xC0u) == 0x80u))
        next_pos= pos + 3;
    }
    else if (b < 248) {
      if ((pos + 3 < end) && ((data[pos + 1] & 0xC0u) == 0x80u) && ((data[pos + 2] & 0xC0u) == 0x80u) &&
          ((data[pos + 3] & 0xC0u) == 0x80u))
        next_pos= pos + 4;
    }
    if (next_pos == pos) {
      return base_error (sc, "value-error", "Invalid UTF-8 sequence at index: ", s7_make_integer (sc, pos));
    }
    pos= next_pos;
  }

  return s7_make_string_with_length (sc, (const char*) (data + start), end - start);
}

static void
glue_utf8_to_string (s7_scheme* sc) {
  const char* name= "g_utf8->string";
  const char* desc= "(g_utf8->string bytevector [start [end]]) => string";
  s7_define_function (sc, name, f_utf8_to_string, 0, 3, false, desc);
}

// (g_utf8_string_ref str index) => char
// 按 Unicode 码点位置读取字符：直接在原 string 字节缓冲上遍历定位第 index 个
// 码点的起始字节偏移，解码返回 char。相比 Scheme 版省去 string->byte-vector 的
// 字节向量拷贝与 utf8->codepoint-at 的二次遍历调用。
static s7_pointer
f_utf8_string_ref (s7_scheme* sc, s7_pointer args) {
  s7_pointer str_arg= s7_car (args);
  s7_pointer idx_arg= s7_cadr (args);

  if (!s7_is_string (str_arg)) return base_error (sc, "type-error", "utf8-string-ref: expected string", str_arg);
  if (!s7_is_integer (idx_arg)) return base_error (sc, "type-error", "utf8-string-ref: index must be integer", idx_arg);

  s7_int index= s7_integer (idx_arg);
  if (index < 0) return base_error (sc, "out-of-range", "utf8-string-ref: index must be non-negative integer", idx_arg);

  const char*    s   = s7_string (str_arg);
  s7_int         blen= s7_string_length (str_arg);
  const uint8_t* buf = (const uint8_t*) s;

  // 遍历定位第 index 个码点的起始字节偏移；顺便校验 UTF-8 合法性
  s7_int i  = 0;
  s7_int cnt= 0;
  while (i < blen) {
    int len= utf8_seq_len (buf[i]);
    if (len == 0 || i + len > blen)
      return base_error (sc, "value-error", "Invalid UTF-8 sequence at index: ", s7_make_integer (sc, i));
    if (cnt == index) {
      // 解码码点
      uint32_t cp;
      uint8_t  b0= buf[i];
      if (len == 1) cp= b0;
      else if (len == 2) cp= ((b0 & 0x1F) << 6) | (buf[i + 1] & 0x3F);
      else if (len == 3) cp= ((b0 & 0x0F) << 12) | ((buf[i + 1] & 0x3F) << 6) | (buf[i + 2] & 0x3F);
      else cp= ((b0 & 0x07) << 18) | ((buf[i + 1] & 0x3F) << 12) | ((buf[i + 2] & 0x3F) << 6) | (buf[i + 3] & 0x3F);
      return s7_make_character (sc, cp);
    }
    i+= len;
    cnt+= 1;
  }

  // index 越界（>= 码点数，或空串）
  return base_error (sc, "out-of-range", "utf8-string-ref: index out of range", idx_arg);
}

static void
glue_utf8_string_ref (s7_scheme* sc) {
  const char* name= "g_utf8_string_ref";
  const char* desc= "(g_utf8_string_ref str index) => char";
  s7_define_function (sc, name, f_utf8_string_ref, 2, 0, false, desc);
}

// (g_exact-integer? obj) => boolean
// R7RS 6.2.6: 精确且为整数。原生整数类型为 T_INTEGER（精确的有理数在 reader 和
// 算术运算中已自动约分为整数，不会以 T_RATIO 保存），其余类型（含 inexact 整数
// 如 3.0、有理数 1/2、无穷大、NaN、非数值）一律为 #f。无需先调用 integer?。
static s7_pointer
f_exact_integer_p (s7_scheme* sc, s7_pointer args) {
  return s7_make_boolean (sc, s7_is_integer (s7_car (args)));
}

static void
glue_exact_integer_p (s7_scheme* sc) {
  const char* name= "g_exact-integer?";
  const char* desc= "(g_exact-integer? obj) => boolean";
  s7_define_function (sc, name, f_exact_integer_p, 1, 0, false, desc);
}

// (g_r7rs-integer? obj) => boolean
// R7RS 6.2.6: 数学值是整数的数即为 integer?（含 3.0 这类非精确整数）。
// s7 的 rootlet integer? 只检查 T_INTEGER（对 3.0 返回 #f），不符合 R7RS。
// 这里直接按类型分派：
//   T_INTEGER：精确整数（含约分后为整数的分数如 8/4）恒为 #t；
//   T_REAL：有限且 floor(d) == d 时为 #t（对 >= 2^53 的有限浮点数天然成立，
//           同时排除 ±inf.0 与 NaN）；
//   其余（T_RATIO、复数、非数值等）：#f（精确有理数已约分，非整数分数保留为 T_RATIO）。
static s7_pointer
f_r7rs_integer_p (s7_scheme* sc, s7_pointer args) {
  s7_pointer p= s7_car (args);
  if (s7_is_integer (p)) return s7_t (sc);
  if (s7_is_real (p)) {
    double d= s7_real (p);
    if (std::isfinite (d) && std::floor (d) == d) return s7_t (sc);
  }
  return s7_f (sc);
}

static void
glue_r7rs_integer_p (s7_scheme* sc) {
  const char* name= "g_r7rs-integer?";
  const char* desc= "(g_r7rs-integer? obj) => boolean";
  s7_define_function (sc, name, f_r7rs_integer_p, 1, 0, false, desc);
}

// 端口检查与字符读写原语：把原来 r7rs/scheme/base.scm 中 define* + 多层 unless
// Scheme 闭包检查合并为单次 C 调用，减少每字符读写的闭包分配与查找开销。
// 底层读写与 s7 原生 read-char / peek-char / write-char 一致（文本端口按字节字符语义）。

static s7_pointer
r7rs_port_error (s7_scheme* sc, const char* msg, s7_pointer port) {
  return s7_error (sc, s7_make_symbol (sc, "type-error"), s7_list (sc, 2, s7_make_string (sc, msg), port));
}

static bool
is_open_textual_input_port (s7_scheme* sc, s7_pointer port) {
  return s7_is_input_port (sc, port) && (!s7_port_is_closed (port)) && (!s7_port_is_binary (port));
}

static bool
is_open_textual_output_port (s7_scheme* sc, s7_pointer port) {
  return s7_is_output_port (sc, port) && (!s7_port_is_closed (port)) && (!s7_port_is_binary (port));
}

// (g_r7rs-read-char (port)) => char | eof
static s7_pointer
f_r7rs_read_char (s7_scheme* sc, s7_pointer args) {
  s7_pointer port= s7_is_pair (args) ? s7_car (args) : s7_current_input_port (sc);
  if (!is_open_textual_input_port (sc, port)) {
    return r7rs_port_error (sc, "read-char: expected an open textual input port", port);
  }
  return s7_read_char (sc, port);
}

// (g_r7rs-peek-char (port)) => char | eof
static s7_pointer
f_r7rs_peek_char (s7_scheme* sc, s7_pointer args) {
  s7_pointer port= s7_is_pair (args) ? s7_car (args) : s7_current_input_port (sc);
  if (!is_open_textual_input_port (sc, port)) {
    return r7rs_port_error (sc, "peek-char: expected an open textual input port", port);
  }
  if (s7_port_is_function (port)) {
    // function-port 的 peek-char 走 s7 g_peek_char 分支（S7_PEEK_CHAR 回调）
    return g_peek_char (sc, args);
  }
  return s7_peek_char (sc, port);
}

// (g_r7rs-write-char char (port)) => char
static s7_pointer
f_r7rs_write_char (s7_scheme* sc, s7_pointer args) {
  s7_pointer ch= s7_car (args);
  if (!s7_is_character (ch)) {
    return r7rs_port_error (sc, "write-char: first argument must be a character", ch);
  }
  s7_pointer rest= s7_cdr (args);
  s7_pointer port= s7_is_pair (rest) ? s7_car (rest) : s7_current_output_port (sc);
  if (!is_open_textual_output_port (sc, port)) {
    return r7rs_port_error (sc, "write-char: expected an open textual output port", port);
  }
  return s7_write_char (sc, ch, port);
}

static void
glue_r7rs_char_prims (s7_scheme* sc) {
  s7_define_function (sc, "g_r7rs-read-char", f_r7rs_read_char, 0, 1, false,
                      "(g_r7rs-read-char [port]) => char or eof");
  s7_define_function (sc, "g_r7rs-peek-char", f_r7rs_peek_char, 0, 1, false,
                      "(g_r7rs-peek-char [port]) => char or eof");
  s7_define_function (sc, "g_r7rs-write-char", f_r7rs_write_char, 1, 1, false, "(g_r7rs-write-char char [port])");
}

void
glue_scheme_base (s7_scheme* sc) {
  glue_string_to_utf8 (sc);
  glue_utf8_to_string (sc);
  glue_utf8_string_ref (sc);
  glue_exact_integer_p (sc);
  glue_r7rs_integer_p (sc);
  glue_r7rs_char_prims (sc);
}

} // namespace goldfish
