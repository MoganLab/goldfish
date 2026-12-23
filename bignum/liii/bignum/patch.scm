;;; liii/bignum/patch.scm - 适配 (scheme base) 导出环境（由 liii/bignum.scm include）
;;;
;;; 在 +bignum 模式下，用户脚本可能显式 (import (scheme base))。s7 的 import
;;; 采用后导入覆盖先前绑定，会重新引入原生数值过程，使已注册的 bignum 实现
;;; 被遮蔽。本模块直接在 (scheme base) 的导出环境上按函数替换为 bignum 版本，
;;; 使后续 import 始终生效。
;;;
;;; 采用按函数启用的形式：每修一个函数在 bn:patch-scheme-base! 内追加一行，
;;; 便于逐函数独立提交与回归，也避免一次性替换全部数值过程。
;;;
;;; Copyright (C) 2026 The Goldfish Scheme Authors
;;;
;;; Licensed under the Apache License, Version 2.0 (the "License");
;;; you may not use this file except in compliance with the License.
;;; You may obtain a copy of the License at
;;;
;;;  http://www.apache.org/licenses/LICENSE-2.0
;;;
;;; Unless required by applicable law or agreed to in writing, software
;;; distributed under the License is distributed on an "AS IS" BASIS,
;;; WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
;;; See the License for the specific language governing permissions and
;;; limitations under the License.

(define (bn:patch-scheme-base!)
  (when (and (defined? 'g_library-ref) (defined? 'let-set!))
    (let ((base-env (g_library-ref '(scheme base))))
      (when base-env
        (let-set! base-env 'exact-integer? bn:exact-integer?)
        (let-set! base-env 'square bn:square)
        (let-set! base-env 'exact-integer-sqrt bn:exact-integer-sqrt)
        (let-set! base-env 'inexact bn:inexact)
      ) ;when
    ) ;let
  ) ;when
) ;define
