;;
;; Copyright (C) 2026 The Goldfish Scheme Authors
;;
;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;; You may obtain a copy of the License at
;;
;; http://www.apache.org/licenses/LICENSE-2.0
;;
;; Unless required by applicable law or agreed to in writing, software
;; distributed under the License is distributed on an "AS IS" BASIS, WITHOUT
;; WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
;; License for the specific language governing permissions and limitations
;; under the License.
;;

(define-library (liii goldcheck)
  (import (scheme base)
    (scheme file)
    (scheme write)
    (scheme process-context)
    (liii base)
    (liii os)
    (liii path)
    (liii string)
    (liii list)
    (liii raw-string)
    (liii argparse)
    (liii json)
    (liii par)
    (liii timeit)
    (liii go)
    (srfi srfi-133)
    (liii goldtool changed)
    (liii goldtool parallel)
    (liii goldcheck path)
    (liii goldcheck config)
    (liii goldcheck rules)
    (liii goldcheck record-export)
    (liii goldcheck no-glue)
    (liii goldcheck layer)
    (liii goldcheck type-hint)
    (liii goldcheck collect)
    (liii goldcheck only)
    (liii goldcheck cache)
    (liii goldcheck report)
    (liii goldcheck unit-test)
    (liii goldcheck unbound-identifier)
    (liii goldcheck arity)
    (liii goldcheck record-alist-misuse)
    (liii goldcheck unused-import)
    (liii goldcheck unused-binding)
  ) ;import
  (export main check-file-lines check-tree-depth check-no-glue check-file
    check-files make-check-arg-parser format-violation display-help
    violation-report-lines violation-display-hint scan-hint-libs check-type-hint
    check-type-hint-all check-type-hint-file check-unit-test
  ) ;export
  (begin

    (define (make-check-arg-parser)
      (let ((parser (make-argument-parser '((command . "check")
                                            (skip-value-options "-m" "--mode"
                                              "-I" "-A")
                                            (skip-prefix-options "-m="
                                              "--mode=")
                                            (unknown-options . positional))
                    ) ;make-argument-parser
            ) ;parser
           ) ;
        (parser :add-argument '((name . "help")
                                (short . "h")
                                (action . store-true)))
        (parser :add-argument '((name . "all") (action . store-true)))
        (parser :add-argument '((name . "changed-since") (type . string)))
        (parser :add-argument '((name . "only") (type . string)))
        parser
      ) ;let
    ) ;define
    (define (check-file-rule-lines file-path cfg acc)
      (if
        (and (check-rule-enabled? cfg "max-file-lines")
          (not (file-excluded? file-path (check-rule-excludes cfg "max-file-lines")))
        ) ;and
        (let ((lines-limit (check-rule-limit cfg "max-file-lines")))
          (call-with-values (lambda () (check-file-lines file-path lines-limit))
            (lambda (lines viol)
              (unless viol
                (rule-cache-touch "max-file-lines" lines-limit file-path)
              ) ;unless
              (if viol (cons viol acc) acc)
            ) ;lambda
          ) ;call-with-values
        ) ;let
        acc
      ) ;if
    ) ;define
    (define (check-file-rule-depth file-path cfg acc)
      (if
        (and (check-rule-enabled? cfg "max-tree-depth")
          (not (file-excluded? file-path (check-rule-excludes cfg "max-tree-depth")))
        ) ;and
        (let ((depth-limit (check-rule-limit cfg "max-tree-depth")))
          (call-with-values (lambda () (check-tree-depth file-path depth-limit))
            (lambda (max-d max-l viol)
              (unless viol
                (rule-cache-touch "max-tree-depth" depth-limit file-path)
              ) ;unless
              (if viol (cons viol acc) acc)
            ) ;lambda
          ) ;call-with-values
        ) ;let
        acc
      ) ;if
    ) ;define
    ;; define-record-type 规则的内容哈希版本号
    (define %record-type-check-version 1)

    (define (check-file-rule-record-export file-path cfg acc)
      (if
        (and (check-rule-enabled? cfg "define-record-type")
          (not (file-excluded? file-path (check-rule-excludes cfg "define-record-type")))
        ) ;and
        (let ((viols (check-record-export file-path)))
          (when (null? viols)
            (rule-cache-touch "define-record-type" %record-type-check-version file-path)
          ) ;when
          (append acc viols)
        ) ;let
        acc
      ) ;if
    ) ;define
    (define (check-file-rule-layer file-path cfg acc)
      (if
        (and (check-rule-enabled? cfg "layer-order")
          (not (file-excluded? file-path (check-rule-excludes cfg "layer-order")))
        ) ;and
        (append acc (check-layer-order file-path cfg))
        acc
      ) ;if
    ) ;define

    (define (check-file-rule-no-crlf file-path cfg acc)
      (if
        (and (check-rule-enabled? cfg "no-crlf")
          (not (file-excluded? file-path (check-rule-excludes cfg "no-crlf")))
        ) ;and
        (let ((viol (check-no-crlf file-path)))
          (unless viol
            (rule-cache-touch "no-crlf" 0 file-path)
          ) ;unless
          (if viol (cons viol acc) acc)
        ) ;let
        acc
      ) ;if
    ) ;define
    (define (check-file-rule-no-glue file-path cfg acc)
      (if
        (and (check-rule-enabled? cfg "no-glue")
          (not (file-excluded? file-path (check-rule-excludes cfg "no-glue")))
        ) ;and
        (append acc (check-no-glue file-path))
        acc
      ) ;if
    ) ;define
    (define (check-file-rule-unit-test file-path cfg acc)
      (if
        (and (check-rule-enabled? cfg "unit-test")
          (not (file-excluded? file-path (check-rule-excludes cfg "unit-test")))
          (unit-test-file? file-path)
        ) ;and
        (append acc (check-unit-test file-path))
        acc
      ) ;if
    ) ;define
    (define (check-file-rule-type-hint file-path cfg acc)
      (if
        (and (check-rule-enabled? cfg "type-hint")
          (not (file-excluded? file-path (check-rule-excludes cfg "type-hint")))
        ) ;and
        (append acc (check-type-hint-file file-path))
        acc
      ) ;if
    ) ;define
    (define (check-file file-path cfg)
      "检查单个文件是否违反启用的度量规则。"
      (let* ((acc1 (check-file-rule-lines file-path cfg '()))
             (acc2 (check-file-rule-depth file-path cfg acc1))
             (acc3 (check-file-rule-record-export file-path cfg acc2))
             (acc4 (check-file-rule-layer file-path cfg acc3))
             (acc5 (check-file-rule-no-crlf file-path cfg acc4))
             (acc6 (check-file-rule-no-glue file-path cfg acc5))
             (acc7 (check-file-rule-unit-test file-path cfg acc6))
             (acc8 (check-file-rule-type-hint file-path cfg acc7))
             (acc9 (%check-file-rule-unbound-identifier file-path cfg acc8))
             (acc10 (%check-file-rule-arity file-path cfg acc9))
             (acc11 (%check-file-rule-record-alist-misuse file-path cfg acc10))
             (acc12 (%check-file-rule-unused-import file-path cfg acc11))
             (acc13 (%check-file-rule-unused-binding file-path cfg acc12))
            ) ;
        (reverse acc13)
      ) ;let*
    ) ;define

    ;; 规则启用且未豁免的目标文件（no-glue/unit-test 共用）
    (define (rule-files-in cfg rule file-vector)
      (filter
        (lambda (f) (not (file-excluded? f (check-rule-excludes cfg rule))))
        (vector->list file-vector)
      ) ;filter
    ) ;define

    (define (check-files file-vector cfg)
      "检查文件向量并行执行单文件规则，并检查跨文件 no-glue 唯一归属。"
      (let* ((cfg-text (if cfg (json->string cfg) ""))
             (violations
               (vector-concatenate
                 (vector->list
                   (vector-map list->vector
                     (vector-par-map
                       (lambda (f)
                         (check-file f (if (string=? cfg-text "") #f (string->json cfg-text)))
                       ) ;lambda
                       file-vector
                     ) ;vector-par-map
                   ) ;vector-map
                 ) ;vector->list
               ) ;vector-concatenate
             ) ;violations
             (violations
               (if (check-rule-enabled? cfg "no-glue")
                 (vector-append violations
                   (list->vector (check-no-glue-duplicates (rule-files-in cfg "no-glue" file-vector))
                   ) ;list->vector
                 ) ;vector-append
                 violations
               ) ;if
             ) ;violations
             (violations
               (if (check-rule-enabled? cfg "type-hint")
                 (let ((excludes (check-rule-excludes cfg "type-hint")))
                   (vector-append violations
                     (list->vector
                       (filter-excluded-violations
                         (filter (lambda (v) (member (cadr v) (vector->list file-vector) string=?))
                           ;; 跳过单文件路径已查的 hint，避免重复报告
                           (check-type-hint-except (vector->list file-vector))
                         ) ;filter
                         excludes
                       ) ;filter-excluded-violations
                     ) ;list->vector
                   ) ;vector-append
                 ) ;let
                 violations
               ) ;if
             ) ;violations
             (violations
               (if (and (check-rule-enabled? cfg "unit-test")
                     (not (check-skip-unit-test-dirs? cfg))
                   ) ;and
                 (let* ((excludes (check-rule-excludes cfg "unit-test"))
                        (files (rule-files-in cfg "unit-test" file-vector))
                       ) ;
                   ;; 目录级检查推导出的违规路径（缺失的 README.md、缺失的
                   ;; 单测文件等）同样要受排除项约束，否则按目录排除的豁免
                   ;; 配置对目录级检查无效
                   (vector-append violations
                     (list->vector (filter-excluded-violations (check-unit-test-dirs files) excludes)
                     ) ;list->vector
                   ) ;vector-append
                 ) ;let*
                 violations
               ) ;if
             ) ;violations
            ) ;
        violations
      ) ;let*
    ) ;define

    (define %all-rule-names
      '("max-file-lines" "max-tree-depth" "define-record-type" "layer-order"
        "no-crlf" "no-glue" "type-hint" "unit-test" "unbound-identifier" "arity"
        "record-alist-misuse" "unused-import" "unused-binding")
    ) ;define

    (define (enabled-rule-names cfg)
      (filter (lambda (name) (check-rule-enabled? cfg name)) %all-rule-names)
    ) ;define

    (define (run-rule-check files cfg rule-name)
      "执行单个规则检查，返回 (rule-name ok? elapsed violations)。"
      (let ((single-cfg (single-rule-config cfg rule-name %all-rule-names))
            (limit (cond ((string=? rule-name "max-file-lines") (check-rule-limit cfg rule-name))
                         ((string=? rule-name "max-tree-depth") (check-rule-limit cfg rule-name))
                         ;; 内容哈希缓存键段：无阈值规则用 0 占位
                         ((string=? rule-name "define-record-type") %record-type-check-version)
                         ((string=? rule-name "no-crlf") 0)
                         ((string=? rule-name "no-glue") #f)
                         (else #f)
                   ) ;cond
            ) ;limit
            (violations '#())
            (elapsed 0.0)
           ) ;
        (set! elapsed
          (timeit
            (lambda ()
              (let ((miss-files
                      (if limit
                        (pool-filter (lambda (f) (not (rule-cache-hit? rule-name limit f))) files)
                        files
                      ) ;if
                    ) ;miss-files
                   ) ;
                (set! violations (check-files (list->vector miss-files) single-cfg))
              ) ;let
            ) ;lambda
            '()
            1
          ) ;timeit
        ) ;set!
        (list rule-name (zero? (vector-length violations)) elapsed violations)
      ) ;let
    ) ;define

    (define (filter-result-files result files)
      (let ((vs
              (list->vector
                (filter (lambda (v) (member (cadr v) files string=?))
                  (vector->list (cadddr result))
                ) ;filter
              ) ;list->vector
            ) ;vs
           ) ;
        (list (car result) (zero? (vector-length vs)) (caddr result) vs)
      ) ;let
    ) ;define

    (define (only-rule-result parser cfg only files)
      ;; no-crlf 按配置展开；no-glue 增量时需全仓分析后再按目标过滤
      (let* ((rule-files (if (string=? only "no-crlf") (resolve-no-crlf-files parser cfg) files)
             ) ;rule-files
             (incremental-global? (and (string=? only "no-glue") (parser 'changed-since)))
             (analysis-files (if incremental-global? (collect-repo-files) rule-files))
             (result (run-rule-check analysis-files cfg only))
            ) ;
        (if incremental-global? (filter-result-files result rule-files) result)
      ) ;let*
    ) ;define

    (define (configured-rule-result parser cfg rule files no-crlf-files)
      (cond ((string=? rule "no-crlf") (run-rule-check no-crlf-files cfg rule))
            (else (only-rule-result parser cfg rule files))
      ) ;cond
    ) ;define

    (define (main)
      (set-goldtool-jobs! (go-worker-count))
      (let ((parser (make-check-arg-parser)))
        (parser :parse-argv (command-line))
        (if (parser 'help)
          (begin
            (display-help)
            (exit 0)
          ) ;begin
          (let* ((cfg0 (load-check-config))
                 (only (parser 'only))
                 (cfg1 (if only (restrict-check-config cfg0 only) cfg0))
                 (pos (parser :positionals))
                 (skip-dirs? (positionals-only-unit-test-files? pos))
                 (cfg (if skip-dirs? (cfg-with-skip-unit-test-dirs cfg1 #t) cfg1))
                 (files (resolve-target-files parser))
                ) ;
            (if only
              (let ((result (only-rule-result parser cfg only files)))
                (display-rule-result result)
                (when (string=? only "type-hint")
                  (display-type-hint-status result files)
                ) ;when
                (report-and-exit (cadddr result) (caddr result))
              ) ;let
              (let* ((rules (enabled-rule-names cfg0))
                     (no-crlf-files (resolve-no-crlf-files parser cfg0))
                     (results (map (lambda (rule) (configured-rule-result parser cfg0 rule files no-crlf-files))
                                rules
                              ) ;map
                     ) ;results
                     (all-violations (vector-concatenate (map cadddr results)))
                     (total-elapsed (apply + (map caddr results)))
                    ) ;
                (for-each display-rule-result results)
                (report-and-exit all-violations total-elapsed 5)
              ) ;let*
            ) ;if
          ) ;let*
        ) ;if
      ) ;let
    ) ;define
  ) ;begin
) ;define-library
