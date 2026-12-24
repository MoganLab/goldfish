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

(define-library (liii goldcheck report)
  (import (scheme base)
    (scheme write)
    (scheme process-context)
    (liii base)
    (liii string)
    (liii goldcheck rules)
  ) ;import
  (export format-rule-line display-rule-result display-help
    violation-report-lines violation-display-hint report-and-exit
  ) ;export
  (begin

    (define (display-help)
      (display "Usage: gf check [options] [PATH...]")
      (newline)
      (newline)
      (display "对 Scheme 代码执行静态度量检查（只读，不修改任何文件）。"
      ) ;display
      (newline)
      (newline)
      (display "Options:")
      (newline)
      (display "  -h, --help             显示此帮助信息\n")
      (display "      --all                  检查全仓所有文件\n")
      (display "      --changed-since REV    仅检查自 REV 以来变更的 .scm 文件（默认：main）\n"
      ) ;display
      (display "      --only RULE            只检查指定规则（如 layer-order）\n"
      ) ;display
      (newline)
      (newline)
      (display "Rules:")
      (newline)
      (display "  layer-order            域间依赖与域内层序约束")
      (newline)
      (display "  max-file-lines         单文件行数限制（默认 <= 400 行，含空行与注释）"
      ) ;display
      (newline)
      (display "  max-tree-depth         语法树嵌套深度限制（默认 <= 15 层顶级表达式嵌套）"
      ) ;display
      (newline)
      (display "  define-record-type     类型名必须为 <xxx>；禁止错误导出和占位定义"
      ) ;display
      (newline)
      (display "  no-crlf                换行符统一为 LF，发现 CRLF 报错（按 suffix/path 限定范围）"
      ) ;display
      (newline)
      (display "  no-glue                glue 仅限唯一 define-library 封装，并提供同名公开接口"
      ) ;display
      (newline)
      (display "  no-comment             源代码不得出现注释（头部连续注释区豁免，注释间不得夹带空行）"
      ) ;display
      (newline)
      (display "  type-hint              hint 库结构与签名校验（仅检查 goldfish/hint/ 下的库）"
      ) ;display
      (newline)
      (display "  unit-test              单元测试规范（文档置顶、函数名/描述/小节、结尾check-report）"
      ) ;display
      (newline)
      (display "  unbound-identifier     未绑定标识符（仅确定可分析的表达式）\n"
      ) ;display
      (newline)
      (display "  arity                  Same-file call argument count warning\n")
      (newline)
      (display "  record-alist-misuse   Record/alist misuse warning\n")
      (display "  unused-import         Unused import clause warning\n")
      (display "  unused-binding        Unused local binding warning\n")
      (display "Arguments:")
      (newline)
      (display "  PATH...                要检查的文件或目录路径（可选）"
      ) ;display
      (newline)
      (display "                         无 PATH 且无 --changed-since 时，按 gf_check.json 对全仓检查"
      ) ;display
      (newline)
      (newline)
      (newline)
      (display "Examples:")
      (newline)
      (display "  gf check                               全仓静态检查")
      (newline)
      (display "  gf check --changed-since=main          仅检查自 main 以来变更的文件"
      ) ;display
      (newline)
      (display "  gf check goldfish/liii/os.scm          检查单个文件")
      (newline)
      (display "  gf check goldfish/liii/                递归检查目录下所有 .scm 文件"
      ) ;display
      (newline)
      (newline)
      (newline)
      (display "Exit Codes:")
      (newline)
      (display "  0                      全部检查通过")
      (newline)
      (display "  1                      存在违规项或配置错误")
      (newline)
    ) ;define

    (define (format-rule-line ok name elapsed)
      (string-append "  ["
        (if ok "OK    " "FAILED")
        "] "
        name
        (make-string (max 1 (- 17 (string-length name))) #\space)
        (format #f "~,3fs" elapsed)
      ) ;string-append
    ) ;define

    (define (display-rule-result result)
      (display
        (format-rule-line (or (cadr result)
                            (member (car result)
                              '("unbound-identifier" "arity"
                                "record-alist-misuse" "unused-import"
                                "unused-binding")
                              string=?
                            ) ;member
                          ) ;or
          (car result)
          (caddr result)
        ) ;format-rule-line
      ) ;display
      (newline)
    ) ;define

    (define (%more-line rule n)
      (string-append "  ... and "
        (number->string n)
        " more "
        (if (symbol? rule) (symbol->string rule) (object->string rule))
        " violation(s)"
      ) ;string-append
    ) ;define

    ;; cap 下实际展示的违规条数（不含汇总行）
    (define (%count-shown violations cap)
      (let ((total (vector-length violations)))
        (let loop
          ((i 0) (rule #f) (n 0) (acc 0))
          (if (>= i total)
            acc
            (let ((r (car (vector-ref violations i))))
              (if (eq? r rule)
                (if (or (not cap) (< n cap))
                  (loop (+ i 1) r (+ n 1) (+ acc 1))
                  (loop (+ i 1) r (+ n 1) acc)
                ) ;if
                (loop (+ i 1) r 1 (+ acc 1))
              ) ;if
            ) ;let
          ) ;if
        ) ;let
      ) ;let
    ) ;define

    (define (violation-report-lines violations cap)
      "将违规向量转为展示行：cap 为正整数时同一规则最多展示 cap 条，\n超出部分汇总为一行提示；cap 为 #f 时不封顶全部展示。"
      (let ((total (vector-length violations)))
        (let loop
          ((i 0) (cur-rule #f) (shown 0) (hidden 0) (acc '()))
          (if (>= i total)
            (reverse (if (> hidden 0) (cons (%more-line cur-rule hidden) acc) acc))
            (let* ((v (vector-ref violations i)) (rule (car v)))
              (if (eq? rule cur-rule)
                (if (or (not cap) (< shown cap))
                  (loop (+ i 1) rule (+ shown 1) hidden (cons (format-violation v) acc))
                  (loop (+ i 1) rule shown (+ hidden 1) acc)
                ) ;if
                (loop (+ i 1)
                  rule
                  1
                  0
                  (cons (format-violation v)
                    (if (> hidden 0) (cons (%more-line cur-rule hidden) acc) acc)
                  ) ;cons
                ) ;loop
              ) ;if
            ) ;let*
          ) ;if
        ) ;let
      ) ;let
    ) ;define

    (define (violation-display-hint violations cap)
      "生成封顶截断时的提示行；未截断或未封顶（cap 为 #f）时返回 #f。"
      (if (not cap)
        #f
        (let* ((total (vector-length violations)) (shown (%count-shown violations cap)))
          (if (>= shown total)
            #f
            (string-append "Only "
              (number->string shown)
              " of "
              (number->string total)
              " violation(s) displayed; run 'gf check --only=<rule>' to show the full list."
            ) ;string-append
          ) ;if
        ) ;let*
      ) ;if
    ) ;define

    (define (%blocking-violations violations)
      (let loop
        ((items (vector->list violations)) (acc '()))
        (if (null? items)
          (list->vector (reverse acc))
          (loop (cdr items)
            (if (memq (caar items)
                  '(unbound-identifier arity record-alist-misuse unused-import
                     unused-binding)
                ) ;memq
              acc
              (cons (car items) acc)
            ) ;if
          ) ;loop
        ) ;if
      ) ;let
    ) ;define

    (define (report-and-exit violations total-elapsed . maybe-cap)
      (let* ((cap (if (null? maybe-cap) #f (car maybe-cap)))
             (blocking (%blocking-violations violations))
             (ok? (zero? (vector-length blocking)))
            ) ;
        (display (format-rule-line ok? "all" total-elapsed))
        (newline)
        (when (pair? (vector->list violations))
          (display
            (string-append (if ok? "Check warnings: " "Check failed: ")
              (number->string (if ok? (vector-length violations) (vector-length blocking)))
              (if ok? " warning(s) found" " violation(s) found")
            ) ;string-append
          ) ;display
          (newline)
          (for-each (lambda (line) (display line) (newline))
            (violation-report-lines violations cap)
          ) ;for-each
          (let ((hint (violation-display-hint violations cap)))
            (when hint
              (display hint)
              (newline)
            ) ;when
          ) ;let
        ) ;when
        (if ok? (exit 0) (begin (exit 1)))
      ) ;let*
    ) ;define

  ) ;begin
) ;define-library
