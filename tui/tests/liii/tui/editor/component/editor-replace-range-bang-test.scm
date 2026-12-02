;; editor-replace-range!
;; 原子替换单行逻辑列区间。
;;
;; 语法
;; ----
;; (editor-replace-range! ed row start end replacement offset)
;;
;; 参数
;; ----
;; ed : editor? 编辑器。
;; row : integer? 逻辑行。
;; start : integer? 起始列（含）。
;; end : integer? 结束列（不含）。
;; replacement : string? 无换行的替换值。
;; offset : integer? 替换值内的最终码点偏移。
;;
;; 返回值
;; ----
;; #t；非法范围、换行或切开已注册粘贴标记时抛出 value-error，不修改状态。

(import (scheme base) (liii check) (liii tui))
(check-set-mode! 'report-failed)
(let* ((events '())
       (payload (make-string 1200 #\x))
       (ed
         (make-editor "前\n请 @设右\n后"
           :multiline #t
           :on-change
           (lambda (e text) (set! events (cons (list (editor-cursor e) text) events)))
         ) ;make-editor
       ) ;ed
      ) ;
  (editor-set-cursor! ed 0 0)
  (component-handle-input ed (string-append "\x1b;[200~" payload "\x1b;[201~"))
  (editor-set-cursor! ed 1 4)
  (let ((before (editor-text ed)) (expanded (editor-expanded-text ed)))
    (set! events '())
    (check-catch 'value-error (editor-replace-range! ed 0 1 2 "x" 1))
    (check-catch 'value-error (editor-replace-range! ed 1 2 4 "x\ny" 2))
    (check (editor-replace-range! ed 1 2 4 "@\"设计 文档/\"" 8) => #t)
    (check (editor-lines ed)
      =>
      (list "[paste #1 1200 chars]前" "请 @\"设计 文档/\"右" "后")
    ) ;check
    (check events => (list (list '(1 10) (editor-text ed))))
    (check (editor-expanded-text ed)
      =>
      (string-append payload "前\n请 @\"设计 文档/\"右\n后")
    ) ;check
    (component-handle-input ed 'ctrl-z)
    (check (editor-text ed) => before)
    (check (editor-expanded-text ed) => expanded)
    (check (editor-cursor ed) => '(1 4))
    (component-handle-input ed 'ctrl-z)
    (check (editor-text ed) => "前\n请 @设右\n后")
  ) ;let
) ;let*

(check-report)
