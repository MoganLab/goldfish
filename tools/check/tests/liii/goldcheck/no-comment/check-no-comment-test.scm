;; check-no-comment
;; 检查源文件是否出现注释，并维护文件头部连续注释区豁免、注释间空行违规。
;;
;; 语法
;; ----
;; (check-no-comment file-path)
;;
;; 参数
;; ----
;; file-path : string
;; 待检查的源文件路径。
;;
;; 返回值
;; ------
;; list of violation
;; 违规项列表 (no-comment rel-path line kind)，合规或非源代码文件时返回 '()。

(import (scheme base)
  (liii check)
  (liii path)
  (liii string)
  (liii goldcheck no-comment)
) ;import

(check-set-mode! 'report-failed)

(define (write-tmp name content)
  (let ((p (path->string (path-join (path-temp-dir) name))))
    (path-write-bytes (path p) (string->utf8 content))
    p
  ) ;let
) ;define

(define (kinds viols)
  (map cadddr viols)
) ;define

(define (lines viols)
  (map caddr viols)
) ;define

;; 1. 无注释源代码通过
(let* ((tmp (write-tmp "nc-clean.scm" "(define x 1)\n(define y 2)\n")))
  (check (check-no-comment tmp) => '())
  (path-unlink tmp #t)
) ;let*

;; 2. 头部连续注释全部豁免（内容任意）
(let* ((tmp (write-tmp "nc-head.scm"
              ";; 任意说明\n;; 第二行\n#| 头部块注释 |#\n(define x 1)\n"
            ) ;write-tmp
       ) ;tmp
      ) ;
  (check (check-no-comment tmp) => '())
  (path-unlink tmp #t)
) ;let*

;; 3. 头部 ; 空注释行不中断连续性
(let* ((tmp (write-tmp "nc-head-empty.scm" ";;;\n;; head\n;;;\n(define x 1)\n")))
  (check (check-no-comment tmp) => '())
  (path-unlink tmp #t)
) ;let*

;; 4. 头部注释间的空行违规并提示删除
(let* ((tmp (write-tmp "nc-blank.scm" ";; a\n\n;; b\n(define x 1)\n")))
  (let ((viols (check-no-comment tmp)))
    (check (length viols) => 1)
    (check (car (kinds viols)) => 'blank-between-comments)
    (check (car (lines viols)) => 2)
  ) ;let
  (path-unlink tmp #t)
) ;let*

;; 5. 头部多个连续空行均分别定位
(let* ((tmp (write-tmp "nc-two-blank.scm" ";; a\n\n\n;; b\n(define x 1)\n")))
  (let ((viols (check-no-comment tmp)))
    (check (length viols) => 2)
    (check (kinds viols) => '(blank-between-comments blank-between-comments))
    (check (lines viols) => '(3 2))
  ) ;let
  (path-unlink tmp #t)
) ;let*

;; 6. 头部与代码之间的分隔空行不违规
(let* ((tmp (write-tmp "nc-headsep.scm" ";; head\n\n(define x 1)\n")))
  (check (check-no-comment tmp) => '())
  (path-unlink tmp #t)
) ;let*

;; 7. 空行后的头部注释仍豁免，不级联报告
(let* ((tmp (write-tmp "nc-blank-then-head.scm" ";; a\n\n;; b\n;; c\n(define x 1)\n"))
      ) ;
  (let ((viols (check-no-comment tmp)))
    (check (length viols) => 1)
    (check (car (lines viols)) => 2)
  ) ;let
  (path-unlink tmp #t)
) ;let*

;; 8. 代码后的行注释违规
(let* ((tmp (write-tmp "nc-line.scm" "(define x 1)\n;; code comment\n")))
  (let ((viols (check-no-comment tmp)))
    (check (length viols) => 1)
    (check (car (kinds viols)) => 'line-comment)
    (check (car (lines viols)) => 2)
  ) ;let
  (path-unlink tmp #t)
) ;let*

;; 9. 行尾注释违规
(let* ((tmp (write-tmp "nc-trailing.scm" "(define x 1) ; trailing\n")))
  (let ((viols (check-no-comment tmp)))
    (check (length viols) => 1)
    (check (car (kinds viols)) => 'line-comment)
    (check (car (lines viols)) => 1)
  ) ;let
  (path-unlink tmp #t)
) ;let*

;; 10. 代码后的块注释违规
(let* ((tmp (write-tmp "nc-block.scm" "(define x 1)\n#| code block |#\n")))
  (let ((viols (check-no-comment tmp)))
    (check (length viols) => 1)
    (check (car (kinds viols)) => 'block-comment)
    (check (car (lines viols)) => 2)
  ) ;let
  (path-unlink tmp #t)
) ;let*

;; 11. 嵌套块注释整体识别，内部 |# 不提前结束
(let* ((tmp (write-tmp "nc-nested.scm" "(define x 1)\n#| outer #| inner |# still |#\n")
       ) ;tmp
      ) ;
  (let ((viols (check-no-comment tmp)))
    (check (length viols) => 1)
    (check (car (kinds viols)) => 'block-comment)
  ) ;let
  (path-unlink tmp #t)
) ;let*

;; 12. 多行块注释内部空行不单独检查
(let* ((tmp (write-tmp "nc-mlblock.scm" "(define x 1)\n#| multi\n\nblock |#\n")))
  (let ((viols (check-no-comment tmp)))
    (check (length viols) => 1)
    (check (car (kinds viols)) => 'block-comment)
    (check (car (lines viols)) => 2)
  ) ;let
  (path-unlink tmp #t)
) ;let*

;; 13. datum 注释 #; 违规
(let* ((tmp (write-tmp "nc-datum.scm" "(define x 1)\n(+ 1 #;extra 2)\n")))
  (let ((viols (check-no-comment tmp)))
    (check (length viols) => 1)
    (check (car (kinds viols)) => 'datum-comment)
    (check (car (lines viols)) => 2)
  ) ;let
  (path-unlink tmp #t)
) ;let*

;; 14. datum 注释跳过列表 datum，内部不再误判
(let* ((tmp (write-tmp "nc-datum-list.scm" "(define x 1)\n(+ 1 #;(extra data) 2)\n")))
  (let ((viols (check-no-comment tmp)))
    (check (length viols) => 1)
    (check (car (kinds viols)) => 'datum-comment)
  ) ;let
  (path-unlink tmp #t)
) ;let*

;; 15. 字符串、字符字面量与原始字符串中的注释标记不误报
(let* ((tmp (write-tmp "nc-lit.scm"
              (string-append "(define s \"; not a comment\")\n"
                "(define c #\\;)\n" "(define r #\"raw ; #| still not\")\n"
                "(define b |a;b|)\n"
              ) ;string-append
            ) ;write-tmp
       ) ;tmp
      ) ;
  (check (check-no-comment tmp) => '())
  (path-unlink tmp #t)
) ;let*

;; 16. tests/ 路径下的文件不检查
(let* ((tmp (write-tmp "nc-in-tests.scm" ";; head\n;; tail\n(check 1 => 1)\n")))
  (check
    (check-no-comment (string-append (path->string (path-temp-dir)) "/tests/nc-in-tests.scm")
    ) ;check-no-comment
    =>
    '()
  ) ;check
  (path-unlink tmp #t)
) ;let*

;; 17. -test.scm 结尾的文件不检查
(let* ((tmp (write-tmp "foo-test.scm" ";; doc\n;; tail\n(check 1 => 1)\n")))
  (check (check-no-comment tmp) => '())
  (path-unlink tmp #t)
) ;let*

;; 18. gf fmt 行尾标记豁免：右括号后的 ;tag-name 不算解释性注释
(let* ((tmp (write-tmp "nc-fmt-marker.scm"
              "(define (foo)\n  (let ((x 1))\n    (+ x 1)\n  ) ;let\n) ;define\n"
            ) ;write-tmp
       ) ;tmp
      ) ;
  (check (check-no-comment tmp) => '())
  (path-unlink tmp #t)
) ;let*

;; 19. 空标记 ) ; 同样豁免（gf fmt 在 tag-name 为空时输出）
(let* ((tmp (write-tmp "nc-fmt-empty-marker.scm" "(define (foo)\n  1\n) ;\n")))
  (check (check-no-comment tmp) => '())
  (path-unlink tmp #t)
) ;let*

;; 20. 右括号后的真实解释性注释仍违规（含空格的中文说明）
(let* ((tmp (write-tmp "nc-real-comment.scm" "(define (foo)\n  1\n) ; 这是说明\n"))
      ) ;
  (let ((viols (check-no-comment tmp)))
    (check (length viols) => 1)
    (check (car (kinds viols)) => 'line-comment)
  ) ;let
  (path-unlink tmp #t)
) ;let*

;; 21. 非右括号开头的行注释仍违规（行首 ; 说明）
(let* ((tmp (write-tmp "nc-leading-comment.scm" "(define (foo)\n; 说明\n  1)\n")))
  (let ((viols (check-no-comment tmp)))
    (check (length viols) => 1)
    (check (car (kinds viols)) => 'line-comment)
  ) ;let
  (path-unlink tmp #t)
) ;let*

(check-report)
