;; check-doc-elements
;; 校验从测试源码提取的文档注释结构是否完整且符合规范。
;;
;; 语法
;; ----
;; (check-doc-elements doc-entries rel-path)
;;
;; 参数
;; ----
;; doc-entries : list of pair  文档注释条目列表 ((line-num . line) ...)
;; rel-path : string           文件相对路径
;;
;; 返回值
;; ------
;; list of violation
;; 违规列表；若合规返回空列表 '()。

(import (scheme base) (liii check) (liii string) (srfi srfi-1) (liii goldcheck unit-test doc))

(check-set-mode! 'report-failed)

;; 1. 规范文档无违规
(let* ((entries '((1 . ";; my-func")
                  (2 . ";; 计算某个值。")
                  (3 . ";;")
                  (4 . ";; 语法")
                  (5 . ";; ----")
                  (6 . ";; (my-func x)")
                  (7 . ";;")
                  (8 . ";; 参数")
                  (9 . ";; ----")
                  (10 . ";; x : any")
                  (11 . ";;")
                  (12 . ";; 返回值")
                  (13 . ";; ----")
                  (14 . ";; any"))
       ) ;entries
       (viols (check-doc-elements entries "test.scm"))
      ) ;
  (check viols => '())
) ;let*

;; 2. 缺少必要小节时报错
(let* ((entries '((1 . ";; my-func") (2 . ";; 语法") (3 . ";; ----")))
       (viols (check-doc-elements entries "test.scm"))
      ) ;
  (check-true (> (length viols) 0))
) ;let*

;; 3. 重复出现同一小节标题时报错
(let* ((entries '((1 . ";; my-func")
                  (2 . ";; 简要描述。")
                  (3 . ";;")
                  (4 . ";; 语法")
                  (5 . ";; ----")
                  (6 . ";; (my-func x)")
                  (7 . ";;")
                  (8 . ";; 参数")
                  (9 . ";; ----")
                  (10 . ";; x : any")
                  (11 . ";;")
                  (12 . ";; 返回值")
                  (13 . ";; ----")
                  (14 . ";; any")
                  (15 . ";;")
                  (16 . ";; 说明")
                  (17 . ";; ----")
                  (18 . ";; 第一段说明。")
                  (19 . ";;")
                  (20 . ";; 说明")
                  (21 . ";; ----")
                  (22 . ";; 重复的说明。"))
       ) ;entries
       (viols (check-doc-elements entries "test.scm"))
      ) ;
  (check-true (any (lambda (v) (string-contains? (list-ref v 3) "重复出现")) viols))
) ;let*

;; 4. 同一小节标题出现三次时产生两次违规
(let* ((entries '((1 . ";; my-func")
                  (2 . ";; 简要描述。")
                  (3 . ";;")
                  (4 . ";; 语法")
                  (5 . ";; ----")
                  (6 . ";; (my-func x)")
                  (7 . ";;")
                  (8 . ";; 参数")
                  (9 . ";; ----")
                  (10 . ";; x : any")
                  (11 . ";;")
                  (12 . ";; 返回值")
                  (13 . ";; ----")
                  (14 . ";; any")
                  (15 . ";;")
                  (16 . ";; 注意")
                  (17 . ";; ----")
                  (18 . ";; 第一段注意。")
                  (19 . ";;")
                  (20 . ";; 注意")
                  (21 . ";; ----")
                  (22 . ";; 第二段注意。")
                  (23 . ";;")
                  (24 . ";; 注意")
                  (25 . ";; ----")
                  (26 . ";; 第三段注意。"))
       ) ;entries
       (viols (check-doc-elements entries "test.scm"))
      ) ;
  (check (length (filter (lambda (v) (string-contains? (list-ref v 3) "重复出现")) viols))
    =>
    2
  ) ;check
) ;let*

(check-report)
