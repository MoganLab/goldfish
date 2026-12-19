;; path-mkdir
;; 创建目录(对齐 pathlib.Path.mkdir)。
;;
;; 语法
;; ----
;; (path-mkdir path-value :parents bool :exist-ok bool) 或 (path-mkdir p)
;;
;; 参数
;; ----
;; path-value : path?
;; 待创建的目录路径。
;; :parents : boolean
;; 是否递归创建中间目录，默认 #f。
;; :exist-ok : boolean
;; 目录已存在时是否静默返回，默认 #f。
;;
;; 返回值
;; ------
;; 创建成功返回 #t。exist-ok=#f 且已存在时报错;parents=#t 递归创建中间目录。

(import (liii check) (liii path) (liii os) (liii string))

(check-set-mode! 'report-failed)

(let ((base
        (path-join (path-temp-dir)
          (string-append "gf-mkdir-test-" (number->string (getpid)))
        ) ;path-join
      ) ;base
     ) ;
  ;; 清理:确保起始干净
  (when (path-exists? base)
    (rmdir-rec base)
  ) ;when
  (define (rmdir-rec d)
    (when (path-dir? d)
      (for-each
        (lambda (e)
          (let ((full (path-join d e)))
            (if (path-dir? full) (rmdir-rec full) (os-remove (path->string full)))
          ) ;let
        ) ;lambda
        (vector->list (path-list d))
      ) ;for-each
      (rmdir (path->string d))
    ) ;when
  ) ;define

  ;; 1. 单级创建
  (path-mkdir base)
  (check-true (path-dir? base))

  ;; exist-ok=#f 默认,已存在时报错
  (check (guard (ex (else 'caught)) (path-mkdir base)) => 'caught)
  ;; :exist-ok #t 已存在不报错
  (check (path-mkdir base :exist-ok #t) => #t)

  ;; 3. :parents #t 递归创建多级
  (let ((deep (path-join base "a" "b" "c")))
    (path-mkdir deep :parents #t)
    (check-true (path-dir? deep))
    ;; :parents #t 但叶子已存在且 :exist-ok #f(默认)时报错(对齐 pathlib)
    (check-catch 'file-exists-error (path-mkdir deep :parents #t))
    ;; :parents #t 且 :exist-ok #t 时不报错
    (check (path-mkdir deep :parents #t :exist-ok #t) => #t)
  ) ;let

  ;; 4. :parents #f 缺中间目录时报错
  (let ((missing (path-join base "nope" "deep")))
    (check (guard (ex (else 'caught)) (path-mkdir missing)) => 'caught)
  ) ;let

  ;; 清理
  (rmdir-rec base)
) ;let

(check-report)
