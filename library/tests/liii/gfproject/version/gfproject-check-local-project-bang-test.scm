;; gfproject-check-local-project!
;; 检查当前项目本地 gfproject.json 的 goldfish_version 字段。
;;
;; 语法
;; ----
;; (gfproject-check-local-project!)
;;
;; 参数
;; ----
;; 无参数。检查依赖当前工作目录下的 gfproject.json。
;;
;; 返回值
;; ------
;; boolean
;; 当前项目无 gfproject.json 或字段缺失时返回 #t；满足时返回 #t；
;; 不满足时抛 value-error。
;;
;; 说明
;; ----
;; 通过 chdir 到含/不含 gfproject.json 的临时目录验证。
;; gfproject-find-local-path 依赖 cwd 下的 gfproject.json。

(import (scheme base)
  (liii check)
  (liii os)
  (liii path)
  (liii shutil)
  (liii string)
  (liii gfproject version)
) ;import

(check-set-mode! 'report-failed)

(define orig-cwd (getcwd))

(define (with-temp-dir proc)
  (let* ((base (path-join (path-temp-dir)
                (string-append "gf-ver-local-" (number->string (getpid))))
         )) ;base
    (path-mkdir base #t #t)
    (proc base)
    (rmtree (path->string base) #t)
  ) ;let*
) ;define

;; 无 gfproject.json 的目录：总是通过
(with-temp-dir
  (lambda (dir)
    (chdir (path->string dir))
    (check (gfproject-check-local-project!) => #t)
    (chdir orig-cwd)
  ) ;lambda
) ;with-temp-dir

;; 有 gfproject.json 但无 goldfish_version：通过
(with-temp-dir
  (lambda (dir)
    (path-write-text (path-join dir "gfproject.json")
      "{\"domains\":{}}")
    (chdir (path->string dir))
    (check (gfproject-check-local-project!) => #t)
    (chdir orig-cwd)
  ) ;lambda
) ;with-temp-dir

;; goldfish_version 满足当前版本：通过
(with-temp-dir
  (lambda (dir)
    (path-write-text (path-join dir "gfproject.json")
      (string-append "{\"goldfish_version\":\"" (version) "\"}"))
    (chdir (path->string dir))
    (check (gfproject-check-local-project!) => #t)
    (chdir orig-cwd)
  ) ;lambda
) ;with-temp-dir

;; goldfish_version 不满足：抛 value-error
(with-temp-dir
  (lambda (dir)
    (path-write-text (path-join dir "gfproject.json")
      "{\"goldfish_version\":\"99.0.0\"}")
    (chdir (path->string dir))
    (check-catch 'value-error (gfproject-check-local-project!))
    (chdir orig-cwd)
  ) ;lambda
) ;with-temp-dir

(chdir orig-cwd)

(check-report)
