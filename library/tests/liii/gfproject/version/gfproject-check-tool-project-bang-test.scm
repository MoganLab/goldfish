;; gfproject-check-tool-project!
;; 检查 tool-root 所属外部/已安装项目 gfproject.json 的 goldfish_version 字段。
;;
;; 语法
;; ----
;; (gfproject-check-tool-project! tool-root)
;;
;; 参数
;; ----
;; tool-root : string
;; 工具根目录路径。
;;
;; 返回值
;; ------
;; boolean
;; tool-root 无法定位到项目根时（如内置工具目录）返回 #t；
;; 字段缺失或满足时返回 #t；不满足时抛 value-error。
;;
;; 说明
;; ----
;; 构造外部项目目录树，验证 tool-root 向上定位 gfproject.json 后检查版本。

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
                (string-append "gf-ver-tool-" (number->string (getpid))))
         )) ;base
    (path-mkdir base #t #t)
    (proc base)
    (rmtree (path->string base) #t)
  ) ;let*
) ;with-temp-dir

;; tool-root 不在含 gfproject.json 的目录树中：返回 #t
(with-temp-dir
  (lambda (base)
    (let ((tool-root (path-join base "tool")))
      (path-mkdir tool-root #t #t)
      (check (gfproject-check-tool-project! (path->string tool-root)) => #t)
    ) ;let
  ) ;lambda
) ;with-temp-dir

;; 外部项目无 goldfish_version：通过
(with-temp-dir
  (lambda (base)
    (let ((tool-root (path-join base "ext" "foo")))
      (path-mkdir tool-root #t #t)
      (path-write-text (path-join base "ext" "gfproject.json")
        "{\"domains\":{}}")
      (check (gfproject-check-tool-project! (path->string tool-root)) => #t)
    ) ;let
  ) ;lambda
) ;with-temp-dir

;; 外部项目 goldfish_version 满足：通过
(with-temp-dir
  (lambda (base)
    (let ((tool-root (path-join base "ext" "foo")))
      (path-mkdir tool-root #t #t)
      (path-write-text (path-join base "ext" "gfproject.json")
        (string-append "{\"goldfish_version\":\"" (version) "\"}"))
      (check (gfproject-check-tool-project! (path->string tool-root)) => #t)
    ) ;let
  ) ;lambda
) ;with-temp-dir

;; 外部项目 goldfish_version 不满足：抛 value-error
(with-temp-dir
  (lambda (base)
    (let ((tool-root (path-join base "ext" "foo")))
      (path-mkdir tool-root #t #t)
      (path-write-text (path-join base "ext" "gfproject.json")
        "{\"goldfish_version\":\"99.0.0\"}")
      (check-catch 'value-error
        (gfproject-check-tool-project! (path->string tool-root)))
    ) ;let
  ) ;lambda
) ;with-temp-dir

;; 非法范围表达式也抛 value-error（读取时即报错）
(with-temp-dir
  (lambda (base)
    (let ((tool-root (path-join base "ext" "foo")))
      (path-mkdir tool-root #t #t)
      (path-write-text (path-join base "ext" "gfproject.json")
        "{\"goldfish_version\":\"~1.0.0\"}")
      (check-catch 'value-error
        (gfproject-check-tool-project! (path->string tool-root)))
    ) ;let
  ) ;lambda
) ;with-temp-dir

(chdir orig-cwd)

(check-report)
