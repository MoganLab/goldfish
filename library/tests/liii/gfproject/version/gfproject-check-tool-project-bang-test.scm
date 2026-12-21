;; gfproject-check-tool-project!
;; 检查 tool-root 所属外部/已安装项目 gfproject.json 的 goldfish-version 字段。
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
  (let* ((base
           (path-join (path-temp-dir)
             (string-append "gf-ver-tool-" (number->string (getpid)))
           ) ;path-join
         ) ;base
        ) ;
    (path-mkdir base #t #t)
    (proc base)
    (rmtree (path->string base) #t)
  ) ;let*
) ;define

;; tool-root 不在含 gfproject.json 的目录树中：返回 #t
(with-temp-dir
  (lambda (base)
    (let ((tool-root (path-join base "tool")))
      (path-mkdir tool-root #t #t)
      (check (gfproject-check-tool-project! (path->string tool-root)) => #t)
    ) ;let
  ) ;lambda
) ;with-temp-dir

;; 外部项目无 goldfish-version：通过
(with-temp-dir
  (lambda (base)
    (let ((tool-root (path-join base "ext" "foo")))
      (path-mkdir tool-root #t #t)
      (path-write-text (path-join base "ext" "gfproject.json") "{\"domains\":{}}")
      (check (gfproject-check-tool-project! (path->string tool-root)) => #t)
    ) ;let
  ) ;lambda
) ;with-temp-dir

;; 外部项目 goldfish-version 满足：通过
(with-temp-dir
  (lambda (base)
    (let ((tool-root (path-join base "ext" "foo")))
      (path-mkdir tool-root #t #t)
      (path-write-text (path-join base "ext" "gfproject.json")
        (string-append "{\"goldfish-version\":\"" (version) "\"}")
      ) ;path-write-text
      (check (gfproject-check-tool-project! (path->string tool-root)) => #t)
    ) ;let
  ) ;lambda
) ;with-temp-dir

;; 外部项目 goldfish-version 不满足：抛 value-error
(with-temp-dir
  (lambda (base)
    (let ((tool-root (path-join base "ext" "foo")))
      (path-mkdir tool-root #t #t)
      (path-write-text (path-join base "ext" "gfproject.json")
        "{\"goldfish-version\":\"99.0.0\"}"
      ) ;path-write-text
      (check-catch 'value-error
        (gfproject-check-tool-project! (path->string tool-root))
      ) ;check-catch
    ) ;let
  ) ;lambda
) ;with-temp-dir

;; 非法范围表达式也抛 value-error（读取时即报错）
(with-temp-dir
  (lambda (base)
    (let ((tool-root (path-join base "ext" "foo")))
      (path-mkdir tool-root #t #t)
      (path-write-text (path-join base "ext" "gfproject.json")
        "{\"goldfish-version\":\"~1.0.0\"}"
      ) ;path-write-text
      (check-catch 'value-error
        (gfproject-check-tool-project! (path->string tool-root))
      ) ;check-catch
    ) ;let
  ) ;lambda
) ;with-temp-dir

;; 用户级注册表 ~/.gf/gfproject.json 不是项目声明：当 tool-root 向上
;; 定位到的 gfproject.json 正是用户配置时，其 goldfish-version 不门禁。
;; 构造隔离 HOME，在其 .gf 下放声明不兼容版本的 gfproject.json 与工具目录，
;; 验证检查通过。
(let* ((base
         (path-join (path-temp-dir)
           (string-append "gf-ver-tool-user-" (number->string (getpid)))
         ) ;path-join
       ) ;base
       (home-dir (path-join base "home"))
       (gf-dir (path-join home-dir ".gf"))
       (tool-root (path-join gf-dir "tools" "foo"))
       (orig-home (getenv "HOME"))
       (orig-profile (getenv "USERPROFILE"))
      ) ;
  (path-mkdir tool-root #t #t)
  ;; 用户配置声明不兼容版本；tool-root 位于其下，向上定位到用户配置目录
  (path-write-text (path-join gf-dir "gfproject.json")
    "{\"goldfish-version\":\"99.0.0\"}"
  ) ;path-write-text
  (putenv "HOME" (path->string home-dir))
  (when (os-windows?)
    (putenv "USERPROFILE" (path->string home-dir))
  ) ;when
  (check (gfproject-check-tool-project! (path->string tool-root)) => #t)
  ;; 还原环境并清理
  (if orig-home (putenv "HOME" orig-home) (unsetenv "HOME"))
  (when (os-windows?)
    (if orig-profile (putenv "USERPROFILE" orig-profile) (unsetenv "USERPROFILE"))
  ) ;when
  (rmtree (path->string base) #t)
) ;let*

(chdir orig-cwd)

(check-report)
