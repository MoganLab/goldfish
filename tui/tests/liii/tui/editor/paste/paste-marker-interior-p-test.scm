;; paste-marker-interior?
;; 检查逻辑列是否严格位于已注册的折叠标记内。
;;
;; 语法
;; ----
;; (paste-marker-interior? registry line col)
;;
;; 参数
;; ----
;; registry : paste-registry? 粘贴注册表。
;; line : string? 当前逻辑行。
;; col : integer? 有效码点列。
;;
;; 返回值
;; ----
;; boolean? 标记的起点和终点均返回 #f。

(import (scheme base) (liii check) (liii tui editor paste))
(check-set-mode! 'report-failed)
(let* ((reg (make-paste-registry))
       (marker (paste-registry-add! reg "a"))
       (line (string-append "前" marker "后"))
      ) ;
  (check (paste-marker-interior? reg line 1) => #f)
  (check (paste-marker-interior? reg line 2) => #t)
  (check (paste-marker-interior? reg line (+ 1 (string-length marker))) => #f)
  (check (paste-marker-interior? reg "前[普通" 3) => #f)
) ;let*

(check-report)
